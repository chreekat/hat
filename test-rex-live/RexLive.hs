-- | Drives @hat attach --rex@ against a real Rex server: the only check that
-- notices a Rex release changing its protocol or its snapshot format under
-- hat.
--
-- Opt-in: a bare @cabal test@ skips it. Set @HAT_REX=1@ and @HAT_REX_BIN@ to
-- a @rex@ executable to run it; opting in without the executable is a
-- misconfiguration and fails loud. The server it starts is private: its own
-- home, state and runtime directories under a fresh temporary directory,
-- and an environment holding nothing of the caller's.
--
-- With @HAT_REX_CAPTURE@ naming a directory, the run is also recorded
-- there as a corpus scenario for @test\/fixtures\/rex@: hat's own record of
-- the attach (@HAT_REX_LOG@) with the control transcript scrubbed of what
-- identifies the machine, and Rex's own text rendering of every terminal
-- still open at the end.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (forM, unless, void, when)
import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither, withObject, (.:), (.:?))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import System.Directory (createDirectoryIfMissing, doesPathExist, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (IOMode (..), hPutStrLn, stderr, withFile)
import System.Posix.Process (ProcessStatus (..))
import System.Posix.Temp (mkdtemp)
import System.Process qualified as P
import System.Timeout (timeout)
import Test.Hspec

import Hat.Geometry (Pos (..))
import Hat.PtyDriver
import Hat.Term.Cell qualified as Cell
import Hat.Term.Emulator qualified as Emu

main :: IO ()
main = do
    optIn <- (== Just "1") <$> lookupEnv "HAT_REX"
    unless optIn $ do
        hPutStrLn stderr "hat-rex-live: set HAT_REX=1 and HAT_REX_BIN to run against a real Rex server; skipping."
        exitSuccess
    mbin <- lookupEnv "HAT_REX_BIN"
    capture <- lookupEnv "HAT_REX_CAPTURE"
    case mbin of
        Nothing -> do
            hPutStrLn stderr "hat-rex-live: HAT_REX=1 but HAT_REX_BIN is unset (the path of a rex executable)."
            exitFailure
        Just bin -> do
            hat <- devHatBinary
            hspec $ describe "hat attach --rex against a real Rex server" $
                it "shows a session's active window and follows it" $
                    withRex bin (window hat capture)

-- | A private Rex server.
data Rex = Rex
    { bin :: FilePath
    , dir :: FilePath  -- ^ everything of the server's lives under here
    }

socketOf :: Rex -> FilePath
socketOf rex = rex.dir </> "rt" </> "server.sock"

-- | The whole environment of the server, of its command line client and so
-- of the shells in its terminals.
rexEnv :: Rex -> [(String, String)]
rexEnv rex =
    [ ("HOME", home), ("XDG_RUNTIME_DIR", rex.dir </> "run")
    , ("XDG_CONFIG_HOME", home </> ".config"), ("XDG_DATA_HOME", home </> ".local/share")
    , ("XDG_STATE_HOME", home </> ".local/state"), ("XDG_CACHE_HOME", home </> ".cache")
    , ("REX_RUNTIME_DIR", rex.dir </> "rt"), ("HISTFILE", "/dev/null")
    , ("PATH", "/usr/bin:/bin"), ("PS1", "$ "), ("LANG", "C"), ("TERM", "xterm-256color") ]
  where
    home = rex.dir </> "home"

-- | Run with a Rex server of its own, stopped and removed afterwards. The
-- directory's path is short: a Unix socket's is limited to 108 bytes.
withRex :: FilePath -> (Rex -> IO a) -> IO a
withRex bin body = bracket (mkdtemp "/tmp/hat-rex-") remove $ \dir -> do
    let rex = Rex { bin, dir }
    mapM_ (createDirectoryIfMissing True . (dir </>)) ["home", "run", "rt", "state"]
    withFile (dir </> "server.log") WriteMode $ \logH ->
        bracket (P.createProcess (P.proc bin
                    ["server", "run", "--restore=false", "--state-dir", dir </> "state"])
                    { P.env = Just (rexEnv rex), P.cwd = Just "/", P.std_in = P.NoStream
                    , P.std_out = P.UseHandle logH, P.std_err = P.UseHandle logH })
                (\(_, _, _, ph) -> do
                    void (rexCli rex ["server", "stop"]) `catch` \(_ :: SomeException) -> pure ()
                    done <- timeout 5_000_000 (P.waitForProcess ph)
                    when (isNothing done) (P.terminateProcess ph >> void (P.waitForProcess ph)))
                (\_ -> awaitTrue "the Rex server's socket" (doesPathExist (socketOf rex)) >> body rex)
  where
    remove d = removeDirectoryRecursive d `catch` \(_ :: SomeException) -> pure ()

-- | Run the @rex@ command line client against the private server; its
-- output, or a failed expectation naming what it said.
rexCli :: Rex -> [String] -> IO String
rexCli rex args = do
    (code, out, err) <- P.readCreateProcessWithExitCode
        (P.proc rex.bin ("--autostart=false" : args)) { P.env = Just (rexEnv rex), P.cwd = Just "/" } ""
    case code of
        ExitSuccess -> pure out
        ExitFailure n -> do
            expectationFailure ("rex " <> unwords args <> " exited " <> show n <> ": " <> out <> err)
            pure out

-- | Call a method of the server's API on the session; its result.
api :: Rex -> String -> Value -> IO Value
api rex method args = do
    out <- rexCli rex ["api", "call", "-s", "main", method, B8.unpack (BL.toStrict (Aeson.encode args))]
    either (\e -> fail (method <> ": " <> e)) pure (Aeson.eitherDecodeStrict (B8.pack out))

-- | A terminal started directly, with no login shell's startup files.
sh :: [String]
sh = ["--shell", "none", "-c", "/", "--", "/bin/sh"]

-- | The id a creating command printed.
created :: String -> Text
created = T.strip . T.pack

awaitTrue :: String -> IO Bool -> IO ()
awaitTrue what check = do
    r <- timeout 10_000_000 go
    maybe (expectationFailure ("timed out waiting for " <> what)) pure r
  where
    go = check >>= \ok -> unless ok (threadDelay 20_000 >> go)

-- | The screen's rows.
rows :: Driver -> IO [Text]
rows d = do
    scr <- Emu.snapshot d.screen
    pure [ Emu.screenRowText scr r | r <- [0 .. 23] ]

awaitRows :: String -> ([Text] -> Bool) -> Driver -> IO ()
awaitRows what ok = awaitWith what (fmap ok . rows)

-- | The scenario: one window of two panes at the attach, then every kind of
-- change a read-only client has to follow.
window :: FilePath -> Maybe FilePath -> Rex -> IO ()
window hat capture rex = do
    void (rexCli rex (["new", "main", "-c", "/", "--shell", "none", "--window", "one", "--", "/bin/sh"]))
    right <- created <$> rexCli rex (["split", "-s", "main"] <> sh)
    left <- firstBlock <$> api rex "session.view" (Aeson.object [])
    path <- fromMaybe "/usr/bin:/bin" <$> lookupEnv "PATH"
    terminfo <- lookupEnv "TERMINFO_DIRS"
    let env = [ ("PATH", path), ("TERM", "xterm-256color"), ("HOME", rex.dir </> "home") ]
            <> maybe [] (\v -> [("TERMINFO_DIRS", v)]) terminfo
            <> maybe [] (\v -> [("HAT_REX_LOG", v)]) capture
        send bid text = void (rexCli rex ["send", "-s", "main", "-b", T.unpack bid, text])
        on bid fields = Aeson.object (("block_id" .= bid) : fields)
    bracket (spawnDriver hat ["attach", "--rex", socketOf rex] env) closeDriver $ \d -> do
        let status ok = awaitRows "the status row" (ok . last) d
            border = T.any (== '\x2502')

        -- Two panes side by side, the right one focused.
        awaitRows "two prompts either side of a border"
            (\rs -> T.count "$" (top rs) == 2 && all border (init rs)) d
        status ("[main] 1:one*" `T.isPrefixOf`)
        column <- T.length . T.takeWhile (/= '\x2502') . top <$> rows d
        awaitWith "the cursor in the right pane"
            (\drv -> (\(p, shown) -> shown && p.col > column) <$> Emu.cursorState drv.screen) d

        -- Output lands in the pane it belongs to.
        send left "echo left-$((1+1))\n"
        send right "echo right-$((2+2))\n"
        awaitRows "each pane's own output" (\rs ->
            any (("left-2" `T.isPrefixOf`) . T.take column) rs
                && any (("right-4" `T.isPrefixOf`) . T.drop (column + 1)) rs) d

        -- Focus moves the cursor.
        void (rexCli rex ["focus", "-s", "main", "left"])
        awaitWith "the cursor in the left pane"
            (\drv -> (\(p, shown) -> shown && p.col < column) <$> Emu.cursorState drv.screen) d

        -- A resize in the middle of a stream.
        void (api rex "com.superlogical.terminal.resize"
            (on left ["args" .= Aeson.object ["columns" .= (30 :: Int), "rows" .= (5 :: Int)]]))
        send left "echo 123456789012345678901234567890wrapped\n"
        awaitRows "output wrapped at 30 columns" (any ("wrapped" `T.isPrefixOf`)) d

        -- A theme.
        void (api rex "com.superlogical.terminal.set_theme" (on left ["args" .= Aeson.object
            [ "foreground" .= ("#d6deeb" :: Text), "background" .= ("#011627" :: Text)
            , "palette" .= ["1=#ef5350" :: Text] ]]))
        awaitWith "the left pane in its theme's foreground" (\drv -> do
            scr <- Emu.snapshot drv.screen
            pure (fmap (.style.fg) (scr.cells V.!? 0 >>= (V.!? 0)) == Just (Cell.RGB 0xd6 0xde 0xeb))) d

        -- A program that exits in a terminal kept open.
        dead <- created <$> rexCli rex
            ["split", "-s", "main", "--split", "below", "--keep-open", "--shell", "none", "-c", "/"
            , "--", "/bin/sh", "-c", "echo bye; exit 3"]
        awaitScreen d "Pane is dead (status 3)"
        awaitScreen d "bye"

        -- A floating layer.
        void (api rex "session.float_block" (on right ["bounds" .= [0.25, 0.25, 0.5, 0.5 :: Double]]))
        awaitRows "the floating pane's border, its output inside" (\rs ->
            any (T.isInfixOf "\x250c\x2500") rs && any (T.isInfixOf "\x2502right-4") rs) d

        -- Zoom and back.
        void (rexCli rex ["zoom", "-s", "main", "-b", T.unpack left, "--on"])
        status (T.isInfixOf "1:one*Z")
        awaitRows "the zoomed pane alone" (not . any border . init) d
        void (rexCli rex ["zoom", "-s", "main", "-b", T.unpack left, "--off"])
        status (T.isInfixOf "1:one* ")
        awaitRows "the floating pane again" (any (T.isInfixOf "\x2502right-4")) d

        -- A second window, and back to the first.
        void (rexCli rex (["window", "new", "-s", "main", "two"] <> sh))
        status (T.isInfixOf "1:one 2:two*")
        void (rexCli rex ["send", "-s", "main", "echo in-two\n"])
        awaitRows "the new window's pane" (\rs -> any ("in-two" `T.isPrefixOf`) rs && not (any border (init rs))) d
        void (rexCli rex ["focus", "-s", "main", "1"])
        status (T.isInfixOf "1:one* 2:two")
        awaitScreen d "Pane is dead (status 3)"

        -- A pane closed.
        void (rexCli rex ["block", "close", "-s", "main", T.unpack dead])
        awaitRows "the dead pane gone" (not . any (T.isInfixOf "Pane is dead")) d

        -- A title.
        send left "printf '\\033]2;my-title\\007'\n"
        status (T.isInfixOf "\"my-title\" [read-only]")
        awaitRows "the title's command echoed" (any (T.isInfixOf "my-title") . init) d

        formats <- case capture of
            Nothing -> pure []
            Just _ -> do
                view <- api rex "session.view" (Aeson.object [])
                forM (allBlocks view) $ \bid -> do
                    r <- api rex "com.superlogical.terminal.format" (on bid [])
                    pure (Key.fromText bid, either (const Null) String
                        (parseEither (withObject "format" (.: "content")) r))

        typeInto d "\x02\&d"
        awaitExit d `shouldReturn` Exited ExitSuccess
        (B.isInfixOf "[detached]" <$> readIORef d.transcript) `shouldReturn` True

        case capture of
            Nothing -> pure ()
            Just out -> do
                BL.writeFile (out </> "format.json") (Aeson.encode (Object (KeyMap.fromList formats)) <> "\n")
                scrubTranscript (out </> "control.jsonl")
  where
    firstBlock = fromMaybe "" . (>>= listToMaybe) . blocksOf
    top = fromMaybe "" . listToMaybe
    blocksOf v = either (const Nothing) Just (parseEither viewBlocks v)
    allBlocks = fromMaybe [] . blocksOf
    viewBlocks = withObject "view" $ \o -> do
        ws <- o .:? "windows"
        fmap concat . forM (fromMaybe [] ws) $ withObject "window" $ \w -> do
            ls <- w .:? "layers"
            fmap concat . forM (fromMaybe [] ls) $ withObject "layer" $ \l -> do
                bs <- l .:? "blocks"
                forM (fromMaybe [] bs) (withObject "block" (.: "block_id"))

-- | Rewrite a recorded control transcript without what identifies the
-- machine it was recorded on: process ids become 1001, 1002, ... in order
-- of appearance, and the values of the keys below become fixed ones. The
-- scenario's README lists the rules.
scrubTranscript :: FilePath -> IO ()
scrubTranscript path = do
    raw <- B.readFile path
    pids <- newIORef Map.empty
    let scrub = \case
            Object o -> Object <$> KeyMap.traverseWithKey field o
            Array a -> Array <$> traverse scrub a
            v -> pure v
        field k v = case (Key.toText k, v) of
            ("pid", Number n) -> do
                seen <- readIORef pids
                case Map.lookup n seen of
                    Just p -> pure p
                    Nothing -> do
                        let p = Number (fromIntegral (1001 + Map.size seen))
                        p <$ writeIORef pids (Map.insert n p seen)
            (name, _) | Just fixed <- lookup name neutral, not (nested v) -> pure fixed
            _ -> scrub v
        nested = \case
            Object _ -> True
            Array _ -> True
            _ -> False
    scrubbed <- forM (B8.lines raw) $ \line ->
        case Aeson.decodeStrict line of
            Nothing -> fail ("a transcript line that is not JSON: " <> show (TE.decodeUtf8Lenient line))
            Just v -> BL.toStrict . Aeson.encode <$> scrub v
    B.writeFile path (B8.unlines scrubbed)
  where
    neutral =
        [ ("connected_at", String "2026-01-01T12:00:00.000000000+01:00")
        , ("display", String "uid 1000")
        , ("uid", Number 1000), ("gid", Number 1000), ("user_id", Number 1000)
        , ("user", String "user")
        , ("path", String "/usr/bin/bash") ]

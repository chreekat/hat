{-# LANGUAGE CPP #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import GHC.Foreign qualified as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import Network.Socket (Socket, close)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO
import System.Posix.Env.ByteString qualified as PB
import System.Posix.Process.ByteString qualified as PP
import System.Process
    ( CreateProcess (..), ProcessHandle, StdStream (..), createProcess
    , getProcessExitCode, proc )

import Hat.Client
import Hat.Client.Rex (runRexAttach)
import Hat.Client.RexArgs (RexTarget, rexAttachTarget)
import Hat.Command.Arg (Arg (..), argFromBytes, argLossy)
import Hat.Command.Parser (parseArgv, parseScript)
import Hat.Command.Script (Script (..), ScriptItem (..))
import Hat.Debug (prepareDebugSocket)
import Hat.Path (hatPath, render, (</:>))
import Hat.Server (resumeServer, runServer)
import Hat.Server.Reload (readableEras)
import Hat.Server.ReloadProbe
import Hat.Transport.Socket (ConnectFailure (..), connectTo, defaultSocketPath)
import Hat.Version (versionText)

#ifdef GHC_DEBUG
import GHC.Debug.Stub qualified
#endif
#ifdef HEAP_PROFILE
import Hat.HeapProfile (withHeapProfile)
#endif

data Cli = Cli
    { socketName :: Maybe String  -- ^ @-L@
    , socketPathOverride :: Maybe FilePath
    , configFile :: Maybe FilePath
    , controlMode :: Maybe ControlFlavour  -- ^ @-C@ once, or @-CC@
    , command :: [ByteString]  -- ^ the command words, as argv gave them
    , action :: CliAction
    }

-- | What an invocation asks of hat.
data CliAction
    = RunCommand    -- ^ run 'command' against the server
    | PrintVersion  -- ^ @-V@: print the version and exit, as tmux does

-- Default config: ~/.config/hat/hat.conf, if it exists.
resolveConfig :: Cli -> IO Cli
resolveConfig cli = case cli.configFile of
    Just _ -> pure cli
    Nothing -> do
        mhome <- lookupEnv "HOME"
        case mhome of
            Nothing -> pure cli
            Just home -> do
                let p = render (hatPath home </:> ".config" </:> "hat" </:> "hat.conf")
                exists <- doesFileExist p
                pure cli { configFile = if exists then Just p else Nothing }

main :: IO ()
main = do
    args <- getArgs
    case args of
        [a] | a == probeArg -> TIO.putStrLn (renderProbeAnswer readableEras)
        ("--server" : path : rest) -> heapProfiled path args $ do
            let (mhandover, cfgArgs) = takeReloadHandover rest
                mconfig = case cfgArgs of
                    (cfg : _) -> Just cfg
                    _ -> Nothing
            case mhandover of
                Just h -> withServerDebug path (resumeServer path mconfig h)
                Nothing -> withServerDebug path (runServer path mconfig)
        _ -> do
            -- The same words twice: decoded for the flags, raw for the command.
            raw <- PB.getArgs
            let cli = parseCli (zip args raw)
            case cli.action of
                PrintVersion -> TIO.putStrLn ("hat " <> versionText)
                RunCommand -> case rexAttachTarget cli.command of
                    Nothing -> clientMain =<< resolveConfig cli
                    Just target -> rexAttach cli target

-- | The server under 'withHeapProfile' in a @-fheap-profile@ build; as is in
-- any other.
heapProfiled :: FilePath -> [String] -> IO a -> IO a
#ifdef HEAP_PROFILE
heapProfiled = withHeapProfile
#else
heapProfiled _ _ = id
#endif

-- | Run the server as a ghc-debug debuggee on the socket 'prepareDebugSocket'
-- pins, so ghc-debug-brick can attach to the live process. Only the long-lived
-- server is a debuggee — one-shot client invocations are left alone, and so is
-- a server whose socket path would not fit an address. Without @-fghc-debug@
-- the stub is not linked and nothing listens, but the inherited sockets are
-- still released.
withServerDebug :: FilePath -> IO () -> IO ()
withServerDebug sock act = do
    mpath <- prepareDebugSocket sock
    maybe act (const (debuggee act)) mpath
  where
#ifdef GHC_DEBUG
    debuggee = GHC.Debug.Stub.withGhcDebug
#else
    debuggee = id
#endif

-- | Pull @--reload-handover PATH@ (the in-place reload marker
-- 'Hat.Server.cmdRestartServer' passes to its re-exec) out of the server
-- args, returning it and the remaining args (a leading config path, if any).
takeReloadHandover :: [String] -> (Maybe FilePath, [String])
takeReloadHandover = go (Nothing, [])
  where
    go (mh, keep) = \case
        ("--reload-handover" : h : rest) -> go (Just h, keep) rest
        (a : rest) -> go (mh, keep <> [a]) rest
        [] -> (mh, keep)

parseCli :: [(String, ByteString)] -> Cli
parseCli = go Cli
    { socketName = Nothing
    , socketPathOverride = Nothing
    , configFile = Nothing
    , controlMode = Nothing
    , command = []
    , action = RunCommand
    }
  where
    go cli ws = case map fst ws of
        [] -> cli
        ("-C" : _) -> go cli { controlMode = Just (moreControl cli) } (drop 1 ws)
        ("-CC" : _) -> go cli { controlMode = Just ControlDcs } (drop 1 ws)
        ("-L" : name : _) -> go cli { socketName = Just name } (drop 2 ws)
        ("-S" : path : _) -> go cli { socketPathOverride = Just path } (drop 2 ws)
        ("-f" : path : _) -> go cli { configFile = Just path } (drop 2 ws)
        -- -u asks for UTF-8, which hat's client always speaks.
        ("-u" : _) -> go cli (drop 1 ws)
        ("-V" : _) -> cli { action = PrintVersion }
        (arg : _)
            | Just v <- attached "-L" arg -> go cli { socketName = Just v } (drop 1 ws)
            | Just v <- attached "-S" arg ->
                go cli { socketPathOverride = Just v } (drop 1 ws)
            | Just v <- attached "-f" arg -> go cli { configFile = Just v } (drop 1 ws)
        _ -> cli { command = map snd ws }
    moreControl cli = maybe ControlLines (const ControlDcs) cli.controlMode
    attached flag arg = case splitAt 2 arg of
        (pre, v) | pre == flag && not (null v) -> Just v
        _ -> Nothing

-- | @attach --rex@: attach to a Rex server instead of a hat server. None of
-- the flags that pick or configure a hat server apply.
rexAttach :: Cli -> Either T.Text RexTarget -> IO ()
rexAttach cli = \case
    Left why -> refused why
    Right target
        | hatServerFlags -> refused "--rex cannot be combined with -L, -S, -f or -C"
        | otherwise -> runRexAttach target >>= reportEnd
  where
    hatServerFlags = isJust cli.socketName || isJust cli.socketPathOverride
        || isJust cli.configFile || isJust cli.controlMode
    refused why = do
        TIO.hPutStrLn stderr ("hat: " <> why)
        exitFailure

clientMain :: Cli -> IO ()
clientMain cli = do
    path <- maybe (defaultSocketPath (fromMaybe "default" cli.socketName)) pure cli.socketPathOverride
    let (hist, cmdArgs) = takeReattachHist cli.command
        cmds = map (map argFromBytes) (parseArgv cmdArgs)
    case cli.controlMode of
        Just flavour -> controlMode path cli.configFile flavour
            (if null cmds then [[Utf8Arg "new-session"]] else cmds)
        Nothing
            | null cmdArgs -> defaultClientCommand path cli.configFile
            | otherwise -> runCommandLine path cli.configFile (pure ()) hist cmds

-- | Run a command line from the shell: attach for one that grabs the
-- terminal, else run it as a command client. @answered@ runs once the
-- server first answers.
runCommandLine :: FilePath -> Maybe FilePath -> IO () -> [T.Text] -> [[Arg]] -> IO ()
runCommandLine path mconfig answered hist cmds = case cmds of
    [[Utf8Arg verb]] | verb `elem` ["attach", "attach-session"] ->
        attach path mconfig answered [] hist
    _ -> case terminalMode (map (map argLossy) cmds) of
        GrabsTerminal -> attach path mconfig answered cmds hist
        FireAndForget -> control path mconfig answered cmds

-- | A bare @hat@: run the server's @default-client-command@, as tmux's
-- server does for a client that sent no command. The client asks for it
-- itself, since its hello cannot say the command was left out, and asks as
-- a command client the server holds until its config has loaded, so even a
-- server this starts answers with its config's value. That connection
-- stays open until the server answers the next, so a server it started
-- cannot exit idle in between. A server too old to know the option is
-- attached to as a bare @hat@ always did.
defaultClientCommand :: FilePath -> Maybe FilePath -> IO ()
defaultClientCommand path mconfig = do
    (sock, origin) <- connectOrStart path mconfig
    r <- captureControl sock origin
        [["show-options", "-gv", "default-client-command"]]
    let release = close sock
    case r of
        Right out -> case parseScript (TE.decodeUtf8Lenient out) of
            Script items Nothing
                | Just cmds <- traverse (commandOf . snd) items ->
                    runCommandLine path mconfig release [] (map (map Utf8Arg) cmds)
                | otherwise -> failWith "conditionals and assignments are not supported here"
            Script _ (Just (_, e)) -> failWith e
        Left (Rejected _) -> attach path mconfig release [] []
        Left _ -> do
            hPutStrLn stderr "hat: server exited unexpectedly"
            exitFailure
  where
    commandOf = \case
        ScriptCommand argv -> Just argv
        _ -> Nothing
    failWith e = do
        hPutStrLn stderr ("hat: default-client-command: " <> T.unpack e)
        exitFailure

-- | Pull the internal @--reattach-hist NAME@ flags (repeated, one per MRU
-- session) out of a restarting client's argv, returning the names
-- most-recent-first and the argv without them. See 'restartClient'.
takeReattachHist :: [ByteString] -> ([T.Text], [ByteString])
takeReattachHist = go ([], [])
  where
    go (hist, keep) = \case
        ("--reattach-hist" : n : rest) -> go (hist <> [TE.decodeUtf8Lenient n], keep) rest
        (a : rest) -> go (hist, keep <> [a]) rest
        [] -> (hist, keep)

-- | @-C@: tmux control mode, started by the given command (a bare @-C@
-- starts a new session, as plain @hat@ does). See 'Hat.Client.runControlMode'.
controlMode :: FilePath -> Maybe FilePath -> ControlFlavour -> [[Arg]] -> IO ()
controlMode path mconfig flavour setup = do
    (sock, origin) <- connectOrStart path mconfig
    r <- runControlMode sock origin flavour setup
    case r of
        Right 0 -> pure ()
        Right n -> exitWith (ExitFailure n)
        Left (Rejected e) -> do
            B.hPut stderr ("hat: " <> e <> "\n")
            exitWith (ExitFailure 1)
        Left ServerDied -> do
            hPutStrLn stderr "hat: server exited unexpectedly"
            exitWith (ExitFailure 1)
        Left _ -> exitWith (ExitFailure 1)

attach :: FilePath -> Maybe FilePath -> IO () -> [[Arg]] -> [T.Text] -> IO ()
attach path mconfig answered setup hist = do
    -- Attaching from inside a pane of the *same* server ($TMUX names its
    -- socket) would render the session inside itself. Refuse, like tmux.
    -- Attaching to a different server, and control commands (list-sessions,
    -- send-keys, …), stay available to scripts running in panes.
    nested <- lookupEnv "TMUX"
    case nested of
        Just v | nestsOwnServer v path -> do
            hPutStrLn stderr
                "hat: sessions should be nested with care, unset TMUX to force"
            exitFailure
        _ -> pure ()
    (sock, origin) <- connectOrStart path mconfig
    reason <- runClient sock origin answered setup hist
    case reason of
        RestartRequested target hist' -> restartClient path mconfig target hist'
        _ -> reportEnd reason

-- | Tell the user how an attach ended, and exit accordingly.
reportEnd :: ExitReason -> IO ()
reportEnd = \case
    Detached -> putStrLn "[detached]"
    SessionEnded -> putStrLn "[exited]"
    -- Only a command client's commands finish.
    CommandsFinished _ -> putStrLn "[exited]"
    -- Acted on by the attach that can restart.
    RestartRequested _ _ -> pure ()
    ServerDied -> do
        hPutStrLn stderr "hat: server connection lost"
        exitWith (ExitFailure 1)
    Rejected e -> do
        B.hPut stderr ("hat: " <> e <> "\n")
        exitWith (ExitFailure 1)

-- | Re-exec @hat@ in place to reattach: the server told us to restart, so
-- replace this client image with a fresh @hat attach@ against the same socket
-- and config. Resolving @hat@ on @PATH@ (not @\/proc\/self\/exe@) is what lets
-- the restart pick up a just-installed build — the point of restart-client —
-- mirroring 'Hat.Server.resolveReloadTarget'. The attach targets the session
-- the farewell named, so each client rejoins its own; a nameless farewell (an
-- older server) falls back to a bare attach. The farewell's MRU session
-- history rides back as @--reattach-hist@ flags so @switch-client -l@ survives.
-- A @hat@ on PATH that cannot answer the probe is passed over for this very
-- binary (see Note [Probing a reload target]).
restartClient :: FilePath -> Maybe FilePath -> Maybe T.Text -> [T.Text] -> IO ()
restartClient path mconfig msess hist = do
    onPath <- findExecutable "hat"
    answered <- traverse (\p -> (p,) <$> probeReloadTarget p) onPath
    target <- localeBytes =<< case answered of
        Just (p, Answered _) -> pure p
        Just (p, NoAnswer _) -> do
            hPutStrLn stderr ("hat: " <> p <> " gave no reload-era answer; reattaching with this build")
            getExecutablePath
        Nothing -> getExecutablePath
    paths <- traverse localeBytes
        (["-S", path] <> maybe [] (\c -> ["-f", c]) mconfig)
    -- Names go out as UTF-8 whatever the locale: the client reads them so.
    let names = maybe [] (\s -> ["-t", TE.encodeUtf8 s]) msess
            <> concatMap (\n -> ["--reattach-hist", TE.encodeUtf8 n]) hist
    PP.executeFile target False (paths <> ["attach"] <> names) Nothing

-- | A path's bytes in the locale's encoding, the one 'getArgs' and
-- 'getExecutablePath' decoded it with.
localeBytes :: FilePath -> IO ByteString
localeBytes p = do
    enc <- getFileSystemEncoding
    GHC.withCStringLen enc p B.packCStringLen

control :: FilePath -> Maybe FilePath -> IO () -> [[Arg]] -> IO ()
control path mconfig answered cmds = do
    -- A list holding any session-creating command starts the server, like
    -- tmux (so @set -g … \; new -d@ works); anything else against a dead
    -- server is an error.
    let starters = ["new-session", "new", "start-server", "start",
                    "attach-session", "attach"] :: [T.Text]
        starts = \case
            (w : _) -> argLossy w `elem` starters
            [] -> False
    msock <- if any starts cmds
        then Right <$> connectOrStart path mconfig
        else fmap (, Joined) <$> connectTo path
    case msock of
        Left NoServer -> do
            hPutStrLn stderr "hat: no server running"
            exitFailure
        Left (ConnectFailed why) -> unreachable path why
        Right (sock, origin) -> do
            reason <- runControl sock origin answered cmds
            case reason of
                -- Bare, like tmux: scripts match on the exact error text
                -- (e.g. @duplicate session: NAME@), so no @hat: @ prefix.
                Rejected e -> do
                    B.hPut stderr (e <> "\n")
                    exitFailure
                ServerDied -> do
                    hPutStrLn stderr "hat: server exited unexpectedly"
                    exitFailure
                CommandsFinished n | n /= 0 -> exitWith (ExitFailure n)
                _ -> pure ()

-- | Connect, spawning the server first if none is running. The origin says
-- which happened: an 'Autostarted' invocation raced its own server's config
-- load for the first session, so the server holds its commands until startup
-- lands (see 'Hat.Server.startupGate').
connectOrStart :: FilePath -> Maybe FilePath -> IO (Socket, Autostart)
connectOrStart path mconfig = do
    msock <- connectTo path
    case msock of
        Right sock -> pure (sock, Joined)
        Left (ConnectFailed why) -> unreachable path why
        Left NoServer -> do
            server <- startServer path mconfig
            -- 10s of headroom: the fresh server forks, sets up its socket
            -- dir/lock, and loads config before it starts listening, which
            -- can take a while under heavy load.
            (, Autostarted) <$> waitForServer path mconfig server 1_000

-- | tmux's error for a socket path that cannot be connected to at all.
unreachable :: FilePath -> String -> IO a
unreachable path why = do
    hPutStrLn stderr ("error connecting to " <> path <> " (" <> why <> ")")
    exitFailure

-- Spawn the detached server via 'createProcess' rather than a manual
-- 'forkProcess'/'executeFile': createProcess does the fork+exec entirely
-- in C, so no Haskell runs in the child between them. The old approach
-- juggled fds in the forked child, which under parallel load could stall
-- before exec (the threaded-RTS fork hazard) — the server then never came
-- up and the client gave up with "server failed to start". @new_session@
-- setsid()s the daemon off the controlling tty.
startServer :: FilePath -> Maybe FilePath -> IO ProcessHandle
startServer path mconfig = do
    self <- getExecutablePath
    devIn <- openFile "/dev/null" ReadMode
    devOut <- openFile "/dev/null" WriteMode
    devErr <- openFile "/dev/null" WriteMode
    (_, _, _, ph) <- createProcess
        (proc self (["--server", path] <> maybe [] (: []) mconfig))
            { std_in = UseHandle devIn
            , std_out = UseHandle devOut
            , std_err = UseHandle devErr
            , new_session = True
            , close_fds = True
            }
    pure ph

-- | Poll until a server listens at @path@, keeping one of ours spawned until
-- one does.
waitForServer :: FilePath -> Maybe FilePath -> ProcessHandle -> Int -> IO Socket
waitForServer path mconfig server attempts
    | attempts <= 0 = do
        hPutStrLn stderr "hat: server failed to start"
        exitFailure
    | otherwise = do
        msock <- connectTo path
        case msock of
            Right sock -> pure sock
            Left (ConnectFailed why) -> unreachable path why
            Left NoServer -> do
                server' <- getProcessExitCode server >>= \case
                    Just _ -> startServer path mconfig
                    Nothing -> pure server
                threadDelay 10_000
                waitForServer path mconfig server' (attempts - 1)

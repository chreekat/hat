module Hat.Client.RexSpec (spec) where

import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Vector qualified as V
import Test.Hspec

import Hat.Client.Rex
import Hat.Client.RexArgs
import Hat.Geometry (Pos (..))
import Hat.Rex.Compose (PaneContent (..), TerminalContent (..))
import Hat.Rex.Pane (PaneView (..))
import Hat.Rex.Stream (Theme (..))
import Hat.Rex.View (Block (..), BlockId (..), terminalCreator)
import Hat.Term.Cell qualified as Cell
import Hat.Term.Caps (featurePresent, rgbColours)

spec :: Spec
spec = do
    describe "attach --rex arguments" $ do
        let target sock sess = Just (Right RexTarget { socket = sock, session = sess })

        it "takes a socket path" $
            rexAttachTarget ["attach", "--rex", "/run/rex/server.sock"]
                `shouldBe` target "/run/rex/server.sock" Nothing

        it "takes a unix:// endpoint" $
            rexAttachTarget ["attach-session", "--rex", "unix:///run/rex/server.sock"]
                `shouldBe` target "/run/rex/server.sock" Nothing

        it "takes a session with -t, before or after, apart or joined" $ do
            rexAttachTarget ["attach", "-t", "work", "--rex", "s.sock"] `shouldBe` target "s.sock" (Just "work")
            rexAttachTarget ["attach", "--rex", "s.sock", "-twork"] `shouldBe` target "s.sock" (Just "work")

        it "leaves every other command line to hat's own server" $ do
            rexAttachTarget ["attach", "-t", "work"] `shouldBe` Nothing
            rexAttachTarget ["send-keys", "--rex", "x"] `shouldBe` Nothing
            rexAttachTarget [] `shouldBe` Nothing

        it "refuses --rex with no endpoint" $ do
            rexAttachTarget ["attach", "--rex"] `shouldSatisfy` maybe False isLeft
            rexAttachTarget ["attach", "--rex", "-t", "work"] `shouldSatisfy` maybe False isLeft
            rexAttachTarget ["attach", "--rex", "unix://"] `shouldSatisfy` maybe False isLeft

        it "refuses an endpoint that is not a Unix socket" $
            rexAttachTarget ["attach", "--rex", "https://host.example/"] `shouldBe` Just
                (Left "only Unix socket endpoints are supported, not https://host.example/")

        it "refuses arguments it does not implement" $ do
            rexAttachTarget ["attach", "--rex", "s.sock", "-d"]
                `shouldBe` Just (Left "attach --rex does not take -d")
            rexAttachTarget ["attach", "--rex", "a.sock", "--rex", "b.sock"]
                `shouldSatisfy` maybe False isLeft

    describe "the local terminal" $ do
        let caps = ["clear=\\E[H\\E[2J", "cup=\\E[%i%p1%d;%p2%dH", "colors#256"]

        it "gets the default terminal-features, truecolour among them" $ do
            (rgbColours <$> localTerm "xterm-256color" caps Nothing) `shouldBe` Right True
            (featurePresent "clipboard" <$> localTerm "xterm-256color" caps Nothing)
                `shouldBe` Right True
            (rgbColours <$> localTerm "foot" caps Nothing) `shouldBe` Right True

        it "is refused when it cannot be drawn to" $
            localTerm "dumb" [] Nothing `shouldSatisfy` isLeft

    describe "what a pane draws" $ do
        let terminal = Block { blockId = BlockId "b", creatorName = Just terminalCreator }
            cell fg bg = Cell.glyphCell 'x' Cell.defaultStyle { Cell.fg = fg, Cell.bg = bg }
            cells = V.fromList [V.fromList [cell Cell.DefaultColor Cell.DefaultColor, cell (Cell.Indexed 1) (Cell.Indexed 4)]]
            at = Just Pos { row = 0, col = 1 }
            screen = Just (cells, at)

        it "is its terminal's screen and cursor, with the line its life gives its last row" $ do
            paneContent terminal (ViewTerminal Nothing Nothing) screen
                `shouldBe` Just (Terminal TerminalContent { cells, cursor = at, footer = Nothing })
            paneContent terminal (ViewTerminal Nothing (Just "Pane is dead")) screen
                `shouldBe` Just (Terminal TerminalContent { cells, cursor = at, footer = Just "Pane is dead" })

        it "is nothing before the terminal has anything to draw" $ do
            paneContent terminal ViewNothing Nothing `shouldBe` Nothing
            paneContent terminal (ViewTerminal Nothing Nothing) Nothing `shouldBe` Nothing

        it "is drawn in the default colours and palette the stream set" $ do
            let theme = Theme
                    { foreground = Cell.RGB 1 2 3, background = Cell.DefaultColor
                    , palette = Map.fromList [(1, Cell.RGB 9 9 9)] }
            paneContent terminal (ViewTerminal (Just theme) Nothing) screen
                `shouldBe` Just (Terminal TerminalContent
                    { cells = V.fromList [V.fromList
                        [ cell (Cell.RGB 1 2 3) Cell.DefaultColor
                        , cell (Cell.RGB 9 9 9) (Cell.Indexed 4) ]]
                    , cursor = at, footer = Nothing })

        it "is the words its life rests on, when it has no terminal to show" $
            paneContent terminal (ViewNotice "the pane's stream is not available") screen
                `shouldBe` Just (Notice "the pane's stream is not available")

        it "says of a block that is no terminal what made it" $ do
            paneContent terminal { creatorName = Just "com.superlogical.tunnel" } ViewNothing Nothing
                `shouldBe` Just (Notice "not a terminal: com.superlogical.tunnel")
            paneContent terminal { creatorName = Nothing } ViewNothing Nothing
                `shouldBe` Just (Notice "not a terminal: a block with no creator named")

    describe "detach keys" $ do
        it "detaches on C-b d, in one read or two" $ do
            detachKeys AwaitingKey "\x02\&d" `shouldBe` Nothing
            (detachKeys AwaitingKey "\x02" >>= \st -> detachKeys st "d") `shouldBe` Nothing

        it "detaches on a bare q" $
            detachKeys AwaitingKey "abq" `shouldBe` Nothing

        it "takes a d without the prefix, or a prefix without the d, as nothing" $ do
            detachKeys AwaitingKey "d" `shouldBe` Just AwaitingKey
            detachKeys AwaitingKey "\x02x" `shouldBe` Just AwaitingKey
            detachKeys AwaitingKey "\x02xd" `shouldBe` Just AwaitingKey

        it "does not take the key after the prefix as a bare q" $
            detachKeys AwaitingKey "\x02q" `shouldBe` Just AwaitingKey

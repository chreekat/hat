-- | One frame of a Rex session's active window: its panes at their places,
-- the borders between them and the status line, drawn with the scene and
-- status formats a hat server draws its own windows with, under hat's
-- default options.
module Hat.Rex.Compose
    ( PaneContent (..)
    , noticeContent
    , rexFrame
    , windowArea
    , statusRows
    ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.LocalTime (utc, utcToZonedTime)
import Data.Vector qualified as V

import Hat.Geometry
import Hat.Model.Ids (PaneId (..))
import Hat.Model.Options
import Hat.Rex.Layout
import Hat.Rex.View
import Hat.Server.Format (formatCtx)
import Hat.Server.Format qualified as Format
import Hat.Server.FormatDraw (styleCell)
import Hat.Server.Render
import Hat.Server.Scene
import Hat.Server.Status qualified as Status
import Hat.Server.Theme (terminalTheme)
import Hat.Term.Cell (Cell, blankCell, glyphCell)
import Hat.Term.Cell qualified as Cell

-- | What a pane shows.
data PaneContent = PaneContent
    { cells :: V.Vector (V.Vector Cell)
        -- ^ its screen, from its top left; clipped or padded to its place
    , cursor :: Maybe Pos
        -- ^ where on its screen the cursor shows, when it does
    , footer :: Maybe Text
        -- ^ a line about the pane, drawn over the last row of its place
    }
    deriving (Eq, Show)

-- | A pane showing words about itself in place of a screen.
noticeContent :: Text -> PaneContent
noticeContent t = PaneContent
    { cells = V.fromList
        [ V.fromList (map (`glyphCell` Cell.defaultStyle) (T.unpack l)) | l <- T.lines t ]
    , cursor = Nothing
    , footer = Nothing }

-- | The part of a terminal a window is drawn in, above the status rows.
-- A terminal with no row to spare shows no status.
windowArea :: Size -> Int -> Size
windowArea sz status
    | fromIntegral sz.rows > status = sz { rows = sz.rows - fromIntegral status }
    | otherwise = sz

-- | Draw a window over a terminal of a size, with the status rows under
-- it. A pane without content is blank. Gives the frame, and where the
-- terminal's cursor shows: in the focused pane, unless that cell is
-- outside the pane's place or under a pane in front.
rexFrame
    :: Size -> [V.Vector Cell] -> Window -> Map BlockId PaneContent -> (Frame, Maybe Pos)
rexFrame sz status win contents = (frame, cursor)
  where
    area = windowArea sz (length status)
    shownStatus = if area == sz then [] else status
    lay = windowLayout area win
    numbered = zip (map PaneId [0 ..]) (lay.tiled <> lay.floating)
    paneOf bid = listToMaybe [ pid | (pid, (b, _)) <- numbered, b == bid ]
    floats = drop (length lay.tiled) numbered
    scene = buildScene SceneInput
        { window = area, area
        , panes = markingOrder [ (pid, r) | (pid, (_, r)) <- take (length lay.tiled) numbered ]
        , paneStatus = PaneStatusOff
        , twoPane = lay.twoPane
        , scrollbars = Map.empty, scrollbarSide = ScrollbarRight, overlays = Map.empty
        , floats =
            [ FloatingPane { pane = pid, rect = r, lineSet = borderLines, status = PaneStatusOff }
            | (pid, (_, r)) <- floats ]
        , menu = Nothing }
    focused = win.focusedBlock >>= paneOf
    chrome = chromeFromCells $ sceneChrome ChromeLook
        { borderLines
        , lineSets = Map.empty
        , windowStyle = styleCell terminalTheme defaultOptions.paneBorderStyle
        , paneStyles = Map.fromList
            [ (pid, styleCell terminalTheme defaultOptions.paneActiveBorderStyle)
            | Just pid <- [focused] ]
        , scrollbarLooks = Map.empty
        , active = focused
        , marked = Nothing
        , numbers = Map.empty
        , paneLines = Map.empty
        , fillInside = blankCell, fillOutside = blankCell
        , arrows = Map.empty
        , menuCells = V.empty
        , isolates = False } scene
    borderLines = defaultOptions.paneBorderLines
    layers =
        [ PaneLayer { pane = pid, rect = r, cells = placed r c, gens = Nothing }
        | (pid, (bid, r)) <- numbered, Just c <- [Map.lookup bid contents] ]
    (panes, _) = composeRows area chrome layers V.empty V.empty
    frame = panes <> V.fromList
        [ V.generate (fromIntegral sz.cols) (\i -> fromMaybe blankCell (row V.!? i))
        | row <- shownStatus ]
    cursor = do
        bid <- win.focusedBlock
        pid <- paneOf bid
        r <- lookup bid (lay.tiled <> lay.floating)
        at <- Map.lookup bid contents >>= (.cursor)
        let pos = Pos { row = r.startRow + at.row, col = r.startCol + at.col }
        case scene V.!? pos.row >>= (V.!? pos.col) of
            Just (ScenePane p) | p == pid, pos.row < r.endRow, pos.col < r.endCol -> Just pos
            _ -> Nothing

-- | A pane's cells for its place: its footer, when it has one, over the
-- place's last row.
placed :: Rect -> PaneContent -> V.Vector (V.Vector Cell)
placed r c = case c.footer of
    Nothing -> c.cells
    Just t ->
        let height = r.endRow - r.startRow
            width = r.endCol - r.startCol
            line = V.fromList . take width $
                map (`glyphCell` Cell.defaultStyle { Cell.reverse = True }) (T.unpack t)
            body = V.generate (height - 1) (\i -> fromMaybe V.empty (c.cells V.!? i))
        in V.snoc body line

-- | The status line for a session's view, as wide as a terminal: hat's
-- default @status-format@ over what a Rex view can say. The session's
-- label stands as its name and each window's as its name, with its place
-- in the session's order, counted from one as Rex's own tools count it,
-- as its index; the right side holds the focused pane's title where one
-- is known.
statusRows :: Int -> View -> Map BlockId Text -> [V.Vector Cell]
statusRows width view titles = Status.statusRows ctx opts width
  where
    opts = applyEntry "status-right"
        (OVScalar "#{?pane_title,\"#{=21:pane_title}\" ,}[read-only]") defaultOptions
    numbered = zip [1 ..] view.windows :: [(Int, Window)]
    active = [ nw | nw@(_, w) <- numbered, Just w.windowId == view.activeWindow ]
    title = fromMaybe "" $ do
        (_, w) <- listToMaybe active
        bid <- w.focusedBlock
        Map.lookup bid titles
    vars = Map.union (Map.fromList $
        [ ("session_name", view.label), ("pane_title", title) ]
            <> concat [ [("window_index", number n), ("window_name", w.label)] | (n, w) <- active ])
        (optionFormats opts)
    windowVars :: (Int, Window) -> Map Text Text
    windowVars (n, w) =
        let current = Just w.windowId == view.activeWindow
            flags = (if current then "*" else "") <> maybe "" (const "Z") w.zoomedBlock
        in Map.fromList
            [ ("window_index", number n), ("window_name", w.label)
            , ("window_flags", flags), ("window_raw_flags", flags)
            , ("window_active", flag current), ("window_last_flag", "0")
            , ("window_bell_flag", "0"), ("window_activity_flag", "0")
            , ("window_silence_flag", "0") ]
    flag b = if b then "1" else "0" :: Text
    number = T.pack . show
    -- No default format reads the clock once status-right does not.
    epoch = utcToZonedTime utc (posixSecondsToUTCTime 0)
    ctx = (formatCtx vars (const "") epoch) { Format.windows = map windowVars numbered }

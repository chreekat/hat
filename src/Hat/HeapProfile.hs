-- | A server that profiles its own heap for as long as it runs, so a slow leak
-- can be read back from the census history instead of caught in the act.
module Hat.HeapProfile
    ( withHeapProfile
    , heapProfileRtsArgs
    , heapProfileStem
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (forever)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import GHC.Profiling (requestHeapCensus)
import GHC.RTS.Flags (DoHeapProfile (..), ProfFlags (..), getProfFlags)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, getXdgDirectory)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Posix.Process (executeFile)

-- | Run the server under a census every five minutes of wall-clock time,
-- re-execing this image with 'heapProfileRtsArgs' and the same @args@ first
-- unless its runtime already takes an info-table census. Each image decides
-- for itself, so a reload into a build without profiling stops it. Wrap the
-- whole server: the exec keeps every fd not marked close-on-exec.
withHeapProfile :: FilePath -> [String] -> IO a -> IO a
withHeapProfile sock args server = do
    prof <- getProfFlags
    case prof.doHeapProfile of
        HeapByInfoTable -> withAsync censuses (const server)
        _ -> do
            state <- getXdgDirectory XdgState "hat"
            stem <- heapProfileStem state sock <$> getCurrentTime
            createDirectoryIfMissing True (takeDirectory stem)
            self <- getExecutablePath
            executeFile self False (args <> heapProfileRtsArgs stem) Nothing
  where
    -- Each census forces a major GC, which on a multi-GB heap costs seconds.
    censuses = forever (threadDelay 300_000_000 *> requestHeapCensus)

-- | Where one image's profile goes, without extension: named after the server
-- socket and the image's start, so a successor image never truncates its
-- predecessor's files.
heapProfileStem :: FilePath -> FilePath -> UTCTime -> FilePath
heapProfileStem state sock start =
    state </> "heap" </> (takeFileName sock <> "-" <> stamp)
  where
    stamp = formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" start

-- | The RTS flags for a continuous info-table heap profile under @stem@.
heapProfileRtsArgs :: FilePath -> [String]
heapProfileRtsArgs stem =
    [ "+RTS"
    -- Census by info table; the eventlog's IPE map names each band's source.
    , "-hi"
    -- A timed census practically never: the runtime's timer stops while the
    -- server idles, so 'withHeapProfile' requests each one itself. (-i0
    -- would mean a census at every collection, each promoted to major.)
    , "-i1000000000"
    -- Heap samples only: scheduler events alone would dwarf them.
    , "-l-a"
    -- Readable while the server runs.
    , "--eventlog-flush-interval=60"
    , "-ol" <> stem <> ".eventlog"
    -- The census's .hp, otherwise written to the server's working directory.
    , "-po" <> stem
    , "-RTS"
    ]

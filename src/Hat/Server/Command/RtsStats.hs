-- | @show-rts-stats@: the server's own runtime counters, for diagnosing its
-- memory and GC load from inside a session.
module Hat.Server.Command.RtsStats
    ( cmdShowRtsStats
    , rtsStatsLines
    ) where

import Data.Text (Text)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)

import Hat.Model (tshow)
import Hat.Server.Command.Types (CommandImpl, Reply (..))

-- | @show-rts-stats@: one @name value@ line per counter. Needs the server's
-- runtime to keep statistics (@+RTS -T@, baked into the binary).
cmdShowRtsStats :: CommandImpl
cmdShowRtsStats _ _ = \case
    _ : _ -> pure [RErr "usage: show-rts-stats"]
    [] -> getRTSStatsEnabled >>= \case
        False -> pure [RErr "show-rts-stats: the server runs without +RTS -T"]
        True -> map ROutput . rtsStatsLines <$> getRTSStats

-- | The counters, named as "GHC.Stats" names them so its documentation
-- defines each one.
rtsStatsLines :: RTSStats -> [Text]
rtsStatsLines s =
    [ line "gcs" s.gcs
    , line "major_gcs" s.major_gcs
    , line "allocated_bytes" s.allocated_bytes
    , line "max_live_bytes" s.max_live_bytes
    , line "max_mem_in_use_bytes" s.max_mem_in_use_bytes
    , line "gcdetails_live_bytes" s.gc.gcdetails_live_bytes
    , line "gcdetails_mem_in_use_bytes" s.gc.gcdetails_mem_in_use_bytes
    , line "gc_cpu_ns" s.gc_cpu_ns
    , line "gc_elapsed_ns" s.gc_elapsed_ns
    , line "cpu_ns" s.cpu_ns
    , line "elapsed_ns" s.elapsed_ns
    ]
  where
    line :: Show a => Text -> a -> Text
    line name v = name <> " " <> tshow v

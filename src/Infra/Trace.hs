-- | The one sanctioned home for 'Debug.Trace' (profiling-and-benchmarks
-- spec §2.2; @.hlint.yaml@ forbids @Debug.Trace@ everywhere else).
-- 'withSpanIO' brackets an 'IO' action with a @START \<label\>@\/
-- @STOP \<label\>@ eventlog marker pair, via 'traceEventIO' — zero
-- runtime overhead unless the process is actually launched with
-- @+RTS -l@, and then inspectable as a labeled span in ThreadScope\/
-- @eventlog2html@. Used to mark the handful of multi-statement DB
-- operations (@Db.Tx@'s transaction wrappers, 'Db.Budget.loadBudgetHistory',
-- 'Db.Import.commitImportBatch') whose wall-clock cost is otherwise
-- invisible between two eventlog GC ticks.
module Infra.Trace (withSpanIO) where

import Control.Exception.Safe (bracket_)
import Data.Text (Text)
import qualified Data.Text as Text
import Debug.Trace (traceEventIO)

-- | Emits a @START \<label\>@ marker before @action@ runs and a
-- @STOP \<label\>@ marker once it's done — on an exception too
-- ('bracket_'), so a span that throws still closes instead of leaving
-- a dangling @START@ with no matching @STOP@ in the eventlog.
withSpanIO :: Text -> IO a -> IO a
withSpanIO label =
  bracket_
    (traceEventIO ("START " <> Text.unpack label))
    (traceEventIO ("STOP " <> Text.unpack label))

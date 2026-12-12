-- | The constructor of 'RuntimeStamp' and 'mkRuntimeStamp'. Every module
-- that imports this one, and what it takes:
--
-- * "Fisher.Task.Table": 'RuntimeStamp' (re-exported as an abstract type
--   without its constructor) and 'stampSource'.
-- * "Fisher.Task.Engine": 'RuntimeStamp' and 'mkRuntimeStamp' (minted once
--   when creating a live 'TaskEngine').
-- * "Fisher.Task.GraphBridge": 'RuntimeStamp' and 'mkRuntimeStamp' (for the
--   @"graph-runtime"@ stamp used when projecting kernel-verified results).
-- * Tests: "Fisher.Task.TableSpec" (and runtime engine/bridge specs, using
--   'mkRuntimeStamp' in test fixtures).
--
-- Nothing re-exports the 'RuntimeStamp' constructor or 'mkRuntimeStamp', so
-- code outside this list cannot forge runtime provenance to write into a
-- 'Fisher.Task.Table.ResultTable'. A new importer is a review item and goes
-- in this list.
module Fisher.Task.Table.Internal
  ( RuntimeStamp (..)
  , mkRuntimeStamp
  ) where

import Data.Text (Text)

-- | Sealed provenance token proving a 'Fisher.Task.Table.TableRow' was
-- recorded by trusted runtime code rather than fabricated by an LLM tool call.
newtype RuntimeStamp = RuntimeStamp {stampSource :: Text}
  deriving (Eq, Show)

-- | Mint a 'RuntimeStamp' naming the runtime source.
mkRuntimeStamp :: Text -> RuntimeStamp
mkRuntimeStamp = RuntimeStamp

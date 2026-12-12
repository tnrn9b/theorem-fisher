-- | Backward-compatible re-export of 'Fisher.JsonSchema' for MCP tool
-- @outputSchema@ validation.
module Fisher.Mcp.Schema
  ( validateSchema
  , pformat
  ) where

import Fisher.JsonSchema (pformat, validateSchema)

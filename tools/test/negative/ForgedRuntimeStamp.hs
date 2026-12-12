-- Must NOT compile: 'RuntimeStamp' is exported as an abstract type only from
-- 'Fisher.Task.Table', so callers cannot forge runtime provenance.
module ForgedRuntimeStamp where

import Fisher.Task.Table (RuntimeStamp)

forged :: RuntimeStamp
forged = RuntimeStamp "llm"

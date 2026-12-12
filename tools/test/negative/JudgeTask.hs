{-# LANGUAGE DataKinds #-}

-- Must NOT compile: the judge has no 'CanTask' instance, so it cannot
-- dispatch or manage sub-tasks.
module JudgeTask where

import Data.Proxy (Proxy (..))
import Fisher.Role (CanTask, Role (..))

requireTask :: CanTask r => Proxy r -> ()
requireTask _ = ()

bad :: ()
bad = requireTask (Proxy :: Proxy 'Judge)

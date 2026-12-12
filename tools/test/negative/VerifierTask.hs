{-# LANGUAGE DataKinds #-}

-- Must NOT compile: the verifier has no 'CanTask' instance, so it
-- cannot dispatch or manage sub-tasks.
module VerifierTask where

import Data.Proxy (Proxy (..))
import Fisher.Role (CanTask, Role (..))

requireTask :: CanTask r => Proxy r -> ()
requireTask _ = ()

bad :: ()
bad = requireTask (Proxy :: Proxy 'Verifier)

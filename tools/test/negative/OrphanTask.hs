{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- Must NOT compile: 'CanTask' is sealed (its superclass is not
-- exported), so an instance for the verifier written outside
-- "Fisher.Role" has no superclass instance.
module OrphanTask where

import Fisher.Role (CanTask, Role (..))

instance CanTask 'Verifier

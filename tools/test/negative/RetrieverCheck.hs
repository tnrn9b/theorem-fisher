{-# LANGUAGE DataKinds #-}

-- Must NOT compile: the retriever has no 'CanCheck' instance, so a job
-- in 'AgentM' 'Retriever cannot run the kernel check.
module RetrieverCheck where

import Fisher.Role (Role (..))
import Fisher.Role.Agent (AgentM, check)
import Fisher.Search.Check (Probe)

bad :: AgentM 'Retriever Probe
bad = check "theorem t : True := trivial" []

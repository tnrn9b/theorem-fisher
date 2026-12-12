{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

-- Must NOT compile: 'Worker' has no 'CanTask' instance, so it cannot
-- invoke 'createTaskBatch'.
module WorkerCreateBatch where

import Data.Proxy (Proxy (..))
import Fisher.Role (Role (..))
import Fisher.Task.Dag (TaskError, createTaskBatch)
import Fisher.Task.Types (TaskDag, TaskId, emptyDag)

bad :: Either TaskError ([TaskId], TaskDag)
bad = createTaskBatch (Proxy @'Worker) 0 [] emptyDag

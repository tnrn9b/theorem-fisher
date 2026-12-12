{-# LANGUAGE DataKinds #-}

-- | Pure 1:1 projection of a lemma search 'Graph' onto 'TaskDag',
-- 'TaskGroup's, and a runtime-stamped @"proof_results"@ 'ResultTable'.
module Fisher.Task.GraphBridge
  ( proofResultsTableName
  , nodeTaskId
  , projectGraphTable
  , projectGraphTasks
  ) where

import Data.Foldable (foldl')
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Role (Role (..))
import Fisher.Search.Graph (Graph (..), Node (..), NodeId, NodeStatus (..), Split (..), SplitId, SplitStatus (..))
import Fisher.Search.Scheduler (AttemptRecord (..))
import Fisher.Task.Dials (BehaviorDials)
import Fisher.Task.Engine (TaskSnapshot (..))
import Fisher.Task.Table
  ( CellVal (..)
  , ColType (..)
  , ResultTable
  , TableSchema (..)
  , defineTable
  , recordRuntimeRow
  )
import Fisher.Task.Table.Internal (RuntimeStamp, mkRuntimeStamp)
import Fisher.Task.Types

coord :: Proxy 'Coordinator
coord = Proxy

graphStamp :: RuntimeStamp
graphStamp = mkRuntimeStamp "graph-runtime"

-- | Name of the structured proof results table projected from 'Graph'.
proofResultsTableName :: Text
proofResultsTableName = "proof_results"

-- | Strict 1:1 mapping from 'NodeId' to 'TaskId' (@"N-" <> tshow nid@).
nodeTaskId :: NodeId -> TaskId
nodeTaskId nid = TaskId ("N-" <> tshow nid)

splitTaskId :: SplitId -> TaskId
splitTaskId sid = TaskId ("S-" <> tshow sid)

tshow :: Show a => a -> Text
tshow = T.pack . show

proofResultsSchema :: TableSchema
proofResultsSchema =
  TableSchema
    { tsName = proofResultsTableName
    , tsColumns =
        [ ("goal", ColText)
        , ("kind", ColText)
        , ("status", ColText)
        , ("attempts", ColInt)
        , ("dollars", ColDouble)
        , ("blocked_by", ColText)
        , ("note", ColText)
        ]
    , tsProtocol = "Kernel-verified Lean 4 lemma graph results"
    }

data GoalAttemptStats = GoalAttemptStats
  { gasCount :: !Int
  , gasDollars :: !Double
  , gasMinStart :: !Double
  , gasMaxEnd :: !Double
  }

collectAttemptStats :: [AttemptRecord] -> Map Text GoalAttemptStats
collectAttemptStats = foldl' step Map.empty
  where
    step acc ar =
      let cost = maybe 0.0 sanitizeDouble (arCost ar)
          st = sanitizeDouble (arStarted ar)
          en = sanitizeDouble (arEnded ar)
          add prev =
            GoalAttemptStats
              { gasCount = gasCount prev + 1
              , gasDollars = sanitizeDouble (gasDollars prev + cost)
              , gasMinStart = min (gasMinStart prev) st
              , gasMaxEnd = max (gasMaxEnd prev) en
              }
       in Map.insertWith (\_ old -> add old) (arGoal ar) (GoalAttemptStats 1 cost st en) acc

sanitizeDouble :: Double -> Double
sanitizeDouble d = if isNaN d || isInfinite d then 0.0 else d

-- | Map each parent 'NodeId' to the 'TaskId's of lemmas in its 'SAccepted'
-- or 'SDone' splits only. 'SFailed', 'SRejected', and 'SProposed' splits never
-- block the parent so a later-proved parent is never blocked by a failed split.
activeSplitBlockers :: Graph -> Map NodeId (Set TaskId)
activeSplitBlockers g =
  foldl'
    ( \acc sp ->
        if isLiveOrDone (sStatus sp)
          then Map.insertWith Set.union (sParent sp) (Set.fromList (map nodeTaskId (sLemmas sp))) acc
          else acc
    )
    Map.empty
    (IM.elems (gSplits g))

isLiveOrDone :: SplitStatus -> Bool
isLiveOrDone = \case
  SAccepted -> True
  SDone -> True
  _ -> False

-- | Project a 'Graph' and its attempt records into the runtime-stamped
-- @"proof_results"@ 'ResultTable'.
projectGraphTable :: Graph -> [AttemptRecord] -> Map Role Double -> ResultTable
projectGraphTable g attempts _roleDollars =
  either (error . ("GraphBridge.projectGraphTable invariant violated: " <>) . show) id $ do
    tbl0 <- defineTable coord proofResultsSchema
    let statsMap = collectAttemptStats attempts
        blockerMap = activeSplitBlockers g
    foldl'
      (\acc nd -> acc >>= insertNodeRow statsMap blockerMap nd)
      (Right tbl0)
      (IM.elems (gNodes g))
  where
    insertNodeRow statsMap blockerMap nd tbl =
      let nid = nId nd
          tid = nodeTaskId nid
          goal = nName nd
          kindTxt = if nDepth nd == 0 then "root" else "lemma"
          (statusTxt, noteTxt) = case nStatus nd of
            NOpen -> ("open", "")
            NProved -> ("proved", "")
            NFailed why -> ("failed", why)
          stats = Map.lookup goal statsMap
          attemptsCnt = max (nAttempts nd) (maybe 0 gasCount stats)
          dollars = maybe 0.0 gasDollars stats
          updatedAt = maybe 0.0 gasMaxEnd stats
          blockers = Map.findWithDefault Set.empty nid blockerMap
          blockedTxt = T.intercalate ", " (map unTaskId (Set.toAscList blockers))
          cells =
            Map.fromList
              [ ("goal", VText goal)
              , ("kind", VText kindTxt)
              , ("status", VText statusTxt)
              , ("attempts", VInt attemptsCnt)
              , ("dollars", VDouble dollars)
              , ("blocked_by", VText blockedTxt)
              , ("note", VText noteTxt)
              ]
       in recordRuntimeRow graphStamp updatedAt tid cells tbl

-- | Project a 'Graph' into a full 'TaskSnapshot' with 1:1 @Node <-> IdeaTask@,
-- split 'TaskGroup's, summary 'WorkTask's for accepted/done splits, and the
-- runtime-stamped @"proof_results"@ table.
projectGraphTasks :: BehaviorDials -> Graph -> [AttemptRecord] -> Map Role Double -> TaskSnapshot
projectGraphTasks dials g attempts roleDollars =
  TaskSnapshot
    { tsDag = dag
    , tsTables = Map.singleton proofResultsTableName (projectGraphTable g attempts roleDollars)
    , tsDials = dials
    }
  where
    statsMap = collectAttemptStats attempts
    blockerMap = activeSplitBlockers g
    orderedSplits = sortOn sId (IM.elems (gSplits g))

    parentIdeaFor :: Node -> Maybe TaskId
    parentIdeaFor nd
      | nDepth nd == 0 = Nothing
      | otherwise =
          let nid = nId nd
              liveMatches = [sp | sp <- orderedSplits, isLiveOrDone (sStatus sp), nid `elem` sLemmas sp]
              allMatches = [sp | sp <- orderedSplits, nid `elem` sLemmas sp]
           in nodeTaskId . sParent <$> listToMaybe (liveMatches <> allMatches)

    (baseTasks, baseAgents) = foldl' addNode (Map.empty, tdAgents emptyDag) (IM.elems (gNodes g))

    addNode (tMap, aMap) nd =
      let nid = nId nd
          tid = nodeTaskId nid
          wid = AgentId ("worker-" <> unTaskId tid)
          (status, mSummary) = case nStatus nd of
            NOpen -> (TPending, Nothing)
            NProved -> (TCompleted, Just "proved")
            NFailed why -> (TFailed why, Nothing)
          term = isTerminal status
          stats = Map.lookup (nName nd) statsMap
          createdAt = maybe 0.0 gasMinStart stats
          updatedAt = maybe 0.0 gasMaxEnd stats
          tn =
            TaskNode
              { tnId = tid
              , tnKind = IdeaTask
              , tnTitle = nName nd
              , tnDescription = nKey nd
              , tnDomain = "lean"
              , tnGroup = Nothing
              , tnOwner = wid
              , tnRole = Worker
              , tnStatus = status
              , tnBlockedBy = Map.findWithDefault Set.empty nid blockerMap
              , tnParentIdea = parentIdeaFor nd
              , tnReplacedBy = Nothing
              , tnCreatedAt = createdAt
              , tnUpdatedAt = updatedAt
              , tnSummary = mSummary
              , tnComputeKey = Nothing
              }
          ag =
            AgentRecord
              { agId = wid
              , agRole = Worker
              , agLifecycle = IdeaTask
              , agDomain = "lean"
              , agState = if term then AgTerminal else AgIdle
              , agAssigned = [tid | not term]
              , agHistory = [tid | term]
              , agSeq = max (if term then 1 else 0) (nAttempts nd)
              , agFollowUpSent = 0
              }
       in (Map.insert tid tn tMap, Map.insert wid ag aMap)

    (nextG, nextA, groupsMap, tasksWithSummaries, agentsWithSummaries, nodeGroupPrefs) =
      foldl' addSplit (1, 1, Map.empty, baseTasks, baseAgents, Map.empty) orderedSplits

    addSplit acc@(gIdx, aIdx, gMap, tMap, aMap, nGrp) sp =
      let sid = sId sp
          parentName = maybe ("node-" <> tshow (sParent sp)) nName (IM.lookup (sParent sp) (gNodes g))
          baseLabel = "split-" <> tshow sid <> "-" <> parentName
          memberIds = map nodeTaskId (sLemmas sp)
          gid = GroupId ("G-" <> tshow gIdx)
       in case sStatus sp of
            SFailed _ ->
              let grp =
                    TaskGroup
                      { tgId = gid
                      , tgLabel = baseLabel <> " (failed)"
                      , tgMembers = memberIds
                      , tgSummaryTask = Nothing
                      }
                  -- Only tag a member with the failed group if it is not already in a live/done group.
                  nGrp' = foldl' (\m tid -> Map.insertWith (\_ old -> old) tid gid m) nGrp memberIds
               in (gIdx + 1, aIdx, Map.insert gid grp gMap, tMap, aMap, nGrp')
            st | isLiveOrDone st ->
              let sumTid = splitTaskId sid
                  sumAid = AgentId ("summarizer-" <> tshow aIdx)
                  sumDone = st == SDone
                  sumStatus = if sumDone then TCompleted else TPending
                  lemmaNames = [nName lnd | lid <- sLemmas sp, Just lnd <- [IM.lookup lid (gNodes g)]]
                  splitTime = maximum (0.0 : [maybe 0.0 tnUpdatedAt (Map.lookup tid tMap) | tid <- memberIds])
                  sumNode =
                    TaskNode
                      { tnId = sumTid
                      , tnKind = WorkTask
                      , tnTitle = "Summarize " <> baseLabel
                      , tnDescription = "Summarize split " <> tshow sid <> " lemmas: " <> T.intercalate ", " lemmaNames
                      , tnDomain = "lean"
                      , tnGroup = Just gid
                      , tnOwner = sumAid
                      , tnRole = Summarizer
                      , tnStatus = sumStatus
                      , tnBlockedBy = Set.fromList memberIds
                      , tnParentIdea = Nothing
                      , tnReplacedBy = Nothing
                      , tnCreatedAt = splitTime
                      , tnUpdatedAt = splitTime
                      , tnSummary = if sumDone then Just ("split " <> tshow sid <> " closed " <> parentName) else Nothing
                      , tnComputeKey = Nothing
                      }
                  sumAgent =
                    AgentRecord
                      { agId = sumAid
                      , agRole = Summarizer
                      , agLifecycle = WorkTask
                      , agDomain = "lean"
                      , agState = AgIdle
                      , agAssigned = [sumTid | not sumDone]
                      , agHistory = [sumTid | sumDone]
                      , agSeq = if sumDone then 1 else 0
                      , agFollowUpSent = 0
                      }
                  grp =
                    TaskGroup
                      { tgId = gid
                      , tgLabel = baseLabel
                      , tgMembers = memberIds
                      , tgSummaryTask = Just sumTid
                      }
                  -- Live/done splits take precedence over failed groups for tnGroup metadata.
                  nGrp' = foldl' (\m tid -> Map.insert tid gid m) nGrp memberIds
               in ( gIdx + 1
                  , aIdx + 1
                  , Map.insert gid grp gMap
                  , Map.insert sumTid sumNode tMap
                  , Map.insert sumAid sumAgent aMap
                  , nGrp'
                  )
            _ -> acc

    finalTasks =
      Map.mapWithKey
        (\tid tn -> case tnGroup tn of
          Just _ -> tn
          Nothing -> tn {tnGroup = Map.lookup tid nodeGroupPrefs})
        tasksWithSummaries

    dag =
      TaskDag
        { tdTasks = finalTasks
        , tdAgents = agentsWithSummaries
        , tdGroups = groupsMap
        , tdNextTask = 1
        , tdNextAgent = nextA
        , tdNextGroup = nextG
        }

-- | Provenance-locked Knowledge Graph HTTP API (@/api/knowledge/*@).
--
-- Routes:
--
--   * @GET /api/knowledge/graph@: complete graph snapshot (claims, edges, counts).
--   * @GET /api/knowledge/claims?q=...&kind=...&min_priority=...&degree=...&id=...@
--   * @GET /api/knowledge/claims/<id>@: single claim with revision history.
--   * @POST /api/knowledge/findings@: create a finding backed by existing claims.
--   * @DELETE /api/knowledge/findings/<id>@: delete a finding.
module Fisher.UI.Api.Knowledge
  ( knowledgeApi
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BC
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V
import Network.HTTP.Types
  ( badRequest400
  , created201
  , methodNotAllowed405
  , notFound404
  , ok200
  , unprocessableEntity422
  )
import Network.Wai (Request (..))
import System.Directory (getCurrentDirectory)
import Text.Read (readMaybe)

import Fisher.Knowledge
import Fisher.UI.Api.Live (jsonBodyWith, textField)
import Fisher.UI.Response (Api, jsonResponse)

knowledgeApi :: FilePath -> Api
knowledgeApi fisherHome r = case pathInfo r of
  ["api", "knowledge", "graph"] -> Just <$> handleGraph
  ["api", "knowledge", "claims"] -> Just <$> handleClaims
  ["api", "knowledge", "claims", cid] -> Just <$> handleClaimDetail (ClaimId cid)
  ["api", "knowledge", "findings"] -> Just <$> handleCreateFinding
  ["api", "knowledge", "findings", cid] -> Just <$> handleDeleteFinding (ClaimId cid)
  _ -> pure Nothing
  where
    dbPath = defaultKnowledgeDbPath fisherHome

    withStore act = do
      cwd <- getCurrentDirectory
      withKnowledgeStore dbPath cwd act

    qParam k = case lookup k (queryString r) of
      Just (Just v) | not (BC.null v) -> Just (TE.decodeUtf8With TEE.lenientDecode v)
      _ -> Nothing

    errObj msg = object ["error" .= (msg :: Text)]

    handleGraph
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = withStore $ \ks -> jsonResponse ok200 <$> graphSnapshot ks

    handleClaims
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = withStore $ \ks -> do
          let eKind = maybe (Right Nothing) (fmap Just . parseKnowledgeType) (qParam "kind")
              ePrio = maybe (Right Nothing) (fmap Just . parseRecallPriority) (qParam "min_priority")
              mIds = (\s -> [ClaimId s]) <$> qParam "id"
              deg = fromMaybe 0 (qParam "degree" >>= readMaybe . T.unpack)
          case (eKind, ePrio) of
            (Left e, _) -> pure (jsonResponse badRequest400 (errObj e))
            (_, Left e) -> pure (jsonResponse badRequest400 (errObj e))
            (Right mk, Right mp) -> do
              let q =
                    ClaimQuery
                      { cqQuery = qParam "q"
                      , cqClaimIds = mIds
                      , cqKind = mk
                      , cqTaskId = qParam "task_id"
                      , cqSessionId = qParam "session_id"
                      , cqContentPattern = qParam "pattern"
                      , cqMinPriority = mp
                      , cqDegree = deg
                      }
              queryClaims ks q >>= \case
                Left (KnowledgeError e) -> pure (jsonResponse badRequest400 (errObj e))
                Right qr -> pure (jsonResponse ok200 qr)

    handleClaimDetail cid
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = withStore $ \ks ->
          getClaimById ks cid >>= \case
            Nothing -> pure (jsonResponse notFound404 (errObj ("Claim not found: " <> unClaimId cid)))
            Just rec -> do
              revs <- getClaimRevisions ks cid
              pure (jsonResponse ok200 (object ["claim" .= rec, "revisions" .= revs]))

    handleCreateFinding
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj -> do
              let mTitle = textField "title" obj
                  mContent = textField "content" obj
                  ePrio = maybe (Right RpMedium) parseRecallPriority (textField "recall_priority" obj)
                  srcs = case KM.lookup "sources" obj of
                    Just (Array arr) -> [ClaimId s | String s <- V.toList arr]
                    _ -> []
              case (mTitle, mContent, ePrio) of
                (Nothing, _, _) -> pure (jsonResponse badRequest400 (errObj "missing 'title'"))
                (_, Nothing, _) -> pure (jsonResponse badRequest400 (errObj "missing 'content'"))
                (_, _, Left e) -> pure (jsonResponse badRequest400 (errObj e))
                (Just title, Just content, Right prio) ->
                  withStore $ \ks ->
                    addFinding ks title content srcs prio (textField "task_id" obj) Nothing >>= \case
                      Left (KnowledgeError e) -> pure (jsonResponse unprocessableEntity422 (errObj e))
                      Right rec -> pure (jsonResponse created201 rec)

    handleDeleteFinding cid
      | requestMethod r /= "DELETE" = pure (jsonResponse methodNotAllowed405 (errObj "DELETE required"))
      | otherwise =
          let force = qParam "force" == Just "1" || qParam "force" == Just "true"
           in withStore $ \ks ->
                deleteFinding ks cid force >>= \case
                  Left (KnowledgeError e) -> pure (jsonResponse unprocessableEntity422 (errObj e))
                  Right ok -> pure (jsonResponse ok200 (object ["deleted" .= ok, "claim_id" .= cid]))

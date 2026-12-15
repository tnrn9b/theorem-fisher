-- | Claim-backed Markdown writeups HTTP API (@/api/writeups/*@).
--
-- Stores research writeups under @<FISHER_HOME>/writeups/<slug>.md@ and
-- resolves every inline @[[claim:C-...]]@ and @[[figure:C-...]]@ token
-- against the workspace Knowledge Graph, flagging any unresolved/fabricated
-- claim IDs.
module Fisher.UI.Api.Writeups
  ( writeupsApi
  , extractReferencedClaimIds
  ) where

import Control.Monad (forM)
import Data.Aeson (object, (.=))
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Network.HTTP.Types (badRequest400, created201, methodNotAllowed405, notFound404, ok200)
import Network.Wai (Request (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

import Fisher.Knowledge
import Fisher.UI.Api.Live (jsonBodyWith, textField)
import Fisher.UI.Response (Api, jsonResponse)

writeupsDir :: FilePath -> FilePath
writeupsDir fisherHome = fisherHome </> "writeups"

sanitizeSlug :: Text -> Text
sanitizeSlug raw =
  let cleaned = T.map (\c -> if isAlphaNum c || c == '-' || c == '_' then c else '-') (T.toLower (T.strip raw))
      trimmed = T.dropWhile (== '-') (T.dropWhileEnd (== '-') cleaned)
   in if T.null trimmed then "untitled-writeup" else T.take 80 trimmed

-- | Extract every unique @C-...@ ID referenced via @[[claim:...]]@ or @[[figure:...]]@.
extractReferencedClaimIds :: Text -> [ClaimId]
extractReferencedClaimIds = nub . go
  where
    go txt =
      case T.breakOn "[[" txt of
        (_, rest) | T.null rest -> []
        (_, rest) ->
          let afterOpen = T.drop 2 rest
           in case T.breakOn "]]" afterOpen of
                (inner, tailPart) | not (T.null tailPart) ->
                  let next = T.drop 2 tailPart
                   in case parseToken inner of
                        Just cid -> cid : go next
                        Nothing -> go next
                _ -> []
    parseToken raw =
      let s = T.strip raw
          body =
            if "claim:" `T.isPrefixOf` s
              then Just (T.drop 6 s)
              else
                if "figure:" `T.isPrefixOf` s
                  then Just (T.drop 7 s)
                  else Nothing
       in case body of
            Nothing -> Nothing
            Just b ->
              let cid = T.strip (T.takeWhile (/= ':') b)
               in if "C-" `T.isPrefixOf` cid && T.length cid >= 4
                    then Just (ClaimId cid)
                    else Nothing

writeupsApi :: FilePath -> Api
writeupsApi fisherHome r = case pathInfo r of
  ["api", "writeups"] -> Just <$> handleList
  ["api", "writeups", "read"] -> Just <$> handleRead
  ["api", "writeups", "save"] -> Just <$> handleSave
  _ -> pure Nothing
  where
    dir = writeupsDir fisherHome
    dbPath = defaultKnowledgeDbPath fisherHome
    errObj msg = object ["error" .= (msg :: Text)]
    qParam k = case lookup k (queryString r) of
      Just (Just v) | not (BC.null v) -> Just (TE.decodeUtf8With TEE.lenientDecode v)
      _ -> Nothing

    handleList
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = do
          ex <- doesDirectoryExist dir
          if not ex
            then pure (jsonResponse ok200 (object ["writeups" .= ([] :: [Text])]))
            else do
              files <- sort . filter (\f -> takeExtension f == ".md") <$> listDirectory dir
              items <- forM files $ \f -> do
                body <- TIO.readFile (dir </> f)
                let refs = extractReferencedClaimIds body
                    slug = T.pack (dropExtension f)
                pure (object ["slug" .= slug, "file" .= f, "claim_count" .= length refs])
              pure (jsonResponse ok200 (object ["writeups" .= items]))

    handleRead
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = case qParam "slug" of
          Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'slug' query parameter"))
          Just rawSlug -> do
            let slug = sanitizeSlug rawSlug
                path = dir </> (T.unpack slug <> ".md")
            ex <- doesFileExist path
            if not ex
              then pure (jsonResponse notFound404 (errObj ("Writeup not found: " <> slug)))
              else do
                body <- TIO.readFile path
                let refs = extractReferencedClaimIds body
                cwd <- getCurrentDirectory
                (resolvedMap, unresolved) <- withKnowledgeStore dbPath cwd $ \ks -> do
                  pairs <- forM refs $ \cid -> (cid,) <$> getClaimById ks cid
                  let found = Map.fromList [(unClaimId cid, rec) | (cid, Just rec) <- pairs]
                      missing = [unClaimId cid | (cid, Nothing) <- pairs]
                  pure (found, missing)
                pure $
                  jsonResponse
                    ok200
                    ( object
                        [ "slug" .= slug
                        , "content" .= body
                        , "referenced_ids" .= map unClaimId refs
                        , "resolved_claims" .= resolvedMap
                        , "unresolved_ids" .= unresolved
                        ]
                    )

    handleSave
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 524288 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case (textField "slug" obj, textField "content" obj) of
                (Nothing, _) -> pure (jsonResponse badRequest400 (errObj "missing 'slug'"))
                (_, Nothing) -> pure (jsonResponse badRequest400 (errObj "missing 'content'"))
                (Just rawSlug, Just content) -> do
                  createDirectoryIfMissing True dir
                  let slug = sanitizeSlug rawSlug
                      path = dir </> (T.unpack slug <> ".md")
                  TIO.writeFile path content
                  let refs = extractReferencedClaimIds content
                  cwd <- getCurrentDirectory
                  (resolvedMap, unresolved) <- withKnowledgeStore dbPath cwd $ \ks -> do
                    pairs <- forM refs $ \cid -> (cid,) <$> getClaimById ks cid
                    let found = Map.fromList [(unClaimId cid, rec) | (cid, Just rec) <- pairs]
                        missing = [unClaimId cid | (cid, Nothing) <- pairs]
                    pure (found, missing)
                  pure $
                    jsonResponse
                      created201
                      ( object
                          [ "slug" .= slug
                          , "path" .= path
                          , "referenced_ids" .= map unClaimId refs
                          , "resolved_claims" .= resolvedMap
                          , "unresolved_ids" .= unresolved
                          ]
                      )

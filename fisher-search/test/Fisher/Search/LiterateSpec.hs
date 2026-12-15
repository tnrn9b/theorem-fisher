module Fisher.Search.LiterateSpec (spec) where

import Data.Aeson (ToJSON (..), Value (..), decode, encode)
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Search.Literate

mustRight :: (Show e) => Either e a -> IO a
mustRight = \case
  Right a -> pure a
  Left e -> expectationFailure ("expected Right, got Left: " <> show e) >> fail "unreachable"

mustLeft :: (Show a) => Either Text a -> IO Text
mustLeft = \case
  Left e -> pure e
  Right a -> expectationFailure ("expected Left, got Right: " <> show a) >> fail "unreachable"

mustBlock :: Text -> LiterateDoc -> IO LiterateBlock
mustBlock shortNm doc =
  case [b | b <- ldBlocks doc, lbShortName b == shortNm] of
    (b : _) -> pure b
    [] ->
      expectationFailure
        ("missing block " <> T.unpack shortNm <> " in: " <> show (map lbShortName (ldBlocks doc)))
        >> fail "unreachable"

hasKey :: (ToJSON a) => Text -> a -> Bool
hasKey k v = case toJSON v of
  Object obj -> KM.member (AK.fromText k) obj
  _ -> False

spec :: Spec
spec = do
  describe "Fisher.Search.Literate" $ do
    describe "parseDocSpec" $ do
      it "extracts @english, @spec, @req, @proof, @abstract, and @headline markers" $ do
        let raw =
              T.unlines
                [ "/--"
                , "  @abstract: Module abstract override."
                , "  @english: Proves preservation for every state."
                , "    Across arbitrary steps."
                , "  @spec: forall s, inv s -> inv (step s)"
                , "  @req: FIPS-197-5.1, REQ-2 REQ-3"
                , "  @proof: Structural induction on execution trace."
                , "  @headline"
                , "-/"
                ]
            p = parseDocSpec raw
        pdsAbstract p `shouldBe` Just "Module abstract override."
        pdsEnglish p `shouldBe` Just "Proves preservation for every state.\nAcross arbitrary steps."
        pdsSpec p `shouldBe` Just "forall s, inv s -> inv (step s)"
        pdsReqs p `shouldBe` ["FIPS-197-5.1", "REQ-2", "REQ-3"]
        pdsProof p `shouldBe` Just "Structural induction on execution trace."
        pdsHeadline p `shouldBe` True

      it "extracts single-line inline @ markers" $ do
        let p = parseDocSpec "/-- @english: Proves safety. @spec: safe x @req: FIPS-1, FIPS-2 -/"
        pdsEnglish p `shouldBe` Just "Proves safety."
        pdsSpec p `shouldBe` Just "safe x"
        pdsReqs p `shouldBe` ["FIPS-1", "FIPS-2"]
        pdsHeadline p `shouldBe` False

      it "falls back to pdsPlainBody when no @ markers exist" $ do
        let p = parseDocSpec "/--\n  Plain Lean docstring without tags.\n  Second line.\n-/"
        pdsAbstract p `shouldBe` Nothing
        pdsEnglish p `shouldBe` Nothing
        pdsSpec p `shouldBe` Nothing
        pdsProof p `shouldBe` Nothing
        pdsReqs p `shouldBe` []
        pdsHeadline p `shouldBe` False
        pdsPlainBody p `shouldBe` "Plain Lean docstring without tags.\nSecond line."

    describe "buildLiterateDoc and macro recognition" $ do
      it "builds multi-file Lake LiterateDoc with roles, statuses, doc-specs, and literate_spec macros" $ do
        withSystemTempDirectory "fisher-literate-proj" $ \tmp -> do
          let projDir = tmp </> "proj"
              homeDir = tmp </> "home"
          createDirectoryIfMissing True projDir
          createDirectoryIfMissing True homeDir
          TIO.writeFile (projDir </> "lakefile.toml") "name = \"demo\"\n"
          TIO.writeFile
            (projDir </> "Main.lean")
            ( T.unlines
                [ "/-!"
                , "Core invariants for the demo module."
                , "-/"
                , ""
                , "/-- @english: Proves right identity of addition. @spec: n + 0 = n @req: FIPS-1 -/"
                , "theorem clean_thm (n : Nat) : n + 0 = n := by"
                , "  exact Nat.add_zero n"
                , ""
                , "private lemma helper_lem : True := trivial"
                , ""
                , "theorem open_thm : 1 = 2 := by"
                , "  sorry"
                , ""
                , "theorem nat_thm : 1 + 1 = 2 := by"
                , "  native_decide"
                ]
            )
          TIO.writeFile
            (projDir </> "Macros.lean")
            ( T.unlines
                [ "import FisherLiterate"
                , ""
                , "theorem before_macro : True := trivial"
                , ""
                , "literate_spec"
                , "  english := \"Addition commutes for natural numbers.\""
                , "  spec := \"a + b = b + a\""
                , "  req := \"FIPS-2, FIPS-3\""
                , "  proof := \"By Nat.add_comm.\""
                , "theorem macro_thm (a b : Nat) : a + b = b + a := Nat.add_comm a b"
                ]
            )

          docMain <- buildLiterateDoc homeDir projDir (Just "Main.lean") >>= mustRight
          ldProjectFiles docMain `shouldBe` ["Macros.lean", "Main.lean"]
          ldActiveFile docMain `shouldBe` "Main.lean"
          ldAbstract docMain `shouldBe` "Core invariants for the demo module."
          ldAbstractSource docMain `shouldBe` ProseInSource
          ldHasMacroSupport docMain `shouldBe` True
          ldIsUpload docMain `shouldBe` False

          cleanBlk <- mustBlock "clean_thm" docMain
          lbRole cleanBlk `shouldBe` RoleHeadline
          lbStatus cleanBlk `shouldBe` StatusChecked
          lbVerificationTier cleanBlk `shouldBe` TierStatic
          lbProseSource cleanBlk `shouldBe` ProseInSource
          lbRequirementIds cleanBlk `shouldBe` ["FIPS-1"]
          lbEnglish cleanBlk `shouldBe` "Proves right identity of addition."
          lbSpec cleanBlk `shouldBe` "n + 0 = n"

          helperBlk <- mustBlock "helper_lem" docMain
          lbRole helperBlk `shouldBe` RoleDetail
          lbStatus helperBlk `shouldBe` StatusChecked

          sorryBlk <- mustBlock "open_thm" docMain
          lbRole sorryBlk `shouldBe` RoleHeadline
          lbStatus sorryBlk `shouldBe` StatusUnproved

          natBlk <- mustBlock "nat_thm" docMain
          lbStatus natBlk `shouldBe` StatusFlagged

          docMacros <- buildLiterateDoc homeDir projDir (Just "Macros.lean") >>= mustRight
          ldActiveFile docMacros `shouldBe` "Macros.lean"
          ldHasMacroSupport docMacros `shouldBe` True
          beforeBlk <- mustBlock "before_macro" docMacros
          lbLean beforeBlk `shouldBe` "theorem before_macro : True := trivial"
          macroBlk <- mustBlock "macro_thm" docMacros
          lbProseSource macroBlk `shouldBe` ProseInSource
          lbRole macroBlk `shouldBe` RoleHeadline
          lbEnglish macroBlk `shouldBe` "Addition commutes for natural numbers."
          lbSpec macroBlk `shouldBe` "a + b = b + a"
          lbRequirementIds macroBlk `shouldBe` ["FIPS-2", "FIPS-3"]
          lbProofSummary macroBlk `shouldBe` Just "By Nat.add_comm."

      it "supports in-memory uploads via buildLiterateDocFromFiles" $ do
        withSystemTempDirectory "fisher-literate-upload" $ \homeDir -> do
          doc <-
            buildLiterateDocFromFiles
              homeDir
              "upload:1/Demo.lean"
              [("Demo.lean", "theorem up_thm : True := trivial\n")]
              Nothing
              >>= mustRight
          ldIsUpload doc `shouldBe` True
          ldRoot doc `shouldBe` "upload:1/Demo.lean"
          ldActiveFile doc `shouldBe` "Demo.lean"
          blk <- mustBlock "up_thm" doc
          lbStatus blk `shouldBe` StatusChecked
          lbProseSource blk `shouldBe` ProseFallback

    describe "hash-locked sidecar cache and staleness detection" $ do
      it "marks matching sidecar entries fresh and flips to stale on single-character mutation" $ do
        withSystemTempDirectory "fisher-literate-sidecar" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Stale.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile
            leanPath
            ( T.unlines
                [ "/-- @english: Authoritative docstring. -/"
                , "theorem auth_thm : True := trivial"
                , ""
                , "theorem target_thm : 1 + 1 = 2 := by"
                , "  rfl"
                ]
            )
          doc0 <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          auth0 <- mustBlock "auth_thm" doc0
          target0 <- mustBlock "target_thm" doc0
          lbProseSource auth0 `shouldBe` ProseInSource
          lbProseSource target0 `shouldBe` ProseFallback

          let sc =
                SidecarFile
                  { sfVersion = 1
                  , sfDocAbstract = Nothing
                  , sfBlocks =
                      M.fromList
                        [ ( lbId auth0
                          , SidecarEntry
                              { seSourceSha256 = lbContentHash auth0
                              , seEnglish = "Should never override in-source prose."
                              , seSpec = "ignored"
                              , seProofSummary = Nothing
                              , seGeneratedAt = "2026-12-15T12:00:00Z"
                              , seModel = "test-model"
                              }
                          )
                        , ( lbId target0
                          , SidecarEntry
                              { seSourceSha256 = lbContentHash target0
                              , seEnglish = "One plus one equals two."
                              , seSpec = "1 + 1 = 2"
                              , seProofSummary = Just "By reflexivity."
                              , seGeneratedAt = "2026-12-15T12:00:00Z"
                              , seModel = "test-model"
                              }
                          )
                        ]
                  }
              scDoc = applySidecar sc doc0
          authFresh <- mustBlock "auth_thm" scDoc
          targetFresh <- mustBlock "target_thm" scDoc
          lbProseSource authFresh `shouldBe` ProseInSource
          lbEnglish authFresh `shouldBe` "Authoritative docstring."
          lbProseSource targetFresh `shouldBe` ProseSidecarFresh
          lbEnglish targetFresh `shouldBe` "One plus one equals two."
          lbProofSummary targetFresh `shouldBe` Just "By reflexivity."

          let scPath = sidecarPathFor homeDir (ldRoot doc0) False
          saveSidecar scPath sc
          loaded <- loadSidecar scPath
          loaded `shouldBe` Just sc

          -- Mutate a single character in target_thm (1 -> 2) and rebuild
          TIO.writeFile
            leanPath
            ( T.unlines
                [ "/-- @english: Authoritative docstring. -/"
                , "theorem auth_thm : True := trivial"
                , ""
                , "theorem target_thm : 1 + 2 = 2 := by"
                , "  rfl"
                ]
            )
          docMut <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          targetMut <- mustBlock "target_thm" docMut
          lbProseSource targetMut `shouldBe` ProseSidecarStale
          lbEnglish targetMut `shouldBe` "One plus one equals two."

      it "falls back to structural statement (not stale lbSpec) when buildSidecarEntries sees empty spec on ProseSidecarStale" $ do
        withSystemTempDirectory "fisher-literate-stale-spec" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "StaleSpec.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile leanPath "theorem target_thm : 1 + 1 = 2 := by\n  rfl\n"
          doc0 <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          blk0 <- mustBlock "target_thm" doc0
          let oldSc =
                SidecarFile
                  { sfVersion = 1
                  , sfDocAbstract = Nothing
                  , sfBlocks =
                      M.singleton
                        (lbId blk0)
                        SidecarEntry
                          { seSourceSha256 = lbContentHash blk0
                          , seEnglish = "Old English summary."
                          , seSpec = "OLD_STALE_SPEC: 1 + 1 = 2"
                          , seProofSummary = Nothing
                          , seGeneratedAt = "2026-12-15T12:00:00Z"
                          , seModel = "test-model"
                          }
                  }
          saveSidecar (sidecarPathFor homeDir (ldRoot doc0) False) oldSc

          TIO.writeFile leanPath "theorem target_thm : 2 + 2 = 4 := by\n  rfl\n"
          docStale <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          blkStale <- mustBlock "target_thm" docStale
          lbProseSource blkStale `shouldBe` ProseSidecarStale
          lbSpec blkStale `shouldBe` "OLD_STALE_SPEC: 1 + 1 = 2"

          let parsedResp = M.singleton (lbId blkStale) ("Updated English summary.", "", Nothing)
              newEntries = buildSidecarEntries "2026-12-15T13:00:00Z" "test-model" [blkStale] parsedResp
          case M.lookup (lbId blkStale) newEntries of
            Nothing -> expectationFailure "expected new SidecarEntry for stale block"
            Just entry -> do
              seEnglish entry `shouldBe` "Updated English summary."
              seSpec entry `shouldNotBe` "OLD_STALE_SPEC: 1 + 1 = 2"
              seSpec entry `shouldSatisfy` T.isInfixOf "2 + 2 = 4"
              let docFresh = applySidecar (SidecarFile 1 Nothing newEntries) docStale
              blkFresh <- mustBlock "target_thm" docFresh
              lbProseSource blkFresh `shouldBe` ProseSidecarFresh
              lbSpec blkFresh `shouldSatisfy` T.isInfixOf "2 + 2 = 4"

      it "does not leak a project-root sidecar abstract from file A into file B as stale" $ do
        withSystemTempDirectory "fisher-literate-multi-sidecar" $ \tmp -> do
          let homeDir = tmp </> "home"
              projDir = tmp </> "proj"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True projDir
          TIO.writeFile (projDir </> "lakefile.toml") "name = \"multi\"\n"
          TIO.writeFile (projDir </> "A.lean") "theorem thm_a : True := trivial\n"
          TIO.writeFile (projDir </> "B.lean") "theorem thm_b : True := trivial\n"

          docA <- buildLiterateDoc homeDir projDir (Just "A.lean") >>= mustRight
          let scRoot =
                SidecarFile
                  { sfVersion = 1
                  , sfDocAbstract =
                      Just
                        SidecarAbstract
                          { saFilesSha256 = docContentHash docA
                          , saText = "Synthesized abstract for A only."
                          , saGeneratedAt = "2026-12-15T12:00:00Z"
                          , saModel = "test-model"
                          }
                  , sfBlocks = M.empty
                  }
          saveSidecar (sidecarPathFor homeDir (ldRoot docA) False) scRoot

          docAFresh <- buildLiterateDoc homeDir projDir (Just "A.lean") >>= mustRight
          ldAbstract docAFresh `shouldBe` "Synthesized abstract for A only."
          ldAbstractSource docAFresh `shouldBe` ProseSidecarFresh

          docB <- buildLiterateDoc homeDir projDir (Just "B.lean") >>= mustRight
          ldAbstractSource docB `shouldBe` ProseFallback
          ldAbstract docB `shouldSatisfy` (not . T.isInfixOf "Synthesized abstract for A only.")

      it "prefers file-specific upload sidecars over root upload sidecars without leaking abstracts" $ do
        withSystemTempDirectory "fisher-literate-upload-sidecar" $ \homeDir -> do
          let files =
                [ ("A.lean", "theorem thm_a : True := trivial\n")
                , ("B.lean", "theorem thm_b : True := trivial\n")
                ]
          docA0 <- buildLiterateDocFromFiles homeDir "upload:2" files (Just "A.lean") >>= mustRight
          blkA <- mustBlock "thm_a" docA0
          let rootSc =
                SidecarFile
                  { sfVersion = 1
                  , sfDocAbstract =
                      Just
                        SidecarAbstract
                          { saFilesSha256 = docContentHash docA0
                          , saText = "Root abstract for A."
                          , saGeneratedAt = "2026-12-15T12:00:00Z"
                          , saModel = "test-model"
                          }
                  , sfBlocks =
                      M.singleton
                        (lbId blkA)
                        SidecarEntry
                          { seSourceSha256 = lbContentHash blkA
                          , seEnglish = "From root upload sidecar."
                          , seSpec = "True"
                          , seProofSummary = Nothing
                          , seGeneratedAt = "2026-12-15T12:00:00Z"
                          , seModel = "test-model"
                          }
                  }
              fileSc =
                SidecarFile
                  { sfVersion = 1
                  , sfDocAbstract = Nothing
                  , sfBlocks =
                      M.singleton
                        (lbId blkA)
                        SidecarEntry
                          { seSourceSha256 = lbContentHash blkA
                          , seEnglish = "From file-specific upload sidecar."
                          , seSpec = "True"
                          , seProofSummary = Nothing
                          , seGeneratedAt = "2026-12-15T12:00:00Z"
                          , seModel = "test-model"
                          }
                  }
          saveSidecar (sidecarPathFor homeDir "upload:2" False) rootSc
          saveSidecar (sidecarPathFor homeDir ("upload:2" </> "A.lean") False) fileSc

          docA1 <- buildLiterateDocFromFiles homeDir "upload:2" files (Just "A.lean") >>= mustRight
          blkA1 <- mustBlock "thm_a" docA1
          lbEnglish blkA1 `shouldBe` "From file-specific upload sidecar."
          lbProseSource blkA1 `shouldBe` ProseSidecarFresh

          docB1 <- buildLiterateDocFromFiles homeDir "upload:2" files (Just "B.lean") >>= mustRight
          ldAbstractSource docB1 `shouldBe` ProseFallback
          ldAbstract docB1 `shouldSatisfy` (not . T.isInfixOf "Root abstract for A.")

    describe "projectLiterateText" $ do
      it "projects abstract at (0,0), headline outline at (1,0), and full Lean at (2,2)" $ do
        withSystemTempDirectory "fisher-literate-proj-text" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Proj.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile
            leanPath
            ( T.unlines
                [ "/-!"
                , "Abstract overview of the proof."
                , "-/"
                , ""
                , "/-- @english: Main correctness guarantee. @spec: P -> Q -/"
                , "theorem main_thm : True := trivial"
                , ""
                , "private lemma detail_lem : True := trivial"
                ]
            )
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight

          let t00 = projectLiterateText 0 0 doc
          t00 `shouldSatisfy` T.isInfixOf "Abstract overview of the proof."
          t00 `shouldSatisfy` (not . T.isInfixOf "main_thm")
          t00 `shouldSatisfy` (not . T.isInfixOf "detail_lem")

          let t10 = projectLiterateText 1 0 doc
          t10 `shouldSatisfy` T.isInfixOf "Main correctness guarantee."
          t10 `shouldSatisfy` T.isInfixOf "main_thm"
          t10 `shouldSatisfy` (not . T.isInfixOf "detail_lem")

          let t22 = projectLiterateText 2 2 doc
          t22 `shouldSatisfy` T.isInfixOf "theorem main_thm : True := trivial"
          t22 `shouldSatisfy` T.isInfixOf "private lemma detail_lem : True := trivial"

    describe "scaffoldLiterateMacros" $ do
      it "refuses empty non-Lean dirs, scaffolds once with macro_rules, and refuses overwrite" $ do
        withSystemTempDirectory "fisher-literate-scaffold" $ \tmp -> do
          let emptyDir = tmp </> "empty"
              leanDir = tmp </> "lean-proj"
          createDirectoryIfMissing True emptyDir
          createDirectoryIfMissing True leanDir

          _ <- scaffoldLiterateMacros emptyDir >>= mustLeft
          _ <- scaffoldLiterateMacros (tmp </> "does-not-exist") >>= mustLeft

          TIO.writeFile (leanDir </> "Demo.lean") "theorem ok : True := trivial\n"
          created <- scaffoldLiterateMacros leanDir >>= mustRight
          doesFileExist created `shouldReturn` True
          src <- TIO.readFile created
          src `shouldSatisfy` T.isInfixOf "macro_rules"
          src `shouldSatisfy` T.isInfixOf "literate_spec"
          src `shouldSatisfy` T.isInfixOf "$[$_clauses:literateClause]*"

          _ <- scaffoldLiterateMacros leanDir >>= mustLeft

          literateAuthoringGuide `shouldSatisfy` T.isInfixOf "/read"

    describe "JSON snake_case contracts" $ do
      it "serializes and parses enum values and IR fields with snake_case keys" $ do
        decode (encode StatusParanoidClean) `shouldBe` Just StatusParanoidClean
        encode StatusParanoidClean `shouldBe` "\"paranoid_clean\""
        encode StatusAgentWorking `shouldBe` "\"agent_working\""
        encode TierParanoid `shouldBe` "\"paranoid\""
        encode ProseSidecarStale `shouldBe` "\"sidecar_stale\""
        encode RoleHeadline `shouldBe` "\"headline\""
        encode RoleDetail `shouldBe` "\"detail\""

        let sc =
              StagedChange
                { scChangeId = "chg-1"
                , scBlockId = "Demo.thm"
                , scTaskId = "T-1"
                , scRunId = Just "run-1"
                , scState = "ready"
                , scUnifiedDiff = "--- a\n+++ b"
                , scVerifiedTier = Just TierKernel
                , scVerifyPassed = Just True
                , scError = Nothing
                }
        mapM_
          (\k -> sc `shouldSatisfy` hasKey k)
          [ "change_id"
          , "block_id"
          , "task_id"
          , "run_id"
          , "state"
          , "unified_diff"
          , "verified_tier"
          , "verify_passed"
          , "error"
          ]

        withSystemTempDirectory "fisher-literate-json" $ \homeDir -> do
          doc <-
            buildLiterateDocFromFiles
              homeDir
              "upload:1/Json.lean"
              [("Json.lean", "theorem j_thm : True := trivial\n")]
              Nothing
              >>= mustRight
          mapM_
            (\k -> doc `shouldSatisfy` hasKey k)
            [ "root"
            , "active_file"
            , "project_files"
            , "title"
            , "abstract"
            , "abstract_source"
            , "blocks"
            , "file_flags"
            , "has_macro_support"
            , "verification_tier"
            , "checker_command"
            , "is_upload"
            ]
          blk <- mustBlock "j_thm" doc
          mapM_
            (\k -> blk `shouldSatisfy` hasKey k)
            [ "id"
            , "short_name"
            , "namespace"
            , "kind"
            , "file"
            , "start_line"
            , "end_line"
            , "role"
            , "content_hash"
            , "requirement_ids"
            , "english"
            , "spec"
            , "lean"
            , "proof_summary"
            , "prose_source"
            , "status"
            , "verification_tier"
            , "active_agent"
            , "staged_change"
            , "flags"
            , "trust_summary"
            ]

          let se =
                SidecarEntry
                  { seSourceSha256 = lbContentHash blk
                  , seEnglish = "Trivial theorem."
                  , seSpec = "True"
                  , seProofSummary = Just "By trivial."
                  , seGeneratedAt = "2026-12-15T12:00:00Z"
                  , seModel = "claude"
                  }
              sa =
                SidecarAbstract
                  { saFilesSha256 = docContentHash doc
                  , saText = "Abstract."
                  , saGeneratedAt = "2026-12-15T12:00:00Z"
                  , saModel = "claude"
                  }
              sf = SidecarFile 1 (Just sa) (M.singleton (lbId blk) se)
          decode (encode sf) `shouldBe` Just sf
          mapM_ (\k -> sf `shouldSatisfy` hasKey k) ["version", "doc_abstract", "blocks"]
          mapM_ (\k -> se `shouldSatisfy` hasKey k) ["source_sha256", "english", "spec", "proof_summary", "generated_at", "model"]
          mapM_ (\k -> sa `shouldSatisfy` hasKey k) ["files_sha256", "text", "generated_at", "model"]

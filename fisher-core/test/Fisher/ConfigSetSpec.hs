-- | @config set@ against the pinned upstream's @set_config_value@.
module Fisher.ConfigSetSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Scientific (fromFloatDigits)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Y
import Data.Bits ((.&.))
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, pathIsSymbolicLink)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.FilePath ((</>))
import Test.Hspec

import Fisher.Config.Set
import Fisher.Golden
import Fisher.TestUtil (withTmp)

spec :: Spec
spec = describe "config-set.json" $ do
  cases <- runIO (goldenCases "test/golden/a1/config-set.json")
  forM_ cases $ \c -> it (T.unpack (textField "name" c)) $ withTmp $ \tmp -> do
    let home = tmp </> "fisher-home"
    createDirectoryIfMissing True home
    forM_ (field "input" c :: Maybe Text) $ \t -> BS.writeFile (home </> "config.yaml") (TE.encodeUtf8 t)
    r <- setConfigValueAt home (textField "key" c) (textField "value" c)
    case (r, field "stdout" c :: Maybe Text) of
      (Right line, Just expected) -> T.replace (T.pack tmp) "<TMP>" (line <> "\n") `shouldBe` expected
      (Left _, Nothing) -> pure ()  -- upstream raised; Fisher refuses
      (got, want) -> expectationFailure ("got " <> show got <> ", upstream printed " <> show want)
    hasCfg <- doesFileExist (home </> "config.yaml")
    saved <- if hasCfg then Just <$> (Y.decodeFileThrow (home </> "config.yaml") :: IO Value) else pure Nothing
    saved `shouldBe` (field "saved" c :: Maybe Value)
    hasEnv <- doesFileExist (home </> ".env")
    env <- if hasEnv then Just <$> TIO.readFile (home </> ".env") else pure Nothing
    env `shouldBe` (field "env" c :: Maybe Text)
  describe "setConfigValueAt's write (Fisher: a temporary file renamed over it)" $ do
    it "keeps an existing file's mode" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
      createDirectoryIfMissing True home
      BS.writeFile cfg "model: a\n"
      setFileMode cfg 0o644
      _ <- setConfigValueAt home "fisher.context" "clm"
      ((.&. 0o777) . fileMode <$> getFileStatus cfg) `shouldReturn` 0o644
    it "gives a new file mode 0600" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
      createDirectoryIfMissing True home
      _ <- setConfigValueAt home "fisher.context" "clm"
      ((.&. 0o777) . fileMode <$> getFileStatus (home </> "config.yaml")) `shouldReturn` 0o600
    it "writes through a link to the file it names, and the link stays" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          real = tmp </> "dotfiles" </> "fisher.yaml"
          cfg = home </> "config.yaml"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True (tmp </> "dotfiles")
      BS.writeFile real "model: a\n"
      createFileLink real cfg
      _ <- setConfigValueAt home "fisher.context" "clm"
      pathIsSymbolicLink cfg `shouldReturn` True
      saved <- Y.decodeFileThrow real :: IO Value
      saved `shouldBe` Y.object ["model" Y..= ("a" :: Text), "fisher" Y..= Y.object ["context" Y..= ("clm" :: Text)]]
  describe "applyConfigPatchesAt" $ do
    it "atomically writes multiple nested paths into a new config.yaml with mode 0600" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
          patches =
            [ (["fisher", "tool_calling"], String "two_stage")
            , (["agent", "max_turns"], Number 120)
            , (["fisher", "drift", "gate", "tau"], Number (fromFloatDigits (0.5 :: Double)))
            ]
      r <- applyConfigPatchesAt home patches
      r `shouldBe` Right cfg
      ((.&. 0o777) . fileMode <$> getFileStatus cfg) `shouldReturn` 0o600
      saved <- Y.decodeFileThrow cfg :: IO Value
      saved `shouldBe` Y.object
        [ "fisher" Y..= Y.object
            [ "tool_calling" Y..= ("two_stage" :: Text)
            , "drift" Y..= Y.object
                [ "gate" Y..= Y.object
                    [ "tau" Y..= (0.5 :: Double) ]
                ]
            ]
        , "agent" Y..= Y.object
            [ "max_turns" Y..= (120 :: Int) ]
        ]
    it "updates an existing config.yaml preserving unrelated keys, key order, and file mode" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
      createDirectoryIfMissing True home
      BS.writeFile cfg "zeta: keep\nalpha: first\n"
      setFileMode cfg 0o644
      r <- applyConfigPatchesAt home
        [ (["fisher", "tool_calling"], String "two_stage")
        , (["agent", "max_turns"], Number 60)
        ]
      r `shouldBe` Right cfg
      ((.&. 0o777) . fileMode <$> getFileStatus cfg) `shouldReturn` 0o644
      raw <- TIO.readFile cfg
      let zetaIdx = fst (T.breakOn "zeta:" raw)
          alphaIdx = fst (T.breakOn "alpha:" raw)
      T.length zetaIdx `shouldSatisfy` (< T.length alphaIdx)
      saved <- Y.decodeFileThrow cfg :: IO Value
      saved `shouldBe` Y.object
        [ "zeta" Y..= ("keep" :: Text)
        , "alpha" Y..= ("first" :: Text)
        , "fisher" Y..= Y.object ["tool_calling" Y..= ("two_stage" :: Text)]
        , "agent" Y..= Y.object ["max_turns" Y..= (60 :: Int)]
        ]
    it "writes through a symlink to the target file and keeps the symlink" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          real = tmp </> "dotfiles" </> "fisher.yaml"
          cfg = home </> "config.yaml"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True (tmp </> "dotfiles")
      BS.writeFile real "model: a\n"
      createFileLink real cfg
      r <- applyConfigPatchesAt home [(["fisher", "tool_calling"], String "two_stage")]
      r `shouldBe` Right cfg
      pathIsSymbolicLink cfg `shouldReturn` True
      saved <- Y.decodeFileThrow real :: IO Value
      saved `shouldBe` Y.object
        [ "model" Y..= ("a" :: Text)
        , "fisher" Y..= Y.object ["tool_calling" Y..= ("two_stage" :: Text)]
        ]
    it "refuses empty paths, empty segments, dotted segments, and credential targets without touching config.yaml" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
          original = "model: untouched\n"
      createDirectoryIfMissing True home
      BS.writeFile cfg original
      let badPaths =
            [ []
            , [""]
            , ["fisher", ""]
            , ["fisher.context"]
            , ["OPENAI_API_KEY"]
            , ["my_api_key"]
            , ["auth_token"]
            , ["nested", "FAL_KEY"]
            , ["nested", "auth_token"]
            ]
      forM_ badPaths $ \bad -> do
        -- Mix a valid patch before the bad patch to verify upfront validation and zero partial writes
        r <- applyConfigPatchesAt home
          [ (["agent", "max_turns"], Number 42)
          , (bad, String "secret")
          ]
        r `shouldSatisfy` isLeft
        BS.readFile cfg `shouldReturn` original
        doesFileExist (home </> ".env") `shouldReturn` False
    it "refuses a non-mapping config.yaml and leaves it untouched" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
          original = "- one\n- two\n"
      createDirectoryIfMissing True home
      BS.writeFile cfg original
      r <- applyConfigPatchesAt home [(["agent", "max_turns"], Number 42)]
      r `shouldSatisfy` isLeft
      BS.readFile cfg `shouldReturn` original
    it "succeeds cleanly on an empty patch list without corrupting an existing config.yaml" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
          original = "# user comment\nmodel: untouched\n"
      createDirectoryIfMissing True home
      BS.writeFile cfg original
      r <- applyConfigPatchesAt home []
      r `shouldBe` Right cfg
      BS.readFile cfg `shouldReturn` original
    it "succeeds cleanly on an empty patch list without creating a missing config.yaml" $ withTmp $ \tmp -> do
      let home = tmp </> "fisher-home"
          cfg = home </> "config.yaml"
      r <- applyConfigPatchesAt home []
      r `shouldBe` Right cfg
      doesFileExist cfg `shouldReturn` False
    it "returns Left cleanly on a file-blocked home path or directory-blocked config.yaml without throwing IOException" $ withTmp $ \tmp -> do
      let blockedHome = tmp </> "regular-file-home"
      BS.writeFile blockedHome "not a directory\n"
      r1 <- applyConfigPatchesAt blockedHome [(["agent", "max_turns"], Number 42)]
      case r1 of
        Left err -> err `shouldSatisfy` T.isPrefixOf "Failed to update "
        Right p -> expectationFailure ("expected Left on file-blocked home, got Right: " <> show p)
      let dirHome = tmp </> "dir-blocked-home"
          blockedCfg = dirHome </> "config.yaml"
      createDirectoryIfMissing True blockedCfg
      r2 <- applyConfigPatchesAt dirHome [(["agent", "max_turns"], Number 42)]
      case r2 of
        Left err -> err `shouldSatisfy` T.isPrefixOf "Failed to update "
        Right p -> expectationFailure ("expected Left on directory-blocked config.yaml, got Right: " <> show p)

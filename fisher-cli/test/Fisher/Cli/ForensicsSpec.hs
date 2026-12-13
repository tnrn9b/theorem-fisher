module Fisher.Cli.ForensicsSpec (spec) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Forensics

sampleLean :: T.Text
sampleLean =
  T.unlines
    [ "namespace Mini"
    , "def realPred : Prop := True"
    , "def aliasPred : Prop := realPred"
    , "theorem claim : aliasPred := by"
    , "  sorry"
    , "end Mini"
    ]

spec :: Spec
spec = describe "Fisher.Cli.Forensics" $ do
  it "renders text summary, target trust cone, shortest path, DOT, and Mermaid" $ do
    withSystemTempDirectory "fisher-cli-forensics" $ \dir -> do
      let f = dir </> "Mini.lean"
      TIO.writeFile f sampleLean

      Right txt <- runForensicsCli (defaultForensicsCliOpts f)
      txt `shouldSatisfy` T.isInfixOf "Fisher Proof Forensics"
      txt `shouldSatisfy` T.isInfixOf "Mini.aliasPred"

      Right trust <- runForensicsCli (defaultForensicsCliOpts f) {foTarget = Just "claim"}
      trust `shouldSatisfy` T.isInfixOf "Trust Cone"
      trust `shouldSatisfy` T.isInfixOf "Mini.claim"
      trust `shouldSatisfy` T.isInfixOf "Mini.aliasPred := Mini.realPred"

      Right pathTxt <- runForensicsCli (defaultForensicsCliOpts f) {foFrom = Just "claim", foTo = Just "realPred"}
      pathTxt `shouldSatisfy` T.isInfixOf "-[statement]->"
      pathTxt `shouldSatisfy` T.isInfixOf "-[body]->"

      Right dot <- runForensicsCli (defaultForensicsCliOpts f) {foTarget = Just "claim", foFormat = FmtDot}
      dot `shouldSatisfy` T.isInfixOf "digraph Forensics"

      Right merm <- runForensicsCli (defaultForensicsCliOpts f) {foTarget = Just "claim", foFormat = FmtMermaid}
      merm `shouldSatisfy` T.isInfixOf "flowchart TD"

  it "returns a clean error when --from is passed without --to or path is missing" $ do
    Left e1 <- runForensicsCli (defaultForensicsCliOpts "/nonexistent/nope.lean")
    e1 `shouldSatisfy` T.isInfixOf "does not exist"

    withSystemTempDirectory "fisher-cli-forensics-err" $ \dir -> do
      let f = dir </> "Mini.lean"
      TIO.writeFile f sampleLean
      Left e2 <- runForensicsCli (defaultForensicsCliOpts f) {foFrom = Just "claim"}
      e2 `shouldSatisfy` T.isInfixOf "--from requires --to"

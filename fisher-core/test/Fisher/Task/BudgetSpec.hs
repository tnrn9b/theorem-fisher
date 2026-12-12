module Fisher.Task.BudgetSpec (spec) where

import qualified Data.Text as T
import Test.Hspec
import Test.QuickCheck (property)

import Fisher.Task.Budget

spec :: Spec
spec = describe "Fisher.Task.Budget" $ do
  it "compactTitle (<=24), compactShortDesc (<=56), compactToolStatus (<10 words), and validateTaskMetadata enforce all compact UI budgets" $ do
    maxTitleChars `shouldBe` 24
    maxShortDescChars `shouldBe` 56
    maxStatusWords `shouldBe` 9

    -- Whitespace normalization and short pass-through
    compactTitle "  prove   nat add  " `shouldBe` "prove nat add"
    compactShortDesc "  verify   lemma   without   sorry  " `shouldBe` "verify lemma without sorry"
    compactToolStatus "  running   lean   check  " `shouldBe` "running lean check"

    -- Over-budget title & short description get deterministic "..." compaction within budget
    let longTitle = "prove_associativity_and_commutativity_of_kernel_add"
        cTitle = compactTitle longTitle
    T.length cTitle `shouldSatisfy` (<= 24)
    T.isSuffixOf "..." cTitle `shouldBe` True

    let longDesc = "This is a very long task description explaining multiple proof steps across several modules in detail"
        cDesc = compactShortDesc longDesc
    T.length cDesc `shouldSatisfy` (<= 56)
    T.isSuffixOf "..." cDesc `shouldBe` True

    -- Over-budget tool status (> 9 words) is capped strictly under 10 words
    let longStatus = "one two three four five six seven eight nine ten eleven twelve"
        cStatus = compactToolStatus longStatus
    length (T.words cStatus) `shouldSatisfy` (< 10)
    length (T.words cStatus) `shouldSatisfy` (<= 9)

    -- validateTaskMetadata passes for within-budget / compacted inputs
    validateTaskMetadata "short title" (Just "short desc") (Just "checking lean file") `shouldBe` []
    validateTaskMetadata cTitle (Just cDesc) (Just cStatus) `shouldBe` []
    validateTaskMetadata "ok" Nothing Nothing `shouldBe` []

    -- validateTaskMetadata reports exact violations
    let overTitle = T.replicate 25 "a"
        overDesc = T.replicate 57 "b"
        overStatus = T.unwords (replicate 10 "word")
    validateTaskMetadata overTitle (Just overDesc) (Just overStatus)
      `shouldBe` [TitleTooLong 25, ShortDescTooLong 57, StatusTooManyWords 10]

  it "always satisfies budget invariants for arbitrary inputs" $
    property $ \rawT rawD rawS ->
      let ct = compactTitle (T.pack rawT)
          cd = compactShortDesc (T.pack rawD)
          cs = compactToolStatus (T.pack rawS)
       in T.length ct <= maxTitleChars
            && T.length cd <= maxShortDescChars
            && length (T.words cs) < 10
            && null (validateTaskMetadata ct (Just cd) (Just cs))

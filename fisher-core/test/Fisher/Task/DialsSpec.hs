module Fisher.Task.DialsSpec (spec) where

import Data.Aeson (Result (..), eitherDecode, encode, fromJSON, toJSON)
import Data.Either (isLeft)
import Test.Hspec

import Fisher.Task.Dials

spec :: Spec
spec = do
  describe "Fisher.Task.Dials" $ do
    it "renderDial/parseDial round-trip low, medium, high and reject invalid text" $ do
      renderDial DialLow `shouldBe` "low"
      renderDial DialMedium `shouldBe` "medium"
      renderDial DialHigh `shouldBe` "high"

      parseDial "low" `shouldBe` Right DialLow
      parseDial "medium" `shouldBe` Right DialMedium
      parseDial "high" `shouldBe` Right DialHigh

      mapM_ (\lvl -> parseDial (renderDial lvl) `shouldBe` Right lvl) [DialLow, DialMedium, DialHigh]

      parseDial "" `shouldSatisfy` isLeft
      parseDial "med" `shouldSatisfy` isLeft
      parseDial "extreme" `shouldSatisfy` isLeft
      parseDial "1" `shouldSatisfy` isLeft

    it "defaultDials resolves to depth=3, splits=2, slots=4, parallelPerGoal=True, strict=True, tau=Just 0.35, escalateAfter=2" $ do
      defaultDials `shouldBe` BehaviorDials DialMedium DialMedium DialMedium
      resolveDials defaultDials
        `shouldBe` DialEffects
          { deMaxDepth = 3
          , deMaxSplits = 2
          , deSlots = 4
          , deParallelPerGoal = True
          , deGuardrailStrict = True
          , deAtcGateTau = Just 0.35
          , deEscalateAfterFailures = 2
          }

    it "resolveDials maps all Low/Medium/High combinations independently" $ do
      let expectedCuriosity = \case
            DialLow -> (1, 1)
            DialMedium -> (3, 2)
            DialHigh -> (5, 4)
          expectedParallelism = \case
            DialLow -> (1, False)
            DialMedium -> (4, True)
            DialHigh -> (8, True)
          expectedIndependence = \case
            DialLow -> (True, Just 0.20, 1)
            DialMedium -> (True, Just 0.35, 2)
            DialHigh -> (False, Just 0.50, 3)
          levels = [DialLow, DialMedium, DialHigh]
      sequence_
        [ do
            let eff = resolveDials (BehaviorDials c p i)
                (expDepth, expSplits) = expectedCuriosity c
                (expSlots, expPPG) = expectedParallelism p
                (expStrict, expTau, expEsc) = expectedIndependence i
            deMaxDepth eff `shouldBe` expDepth
            deMaxSplits eff `shouldBe` expSplits
            deSlots eff `shouldBe` expSlots
            deParallelPerGoal eff `shouldBe` expPPG
            deGuardrailStrict eff `shouldBe` expStrict
            deAtcGateTau eff `shouldBe` expTau
            deEscalateAfterFailures eff `shouldBe` expEsc
        | c <- levels
        , p <- levels
        , i <- levels
        ]

    it "BehaviorDials JSON round-trip" $ do
      let levels = [DialLow, DialMedium, DialHigh]
      sequence_
        [ do
            let d = BehaviorDials c p i
            eitherDecode (encode d) `shouldBe` Right d
            fromJSON (toJSON d) `shouldBe` Success d
        | c <- levels
        , p <- levels
        , i <- levels
        ]
      mapM_ (\lvl -> eitherDecode (encode lvl) `shouldBe` Right lvl) levels

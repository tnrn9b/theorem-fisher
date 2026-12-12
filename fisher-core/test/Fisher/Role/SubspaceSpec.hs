module Fisher.Role.SubspaceSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecode, encode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as U
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

import Fisher.Role (Role (..))
import Fisher.Role.Subspace

vecDot :: Vec -> Vec -> Double
vecDot a b = U.sum (U.zipWith (*) a b)

vecDist2 :: Vec -> Vec -> Double
vecDist2 a b = vecNorm2 (U.zipWith (-) a b)

vecDistSq :: Vec -> Vec -> Double
vecDistSq a b =
  let d = U.zipWith (-) a b
   in U.sum (U.zipWith (*) d d)

isFiniteDouble :: Double -> Bool
isFiniteDouble x = not (isNaN x || isInfinite x)

isFiniteVec :: Vec -> Bool
isFiniteVec = U.all isFiniteDouble

mustRight :: Show e => Either e a -> a
mustRight = either (error . ("unexpected Left: " <>) . show) id

genRawVec :: Int -> Gen Vec
genRawVec d = U.fromList <$> vectorOf d (choose (-2.0, 2.0))

genNonZeroVec :: Int -> Gen Vec
genNonZeroVec d = do
  v <- genRawVec d
  if vecNorm2 v >= 0.25
    then pure v
    else do
      idx <- choose (0, d - 1)
      let x = v U.! idx
          bumped = if x >= 0 then x + 1.0 else x - 1.0
      pure (v U.// [(idx, bumped)])

-- | Generate a list of k columns in R^d, guaranteed to have at least one
-- non-zero column and frequently including duplicated or linearly dependent
-- columns.
genDepCols :: Int -> Int -> Gen [Vec]
genDepCols d k = do
  c0 <- genNonZeroVec d
  rest <- go [c0] (k - 1)
  pure (reverse rest)
  where
    go acc 0 = pure acc
    go acc n = do
      col <-
        frequency
          [ (2, genNonZeroVec d)
          , (1, elements acc)
          , ( 1
            , do
                a <- elements acc
                b <- elements acc
                ca <- choose (-1.5, 1.5)
                cb <- choose (-1.5, 1.5)
                pure (U.zipWith (\x y -> ca * x + cb * y) a b)
            )
          ]
      go (col : acc) (n - 1)

genDepMat :: Int -> Int -> Gen Mat
genDepMat d k = do
  cols <- genDepCols d k
  case matFromCols cols of
    Left err -> error ("genDepMat failed: " <> show err)
    Right m -> pure m

-- | Generate overlapping bases for 2 to 4 roles of uniform dimension d.
genOverlappingBases :: Int -> Gen (Map.Map Role Mat)
genOverlappingBases d = do
  let rolesPool = [Worker, Planner, Verifier, Coordinator]
  numRoles <- choose (2, 4)
  let (r0, restRoles) = case take numRoles rolesPool of
        (x : xs) -> (x, xs)
        [] -> error "unreachable empty rolesPool"
  k0 <- choose (1, 4)
  cols0 <- genDepCols d k0
  let m0 = mustRight (matFromCols cols0)
  otherPairs <- mapM (\r -> (r,) <$> genRoleMat cols0) restRoles
  pure (Map.fromList ((r0, m0) : otherPairs))
  where
    genRoleMat sharedCols = do
      k <- choose (1, 4)
      fresh <- genDepCols d k
      let f0 = case fresh of
            (x : _) -> x
            [] -> U.replicate d 1.0
      -- Mix in at least one shared/dependent column from role 0 so bases overlap
      shared <- elements sharedCols
      comboCoeff <- choose (-1.0, 1.0)
      let overlapCol = U.zipWith (\s f -> s + comboCoeff * f) shared f0
          cols = take k (overlapCol : fresh)
      pure (mustRight (matFromCols cols))

spec :: Spec
spec = do
  describe "ATC Subspace Properties (QuickCheck 500 cases)" $
    modifyMaxSuccess (const 500) $ do
      it "Proposition 1: P_i is symmetric and idempotent (including linearly dependent columns)" $
        property $
          forAll (choose (4, 16)) $ \d ->
            forAll (choose (1, 6)) $ \k ->
              forAll (genDepMat d k) $ \uMat ->
                forAll (genNonZeroVec d) $ \x ->
                  forAll (genNonZeroVec d) $ \y ->
                    case precomputeAll 0.5 (Map.singleton Worker uMat) of
                      Left err -> counterexample ("precomputeAll failed: " <> show err) False
                      Right opsMap ->
                        let ops = opsMap Map.! Worker
                            p = roSelf ops
                            px = applyProjector p x
                            py = applyProjector p y
                            ppx = applyProjector p px
                            symErr = abs (vecDot x py - vecDot px y)
                            idemErr = vecDist2 ppx px
                         in counterexample
                              ("symErr=" <> show symErr <> " idemErr=" <> show idemErr)
                              ( isFiniteVec px
                                  && isFiniteVec ppx
                                  && symErr < 1e-7
                                  && idemErr < 1e-7
                              )

      it "Proposition 1: Q_i is symmetric and idempotent across overlapping role bases" $
        property $
          forAll (choose (4, 16)) $ \d ->
            forAll (genOverlappingBases d) $ \bases ->
              forAll (genNonZeroVec d) $ \x ->
                forAll (genNonZeroVec d) $ \y ->
                  case precomputeAll 0.5 bases of
                    Left err -> counterexample ("precomputeAll failed: " <> show err) False
                    Right opsMap ->
                      let ops = opsMap Map.! Worker
                       in case roForbid ops of
                            Nothing -> counterexample "expected Just Q_i for >=2 roles" False
                            Just q ->
                              let qx = applyProjector q x
                                  qy = applyProjector q y
                                  qqx = applyProjector q qx
                                  symErr = abs (vecDot x qy - vecDot qx y)
                                  idemErr = vecDist2 qqx qx
                               in counterexample
                                    ("symErr=" <> show symErr <> " idemErr=" <> show idemErr)
                                    ( isFiniteVec qx
                                        && isFiniteVec qqx
                                        && symErr < 1e-7
                                        && idemErr < 1e-7
                                    )

      it "D^out is 0 for any vector in col(U_i) and non-negative for all vectors" $
        property $
          forAll (choose (4, 16)) $ \d ->
            forAll (choose (1, 6)) $ \k ->
              forAll (genDepMat d k) $ \uMat ->
                forAll (genRawVec k) $ \coeffs ->
                  forAll (genNonZeroVec d) $ \z ->
                    case precomputeAll 0.5 (Map.singleton Worker uMat) of
                      Left err -> counterexample ("precomputeAll failed: " <> show err) False
                      Right opsMap ->
                        let rawInSpan = matVec uMat coeffs
                            inSpan =
                              if vecNorm2 rawInSpan > 1e-4
                                then rawInSpan
                                else case matCols uMat of
                                  (c0 : _) -> c0
                                  [] -> U.replicate d 1.0
                         in case (scoreVector opsMap Worker inSpan, scoreVector opsMap Worker z) of
                              (Right (dOutIn, dLeakIn, _), Right (dOutZ, dLeakZ, _)) ->
                                counterexample
                                  ("dOutIn=" <> show dOutIn <> " dOutZ=" <> show dOutZ)
                                  ( isFiniteDouble dOutIn
                                      && isFiniteDouble dLeakIn
                                      && isFiniteDouble dOutZ
                                      && isFiniteDouble dLeakZ
                                      && dOutIn >= 0
                                      && dOutIn < 1e-8
                                      && dLeakIn >= 0
                                      && dOutZ >= 0
                                      && dLeakZ >= 0
                                  )
                              (l, r) ->
                                counterexample ("scoreVector error: " <> show (l, r)) False

      it "Proposition 2 & 3: correctVector minimizes leakage-regularized objective and satisfies local monotonicity" $
        property $
          forAll (choose (4, 16)) $ \d ->
            forAll (genOverlappingBases d) $ \bases ->
              forAll (choose (0.0, 2.0)) $ \lambda ->
                forAll (genNonZeroVec d) $ \z ->
                  case precomputeAll lambda bases of
                    Left err -> counterexample ("precomputeAll failed: " <> show err) False
                    Right opsMap ->
                      let ops = opsMap Map.! Worker
                          p = roSelf ops
                          k = mCols (roBasis ops)
                       in forAll (genRawVec k) $ \randCoeffs ->
                            let zHat = correctVector ops z
                                pz = applyProjector p z
                                uRand = matVec (roBasis ops) randCoeffs
                                pzHat = applyProjector p zHat
                                obj v = case roForbid ops of
                                  Nothing -> vecDistSq v z
                                  Just q -> vecDistSq v z + lambda * vecDistSq (applyProjector q v) (U.replicate d 0)
                                objHat = obj zHat
                                objPz = obj pz
                                objRand = obj uRand
                                spanErr = vecDist2 pzHat zHat
                             in counterexample
                                  ( "objHat=" <> show objHat
                                      <> " objPz=" <> show objPz
                                      <> " objRand=" <> show objRand
                                      <> " spanErr=" <> show spanErr
                                  )
                                  ( isFiniteVec zHat
                                      && isFiniteDouble objHat
                                      && objHat <= objPz + 1e-8
                                      && objHat <= objRand + 1e-8
                                      && spanErr < 1e-7
                                  )

  describe "Edge cases and basis construction" $ do
    it "handles linearly dependent columns without NaN" $ do
      let c1 = U.fromList [1.0, 0.0, 0.0, 0.0]
          c2 = U.fromList [0.0, 1.0, 0.0, 0.0]
          c3 = U.fromList [1.0, 1.0, 0.0, 0.0]
          uWorker = mustRight (matFromCols [c1, c1, c2, c3, U.replicate 4 0.0])
          uPlanner = mustRight (matFromCols [c1, c1, U.fromList [0.0, 0.0, 1.0, 0.0]])
          opsMap = mustRight (precomputeAll 0.5 (Map.fromList [(Worker, uWorker), (Planner, uPlanner)]))
          z = U.fromList [0.3, 0.4, 0.5, 0.6]
      case scoreVector opsMap Worker z of
        Left err -> expectationFailure ("unexpected Left: " <> show err)
        Right (dOut, dLeak, mTop) -> do
          dOut `shouldSatisfy` (\x -> isFiniteDouble x && x >= 0)
          dLeak `shouldSatisfy` (\x -> isFiniteDouble x && x >= 0)
          case mTop of
            Nothing -> pure ()
            Just (r, e) -> do
              r `shouldBe` Planner
              e `shouldSatisfy` (\x -> isFiniteDouble x && x > 1e-6)
      let zHat = correctVector (opsMap Map.! Worker) z
      zHat `shouldSatisfy` isFiniteVec
      let zeroPinv = pinvSym 1e-9 (Mat 3 3 (U.replicate 9 0.0))
      mData zeroPinv `shouldSatisfy` isFiniteVec

    it "rejects zero vector and dimension mismatch" $ do
      let uWorker = mustRight (matFromCols [U.fromList [1, 0, 0, 0], U.fromList [0, 1, 0, 0]])
          uPlanner = mustRight (matFromCols [U.fromList [0, 0, 1, 0]])
          opsMap = mustRight (precomputeAll 0.5 (Map.fromList [(Worker, uWorker), (Planner, uPlanner)]))
      scoreVector opsMap Worker (U.replicate 4 0.0) `shouldSatisfy` isLeft
      scoreVector opsMap Worker (U.fromList [1.0, 0.0, 0.0]) `shouldSatisfy` isLeft
      scoreVector opsMap Worker (U.fromList [1.0, 0.0, 0.0, 0.0, 0.0]) `shouldSatisfy` isLeft
      scoreVector opsMap Verifier (U.fromList [1.0, 0.0, 0.0, 0.0]) `shouldSatisfy` isLeft
      normalizeVec (U.replicate 4 0.0) `shouldBe` Nothing
      normalizeVec U.empty `shouldBe` Nothing
      buildRoleBasis 4 [] `shouldSatisfy` isLeft
      buildRoleBasis 4 [U.replicate 4 0.0, U.replicate 4 0.0] `shouldSatisfy` isLeft
      buildRoleBasis 4 [U.fromList [1, 0], U.fromList [1, 0, 0]] `shouldSatisfy` isLeft
      precomputeAll 0.5 (Map.fromList [(Worker, uWorker), (Planner, mustRight (matFromCols [U.fromList [1, 0]]))])
        `shouldSatisfy` isLeft
      precomputeAll (-0.1) (Map.singleton Worker uWorker) `shouldSatisfy` isLeft
      precomputeAll 0.5 Map.empty `shouldSatisfy` isLeft

    it "scores orthogonal leakage and identifies topLeaked role above 1e-6" $ do
      let uWorker = mustRight (matFromCols [U.fromList [1, 0, 0, 0]])
          uPlanner = mustRight (matFromCols [U.fromList [0, 1, 0, 0]])
          uVerifier = mustRight (matFromCols [U.fromList [0, 0, 1, 0]])
          opsMap =
            mustRight
              ( precomputeAll
                  0.5
                  (Map.fromList [(Worker, uWorker), (Planner, uPlanner), (Verifier, uVerifier)])
              )
      case scoreVector opsMap Worker (U.fromList [0.0, 0.0, 0.0, 5.0]) of
        Left err -> expectationFailure (show err)
        Right (dOut, dLeak, mTop) -> do
          abs (dOut - 1.0) `shouldSatisfy` (< 1e-10)
          dLeak `shouldSatisfy` (< 1e-10)
          mTop `shouldBe` Nothing
      case scoreVector opsMap Worker (U.fromList [0.0, 3.0, 4.0, 0.0]) of
        Left err -> expectationFailure (show err)
        Right (dOut, dLeak, mTop) -> do
          abs (dOut - 1.0) `shouldSatisfy` (< 1e-10)
          abs (dLeak - 1.0) `shouldSatisfy` (< 1e-10)
          case mTop of
            Just (r, e) -> do
              r `shouldBe` Verifier
              abs (e - 0.64) `shouldSatisfy` (< 1e-10)
            Nothing -> expectationFailure "expected Just (Verifier, 0.64)"

    it "buildRoleBasis extracts orthonormal columns spanning input vectors" $ do
      let v1 = U.fromList [2.0, 0.0, 0.0, 0.0, 0.0, 0.0]
          v2 = U.fromList [0.0, 3.0, 4.0, 0.0, 0.0, 0.0]
          v3 = U.fromList [4.0, 3.0, 4.0, 0.0, 0.0, 0.0] -- in span(v1, v2)
          v4 = U.fromList [0.0, 0.0, 0.0, 0.0, 0.0, 0.0] -- zero vector dropped
          v5 = U.fromList [-2.0, 6.0, 8.0, 0.0, 0.0, 0.0] -- in span(v1, v2)
      case buildRoleBasis 16 [v1, v2, v3, v4, v5] of
        Left err -> expectationFailure ("buildRoleBasis failed: " <> show err)
        Right basis -> do
          mRows basis `shouldBe` 6
          mCols basis `shouldBe` 2
          case matCols basis of
            [c0, c1] -> do
              abs (vecNorm2 c0 - 1.0) `shouldSatisfy` (< 1e-10)
              abs (vecNorm2 c1 - 1.0) `shouldSatisfy` (< 1e-10)
              abs (vecDot c0 c1) `shouldSatisfy` (< 1e-10)
            other -> expectationFailure ("expected 2 cols, got " <> show (length other))
          let opsMap = mustRight (precomputeAll 0.5 (Map.singleton Worker basis))
              proj = roSelf (opsMap Map.! Worker)
          forM_ [v1, v2, v3, v5] $ \v ->
            vecDist2 (applyProjector proj v) v `shouldSatisfy` (< 1e-9)
          -- Rank truncation when kMax < numerical rank
          case buildRoleBasis 1 [v1, v2] of
            Left err -> expectationFailure ("buildRoleBasis kMax=1 failed: " <> show err)
            Right basis1 -> mCols basis1 `shouldBe` 1

      -- maxPrincipalCos checks
      let bA = mustRight (matFromCols [U.fromList [1, 0, 0], U.fromList [0, 1, 0]])
          bB = mustRight (matFromCols [U.fromList [0, 0, 1]])
          bC = mustRight (matFromCols [U.fromList [cos (pi / 6), 0, sin (pi / 6)]])
      maxPrincipalCos bA bA `shouldSatisfy` (\x -> abs (x - 1.0) < 1e-10)
      maxPrincipalCos bA bB `shouldSatisfy` (< 1e-10)
      maxPrincipalCos bA bC `shouldSatisfy` (\x -> abs (x - cos (pi / 6)) < 1e-10)

    it "handles 8 roles at d=384, rank=16 cleanly and quickly" $ do
      let d = 384
          k = 16
          allRoles = [minBound .. maxBound :: Role]
          mkOrthBasis idx =
            mustRight . buildRoleBasis k $
              [ U.generate d (\j -> if j == (idx * k + m) `mod` d then 1.0 else 0.0)
              | m <- [0 .. k - 1]
              ]
          bases = Map.fromList [(r, mkOrthBasis i) | (i, r) <- zip [0 ..] allRoles]
          opsMap = mustRight (precomputeAll 0.5 bases)
          probe = U.generate d (\j -> if j == 0 then 1.0 else if j == k then 0.5 else 0.0)
      case scoreVector opsMap Worker probe of
        Left err -> expectationFailure (show err)
        Right (dOut, dLeak, mTop) -> do
          abs (dOut - 0.2) `shouldSatisfy` (< 1e-9)
          abs (dLeak - 0.2) `shouldSatisfy` (< 1e-9)
          case mTop of
            Just (r, e) -> do
              r `shouldBe` Planner
              abs (e - 0.2) `shouldSatisfy` (< 1e-9)
            Nothing -> expectationFailure "expected Just (Planner, 0.2)"
      -- Also exercise dense non-orthogonal 112x112 Jacobi eigendecomposition
      let mkDenseBasis idx =
            mustRight . buildRoleBasis k $
              [ U.generate d (\j -> sin (fromIntegral (idx * 97 + m * 31 + j * 13)))
              | m <- [0 .. k - 1]
              ]
          denseBases = Map.fromList [(r, mkDenseBasis i) | (i, r) <- zip [0 ..] allRoles]
          denseOps = mustRight (precomputeAll 0.5 denseBases)
          denseProbe = U.generate d (\j -> cos (fromIntegral j * 0.7))
      case scoreVector denseOps Worker denseProbe of
        Left err -> expectationFailure (show err)
        Right (dOut, dLeak, _) -> do
          dOut `shouldSatisfy` (\x -> isFiniteDouble x && x >= 0.0 && x <= 1.0 + 1e-9)
          dLeak `shouldSatisfy` (\x -> isFiniteDouble x && x >= 0.0 && x <= 1.0 + 1e-9)

  describe "RoleBases JSON persistence" $ do
    it "RoleBases JSON writeRoleBases/readRoleBases round-trip" $ do
      let uWorker = mustRight (matFromCols [U.fromList [1, 0, 0, 0], U.fromList [0, 1, 0, 0]])
          uPlanner = mustRight (matFromCols [U.fromList [0, 0, 1, 0]])
          uCoordinator = mustRight (matFromCols [U.fromList [0, 0, 0, 1]])
          rb =
            RoleBases
              { rbVersion = 1
              , rbModel = "BAAI/bge-small-en-v1.5"
              , rbDim = 4
              , rbRank = 2
              , rbSeedSha256 = "deadbeefcafebabe"
              , rbBuiltAt = 1733961600.25
              , rbDemoCounts = Map.fromList [(Worker, 18), (Planner, 16), (Coordinator, 17)]
              , rbBases = Map.fromList [(Worker, uWorker), (Planner, uPlanner), (Coordinator, uCoordinator)]
              }
      eitherDecode (encode rb) `shouldBe` Right rb
      case toJSON rb of
        Object obj -> do
          KM.lookup "version" obj `shouldBe` Just (toJSON (1 :: Int))
          KM.lookup "model" obj `shouldBe` Just (String "BAAI/bge-small-en-v1.5")
          KM.lookup "dim" obj `shouldBe` Just (toJSON (4 :: Int))
          KM.lookup "rank" obj `shouldBe` Just (toJSON (2 :: Int))
          KM.lookup "seed_sha256" obj `shouldBe` Just (String "deadbeefcafebabe")
          KM.lookup "built_at" obj `shouldBe` Just (toJSON (1733961600.25 :: Double))
          case KM.lookup "bases" obj of
            Just (Object basesObj) ->
              KM.lookup "worker" basesObj
                `shouldBe` Just (toJSON ([[1.0, 0.0, 0.0, 0.0], [0.0, 1.0, 0.0, 0.0]] :: [[Double]]))
            other -> expectationFailure ("expected bases Object, got: " <> show other)
        other -> expectationFailure ("expected Object, got: " <> show other)

      withSystemTempDirectory "fisher-subspace-test" $ \dir -> do
        let target = dir </> "nested" </> "bge-small.json"
        writeRoleBases target rb
        res <- readRoleBases target
        res `shouldBe` Right rb
        missing <- readRoleBases (dir </> "does-not-exist.json")
        missing `shouldSatisfy` isLeft

-- | Pure-Haskell factored subspace projection math and Jacobi SVD for
-- ATC role-drift scoring and leakage-regularized correction.
module Fisher.Role.Subspace
  ( -- * Vectors and dense row-major matrices
    Vec
  , Mat (..)
  , matFromCols
  , matCols
  , matVec
  , matTVec
  , matMul
  , matTranspose
  , vecNorm2
  , normalizeVec
    -- * Symmetric eigendecomposition and pseudoinverse
  , jacobiEigen
  , pinvSym
    -- * Factored ATC projectors and role operators
  , Projector (..)
  , applyProjector
  , RoleOps (..)
  , buildRoleBasis
  , precomputeAll
  , scoreVector
  , correctVector
  , maxPrincipalCos
    -- * Role-basis persistence
  , RoleBases (..)
  , readRoleBases
  , writeRoleBases
  ) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (forM, when)
import Control.Monad.ST (ST, runST)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.List (foldl', sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

import Fisher.Atomic (atomicWriteWith)
import Fisher.Role (Role, parseRoleName, roleName)

-- | Dense unboxed vector of double-precision floats.
type Vec = U.Vector Double

-- | Dense row-major matrix with @mRows * mCols@ elements.
data Mat = Mat
  { mRows :: !Int
  , mCols :: !Int
  , mData :: !(U.Vector Double)
  }
  deriving (Eq, Show)

defaultPinvTol :: Double
defaultPinvTol = 1.0e-9

defaultJacobiTol :: Double
defaultJacobiTol = 1.0e-12

defaultJacobiSweeps :: Int
defaultJacobiSweeps = 100

loop :: Int -> Int -> (Int -> ST s ()) -> ST s ()
loop start end action = go start
  where
    go !i
      | i >= end = pure ()
      | otherwise = action i >> go (i + 1)

vecNormSq :: Vec -> Double
vecNormSq v = U.sum (U.zipWith (*) v v)

-- | Euclidean L2 norm using max-abs scaling to avoid overflow and underflow.
vecNorm2 :: Vec -> Double
vecNorm2 v
  | U.null v = 0.0
  | U.any isNaN v = 0.0 / 0.0
  | U.any isInfinite v = 1.0 / 0.0
  | otherwise =
      let m = U.maximum (U.map abs v)
       in if m == 0.0
            then 0.0
            else m * sqrt (U.sum (U.map (\x -> let y = x / m in y * y) v))

-- | L2-normalize a vector, returning 'Nothing' on empty, zero, or non-finite input.
normalizeVec :: Vec -> Maybe Vec
normalizeVec v
  | U.null v = Nothing
  | otherwise =
      let n = vecNorm2 v
       in if n <= 0.0 || isNaN n || isInfinite n
            then Nothing
            else Just (U.map (/ n) v)

-- | Construct a row-major matrix from a non-empty list of uniform-length columns.
matFromCols :: [Vec] -> Either Text Mat
matFromCols [] = Left "matFromCols: empty column list"
matFromCols cols@(c0 : rest)
  | d <= 0 = Left "matFromCols: columns must have positive dimension"
  | any (\c -> U.length c /= d) rest = Left "matFromCols: column dimension mismatch"
  | otherwise =
      let k = length cols
          colArr = V.fromList cols
          dat = U.generate (d * k) $ \idx ->
            let (r, c) = idx `quotRem` k
             in (colArr V.! c) U.! r
       in Right (Mat d k dat)
  where
    d = U.length c0

-- | Extract the columns of a matrix.
matCols :: Mat -> [Vec]
matCols (Mat r c dat)
  | c <= 0 = []
  | otherwise = [matCol (Mat r c dat) j | j <- [0 .. c - 1]]

matCol :: Mat -> Int -> Vec
matCol (Mat r c dat) j = U.generate r (\i -> dat U.! (i * c + j))

-- | Matrix transpose.
matTranspose :: Mat -> Mat
matTranspose (Mat r c dat) =
  Mat c r $ U.generate (r * c) $ \idx ->
    let (j, i) = idx `quotRem` r
     in dat U.! (i * c + j)

-- | Matrix-vector product @A * v@.
matVec :: Mat -> Vec -> Vec
matVec (Mat r c dat) v
  | U.length v /= c =
      error ("matVec: dimension mismatch, matrix has " <> show c <> " cols, vector has " <> show (U.length v))
  | otherwise =
      U.generate r $ \i ->
        let off = i * c
         in U.sum (U.zipWith (*) (U.slice off c dat) v)

-- | Transposed matrix-vector product @A^T * v@ via a single row-major pass.
matTVec :: Mat -> Vec -> Vec
matTVec (Mat r c dat) v
  | U.length v /= r =
      error ("matTVec: dimension mismatch, matrix has " <> show r <> " rows, vector has " <> show (U.length v))
  | otherwise = runST $ do
      acc <- UM.replicate c 0.0
      loop 0 r $ \i -> do
        let vi = v U.! i
            off = i * c
        when (vi /= 0.0) $
          loop 0 c $ \j -> do
            cur <- UM.read acc j
            UM.write acc j (cur + dat U.! (off + j) * vi)
      U.unsafeFreeze acc

-- | Matrix-matrix product @A * B@.
matMul :: Mat -> Mat -> Mat
matMul (Mat m n aDat) b@(Mat bRows p _)
  | n /= bRows =
      error ("matMul: dimension mismatch (" <> show m <> "x" <> show n <> " * " <> show bRows <> "x" <> show p <> ")")
  | otherwise =
      let (Mat _ _ btDat) = matTranspose b
       in Mat m p $ U.generate (m * p) $ \idx ->
            let (i, j) = idx `quotRem` p
                rowA = U.slice (i * n) n aDat
                rowB = U.slice (j * n) n btDat
             in U.sum (U.zipWith (*) rowA rowB)

matAdd :: Mat -> Mat -> Mat
matAdd (Mat r1 c1 d1) (Mat r2 c2 d2)
  | r1 /= r2 || c1 /= c2 =
      error ("matAdd: dimension mismatch (" <> show r1 <> "x" <> show c1 <> " + " <> show r2 <> "x" <> show c2 <> ")")
  | otherwise = Mat r1 c1 (U.zipWith (+) d1 d2)

matScale :: Double -> Mat -> Mat
matScale s (Mat r c dat) = Mat r c (U.map (* s) dat)

maxEntry :: UM.MVector s Double -> Int -> ST s Double
maxEntry a n = go 0 0.0
  where
    len = n * n
    go !idx !acc
      | idx >= len = pure acc
      | otherwise = do
          v <- abs <$> UM.read a idx
          go (idx + 1) (if v > acc then v else acc)

maxOffDiag :: UM.MVector s Double -> Int -> ST s Double
maxOffDiag a n = goP 0 0.0
  where
    goP !p !acc
      | p >= n - 1 = pure acc
      | otherwise = goQ p (p + 1) acc
    goQ !p !q !acc
      | q >= n = goP (p + 1) acc
      | otherwise = do
          v <- abs <$> UM.read a (p * n + q)
          goQ p (q + 1) (if v > acc then v else acc)

-- | Cyclic Jacobi eigendecomposition of a symmetric @n x n@ matrix.
-- Returns eigenvalues sorted descending and orthonormal eigenvectors as columns.
jacobiEigen :: Double -> Int -> Mat -> (Vec, Mat)
jacobiEigen tol maxSweeps (Mat r c dat)
  | r /= c =
      error ("jacobiEigen: matrix must be square, got " <> show r <> "x" <> show c)
  | n == 0 = (U.empty, Mat 0 0 U.empty)
  | n == 1 = (U.singleton (dat U.! 0), Mat 1 1 (U.singleton 1.0))
  | otherwise =
      let (evalsUnsorted, vMat) = runST $ do
            a <- UM.new (n * n)
            v <- UM.replicate (n * n) 0.0
            loop 0 n $ \i -> do
              UM.write v (i * n + i) 1.0
              UM.write a (i * n + i) (dat U.! (i * n + i))
              loop (i + 1) n $ \j -> do
                let symVal = 0.5 * (dat U.! (i * n + j) + dat U.! (j * n + i))
                UM.write a (i * n + j) symVal
                UM.write a (j * n + i) symVal
            scale <- maxEntry a n
            let effTol = max 0.0 tol
                stopThresh =
                  if scale == 0.0
                    then 0.0
                    else max (min effTol (effTol * scale)) (1.0e-14 * scale)
                runSweeps !sweep
                  | sweep >= maxSweeps = pure ()
                  | otherwise = do
                      maxOff <- maxOffDiag a n
                      when (maxOff > stopThresh && maxOff > 0.0) $ do
                        loop 0 (n - 1) $ \p ->
                          loop (p + 1) n $ \q -> do
                            apq <- UM.read a (p * n + q)
                            when (abs apq > 0.0) $ do
                              app <- UM.read a (p * n + p)
                              aqq <- UM.read a (q * n + q)
                              let h = aqq - app
                                  t
                                    | abs h >= 1.0e10 * abs apq = apq / h
                                    | otherwise =
                                        let theta = h / (2.0 * apq)
                                            sgn = if theta >= 0.0 then 1.0 else -1.0
                                         in sgn / (abs theta + sqrt (1.0 + theta * theta))
                                  cs = 1.0 / sqrt (1.0 + t * t)
                                  sn = t * cs
                                  tau = sn / (1.0 + cs)
                              UM.write a (p * n + p) (app - t * apq)
                              UM.write a (q * n + q) (aqq + t * apq)
                              UM.write a (p * n + q) 0.0
                              UM.write a (q * n + p) 0.0
                              loop 0 n $ \k ->
                                when (k /= p && k /= q) $ do
                                  akp <- UM.read a (k * n + p)
                                  akq <- UM.read a (k * n + q)
                                  let akp' = akp - sn * (akq + tau * akp)
                                      akq' = akq + sn * (akp - tau * akq)
                                  UM.write a (k * n + p) akp'
                                  UM.write a (p * n + k) akp'
                                  UM.write a (k * n + q) akq'
                                  UM.write a (q * n + k) akq'
                              loop 0 n $ \k -> do
                                vkp <- UM.read v (k * n + p)
                                vkq <- UM.read v (k * n + q)
                                UM.write v (k * n + p) (vkp - sn * (vkq + tau * vkp))
                                UM.write v (k * n + q) (vkq + sn * (vkp - tau * vkq))
                        runSweeps (sweep + 1)
            runSweeps 0
            diag <- U.generateM n (\i -> UM.read a (i * n + i))
            vFrozen <- U.unsafeFreeze v
            pure (diag, Mat n n vFrozen)
          order = sortBy (comparing (Down . (evalsUnsorted U.!))) [0 .. n - 1]
          sortedEvals = U.fromList [evalsUnsorted U.! i | i <- order]
          orderVec = U.fromList order
          vDat = mData vMat
          sortedEvecs =
            Mat n n $ U.generate (n * n) $ \idx ->
              let (row, col) = idx `quotRem` n
                  origCol = orderVec U.! col
               in vDat U.! (row * n + origCol)
       in (sortedEvals, sortedEvecs)
  where
    n = r

-- | Moore-Penrose pseudoinverse of a symmetric PSD matrix, dropping eigenvalues
-- @<= tol * maxSigma@ to avoid blowing up on linearly dependent columns.
pinvSym :: Double -> Mat -> Mat
pinvSym tol m@(Mat r c _)
  | r /= c =
      error ("pinvSym: matrix must be square, got " <> show r <> "x" <> show c)
  | r == 0 = Mat 0 0 U.empty
  | otherwise =
      let (evals, evecs) = jacobiEigen defaultJacobiTol defaultJacobiSweeps m
          maxSigma = if U.null evals then 0.0 else max 0.0 (evals U.! 0)
          cutoff = max 0.0 tol * maxSigma
          invEvals = U.map (\s -> if s > cutoff && s > 0.0 then 1.0 / s else 0.0) evals
          wDat = mData evecs
       in Mat r r $ U.generate (r * r) $ \idx ->
            let (i, j) = idx `quotRem` r
                rowI = U.slice (i * r) r wDat
                rowJ = U.slice (j * r) r wDat
             in U.sum (U.zipWith3 (\a b s -> a * b * s) rowI rowJ invEvals)

-- | Factored orthogonal projector onto @col(U)@: @P = U G^+ U^T@ where @G = U^T U@.
-- Never materializes a @d x d@ matrix.
data Projector = Projector
  { prBasis :: !Mat
  , prGramPinv :: !Mat
  }
  deriving (Eq, Show)

makeProjector :: Mat -> Projector
makeProjector u =
  let g = matMul (matTranspose u) u
      gPinv = pinvSym defaultPinvTol g
   in Projector {prBasis = u, prGramPinv = gPinv}

-- | Apply a factored projector in @O(d * k + k^2)@ time.
applyProjector :: Projector -> Vec -> Vec
applyProjector (Projector u gPinv) z
  | mCols u == 0 = U.replicate (mRows u) 0.0
  | otherwise = matVec u (matVec gPinv (matTVec u z))

-- | Precomputed per-role ATC operators.
data RoleOps = RoleOps
  { roRole :: !Role
  , roDim :: !Int
  , roBasis :: !Mat
  , roSelf :: !Projector
  , roForbid :: !(Maybe Projector)
  , roCorr :: !Mat
  }
  deriving (Eq, Show)

-- | L2-normalize demonstration vectors (dropping zeros) and extract up to @kMax@
-- orthonormal left singular vectors via the @N x N@ Gram matrix @X^T X@.
buildRoleBasis :: Int -> [Vec] -> Either Text Mat
buildRoleBasis kMax vecs
  | kMax <= 0 = Left "buildRoleBasis: rank limit must be positive"
  | otherwise = case vecs of
      [] -> Left "buildRoleBasis: no demonstration vectors provided"
      (v0 : _) -> do
        let d = U.length v0
        when (d <= 0) $ Left "buildRoleBasis: demonstration vectors must have positive dimension"
        when (any (\v -> U.length v /= d) vecs) $
          Left "buildRoleBasis: demonstration vector dimension mismatch"
        when (any (U.any (\x -> isNaN x || isInfinite x)) vecs) $
          Left "buildRoleBasis: demonstration vectors contain non-finite values"
        let normVecs = mapMaybe normalizeVec vecs
        when (null normVecs) $ Left "buildRoleBasis: all demonstration vectors are zero"
        xMat <- matFromCols normVecs
        let n = mCols xMat
            gram = matMul (matTranspose xMat) xMat
            (evals, evecs) = jacobiEigen defaultJacobiTol defaultJacobiSweeps gram
            sigmaMax = if U.null evals then 0.0 else max 0.0 (evals U.! 0)
            cutoff = defaultPinvTol * sigmaMax
            limit = min kMax n
            selectedCols =
              [ uNorm
              | idx <- [0 .. limit - 1]
              , let sigma = evals U.! idx
              , sigma > cutoff && sigma > 0.0
              , let w = matCol evecs idx
                    rawU = U.map (/ sqrt sigma) (matVec xMat w)
              , Just uNorm <- [normalizeVec rawU]
              ]
        matFromCols selectedCols

validateBasisMat :: Role -> Mat -> Either Text Int
validateBasisMat role (Mat r c dat)
  | r <= 0 || c <= 0 =
      Left ("precomputeAll: basis for " <> roleName role <> " must be non-empty")
  | U.length dat /= r * c =
      Left ("precomputeAll: malformed matrix data for " <> roleName role)
  | U.any (\x -> isNaN x || isInfinite x) dat =
      Left ("precomputeAll: basis for " <> roleName role <> " contains non-finite values")
  | otherwise = Right r

-- | Precompute @P_i@, @Q_i@, and @R_i = (U_i^T U_i + lambda U_i^T Q_i U_i)^+ U_i^T@
-- for every role in the map, validating uniform embedding dimension.
precomputeAll :: Double -> Map Role Mat -> Either Text (Map Role RoleOps)
precomputeAll lambda bases
  | isNaN lambda || isInfinite lambda || lambda < 0.0 =
      Left "precomputeAll: lambda must be finite and non-negative"
  | Map.null bases =
      Left "precomputeAll: empty role bases map"
  | otherwise = do
      dims <- mapM (uncurry validateBasisMat) (Map.toList bases)
      d <- case dims of
        [] -> Left "precomputeAll: empty role bases map"
        (d0 : ds) -> do
          when (any (/= d0) ds) $ Left "precomputeAll: dimension mismatch across role bases"
          pure d0
      let roleList = Map.toList bases
      pairs <- forM roleList $ \(role, ui) -> do
        let pSelf = makeProjector ui
            otherCols = concatMap matCols [uj | (r', uj) <- roleList, r' /= role]
        mForbid <- case otherCols of
          [] -> Right Nothing
          _ -> Just . makeProjector <$> matFromCols otherCols
        let uiT = matTranspose ui
            uiTui = matMul uiT ui
            mMat = case mForbid of
              Nothing -> uiTui
              Just qProj ->
                let vi = prBasis qProj
                    b = matMul (matTranspose vi) ui
                    uiQui = matMul (matTranspose b) (matMul (prGramPinv qProj) b)
                 in matAdd uiTui (matScale lambda uiQui)
            mPinv = pinvSym defaultPinvTol mMat
            corr = matMul mPinv uiT
        pure
          ( role
          , RoleOps
              { roRole = role
              , roDim = d
              , roBasis = ui
              , roSelf = pSelf
              , roForbid = mForbid
              , roCorr = corr
              }
          )
      Right (Map.fromList pairs)

-- | Score a vector against role @i@'s subspace and forbidden other-role subspace.
-- L2-normalizes @z@, returning @Left@ on zero/non-finite vectors or dimension mismatch.
scoreVector ::
  Map Role RoleOps ->
  Role ->
  Vec ->
  Either Text (Double, Double, Maybe (Role, Double))
scoreVector opsMap role zRaw = do
  ops <- maybe (Left ("scoreVector: missing role basis for " <> roleName role)) Right (Map.lookup role opsMap)
  let d = roDim ops
  when (U.length zRaw /= d) $
    Left
      ( "scoreVector: dimension mismatch for "
          <> roleName role
          <> ", expected "
          <> T.pack (show d)
          <> ", got "
          <> T.pack (show (U.length zRaw))
      )
  z <- maybe (Left "scoreVector: cannot score zero or non-finite vector") Right (normalizeVec zRaw)
  let pz = applyProjector (roSelf ops) z
      dOut = vecNormSq (U.zipWith (-) z pz)
      dLeak = case roForbid ops of
        Nothing -> 0.0
        Just qProj -> vecNormSq (applyProjector qProj z)
      others =
        [ (otherRole, vecNormSq (applyProjector (roSelf otherOps) z))
        | (otherRole, otherOps) <- Map.toList opsMap
        , otherRole /= role
        , roDim otherOps == d
        ]
      topLeaked = case others of
        [] -> Nothing
        (x0 : xs) ->
          let best@(_, bestE) = foldl' pickMax x0 xs
           in if bestE > 1.0e-6 then Just best else Nothing
  Right (dOut, dLeak, topLeaked)
  where
    pickMax cur@(_, e1) cand@(_, e2) = if e2 > e1 then cand else cur

-- | Compute the leakage-regularized projection @z_hat = U_i (R_i z)@.
correctVector :: RoleOps -> Vec -> Vec
correctVector ops z = matVec (roBasis ops) (matVec (roCorr ops) z)

-- | Largest singular value of @U_i^T U_j@ via 'jacobiEigen' (for basis-overlap diagnostics).
maxPrincipalCos :: Mat -> Mat -> Double
maxPrincipalCos u1 u2
  | mRows u1 /= mRows u2 =
      error ("maxPrincipalCos: dimension mismatch, " <> show (mRows u1) <> " /= " <> show (mRows u2))
  | mCols u1 == 0 || mCols u2 == 0 = 0.0
  | otherwise =
      let m = matMul (matTranspose u1) u2
          gram =
            if mRows m <= mCols m
              then matMul m (matTranspose m)
              else matMul (matTranspose m) m
          (evals, _) = jacobiEigen defaultJacobiTol defaultJacobiSweeps gram
          topEig = if U.null evals then 0.0 else max 0.0 (evals U.! 0)
       in sqrt topEig

-- | Serialized role-basis artifact written under @$FISHER_HOME/fisher/role-bases/<slug>.json@.
data RoleBases = RoleBases
  { rbVersion :: Int
  , rbModel :: Text
  , rbDim :: Int
  , rbRank :: Int
  , rbSeedSha256 :: Text
  , rbBuiltAt :: Double
  , rbDemoCounts :: Map Role Int
  , rbBases :: Map Role Mat
  }
  deriving (Eq, Show)

newtype RoleCountsJson = RoleCountsJson (Map Role Int)

instance ToJSON RoleCountsJson where
  toJSON (RoleCountsJson m) =
    A.Object $
      KM.fromList [(K.fromText (roleName r), toJSON n) | (r, n) <- Map.toList m]
  toEncoding (RoleCountsJson m) =
    A.pairs (foldMap (\(r, n) -> K.fromText (roleName r) .= n) (Map.toList m))

newtype RoleBasesMapJson = RoleBasesMapJson (Map Role Mat)

instance ToJSON RoleBasesMapJson where
  toJSON (RoleBasesMapJson m) =
    A.Object $
      KM.fromList
        [ (K.fromText (roleName r), toJSON (map U.toList (matCols mat)))
        | (r, mat) <- Map.toList m
        ]
  toEncoding (RoleBasesMapJson m) =
    A.pairs
      ( foldMap
          (\(r, mat) -> K.fromText (roleName r) .= map U.toList (matCols mat))
          (Map.toList m)
      )

instance ToJSON RoleBases where
  toJSON rb =
    A.object
      [ "version" .= rbVersion rb
      , "model" .= rbModel rb
      , "dim" .= rbDim rb
      , "rank" .= rbRank rb
      , "seed_sha256" .= rbSeedSha256 rb
      , "built_at" .= rbBuiltAt rb
      , "demo_counts" .= RoleCountsJson (rbDemoCounts rb)
      , "bases" .= RoleBasesMapJson (rbBases rb)
      ]
  toEncoding rb =
    A.pairs
      ( "version" .= rbVersion rb
          <> "model" .= rbModel rb
          <> "dim" .= rbDim rb
          <> "rank" .= rbRank rb
          <> "seed_sha256" .= rbSeedSha256 rb
          <> "built_at" .= rbBuiltAt rb
          <> "demo_counts" .= RoleCountsJson (rbDemoCounts rb)
          <> "bases" .= RoleBasesMapJson (rbBases rb)
      )

parseRoleObj :: Text -> (A.Value -> AT.Parser a) -> A.Value -> AT.Parser (Map Role a)
parseRoleObj label parseVal = A.withObject (T.unpack label) $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, val) -> do
    let kTxt = K.toText k
    role <- maybe (fail ("unknown role " <> T.unpack kTxt)) pure (parseRoleName kTxt)
    parsed <- parseVal val
    pure (role, parsed)
  pure (Map.fromList pairs)

parseBasisMat :: Int -> A.Value -> AT.Parser Mat
parseBasisMat expectedDim v = do
  cols <- parseJSON v :: AT.Parser [[Double]]
  case matFromCols (map U.fromList cols) of
    Left err -> fail (T.unpack err)
    Right mat
      | expectedDim > 0 && mRows mat /= expectedDim ->
          fail
            ( "basis row dimension "
                <> show (mRows mat)
                <> " does not match dim "
                <> show expectedDim
            )
      | otherwise -> pure mat

instance FromJSON RoleBases where
  parseJSON = A.withObject "RoleBases" $ \o -> do
    ver <- o .: "version"
    model <- o .: "model"
    dim <- o .: "dim"
    rank <- o .: "rank"
    seedSha <- o .: "seed_sha256"
    builtAt <- o .: "built_at"
    demoCountsVal <- o .: "demo_counts"
    demoCounts <- parseRoleObj "demo_counts" parseJSON demoCountsVal
    basesVal <- o .: "bases"
    bases <- parseRoleObj "bases" (parseBasisMat dim) basesVal
    pure
      RoleBases
        { rbVersion = ver
        , rbModel = model
        , rbDim = dim
        , rbRank = rank
        , rbSeedSha256 = seedSha
        , rbBuiltAt = builtAt
        , rbDemoCounts = demoCounts
        , rbBases = bases
        }

-- | Read and decode a 'RoleBases' JSON file.
readRoleBases :: FilePath -> IO (Either Text RoleBases)
readRoleBases path = do
  eBytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case eBytes of
    Left err -> pure (Left (T.pack (displayException err)))
    Right bytes ->
      pure (either (Left . T.pack) Right (A.eitherDecodeStrict' bytes))

-- | Atomically write a 'RoleBases' JSON file via 'Fisher.Atomic.atomicWriteWith'.
writeRoleBases :: FilePath -> RoleBases -> IO ()
writeRoleBases path rb =
  atomicWriteWith ".role-bases_.tmp" path (\h -> LBS.hPut h (A.encode rb))

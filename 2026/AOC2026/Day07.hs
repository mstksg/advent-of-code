{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day07
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 7.  See "AOC.Solver" for the types used in this module!
--
-- After completing the challenge, it is recommended to:
--
-- *   Replace "AOC.Prelude" imports to specific modules (with explicit
--     imports) for readability.
-- *   Remove the @-Wno-unused-imports@ and @-Wno-unused-top-binds@
--     pragmas.
-- *   Replace the partial type signatures underscores in the solution
--     types @_ :~> _@ with the actual types of inputs and outputs of the
--     solution.  You can delete the type signatures completely and GHC
--     will recommend what should go in place of the underscores.
module AOC2026.Day07 (
  day07a,
  day07b,
)
where

import AOC.Prelude
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import qualified Data.IntSet as IS
import qualified Data.IntSet.NonEmpty as NEIS
import qualified Data.List.NonEmpty as NE
import qualified Data.List.PointedList as PL
import qualified Data.List.PointedList.Circular as PLC
import qualified Data.Map as M
import qualified Data.Map.NonEmpty as NEM
import qualified Data.OrdPSQ as PSQ
import qualified Data.Sequence as Seq
import qualified Data.Sequence.NonEmpty as NESeq
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Sized as SV
import GHC.TypeNats
import qualified Linear as L
import qualified Numeric.LinearAlgebra as H
import qualified Numeric.LinearAlgebra.Static as HS
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- SKDTP is -116,+108 from DJSBNW
-- VMHN is between GQBKH and QQ
-- TP is between KDRC and KKPQKT
-- CMRG is -32,-189 from CFK
-- FB is between CDDBM and BBNDR
-- MH is +331,+112 from GVCWD
-- T is +107,+6 from WTWQC
-- BGDQSV is -211,-143 from QNF
-- DSFDNF is at 10067,10863
-- KQ is between NGQK and FJWH
-- BVTB is +101,+177 from MVJGK
-- DPDB is between RWHV and CHSF
-- CHB is between NKC and WPMWS
-- NND is between HKVF and DNN
-- MBWM is between BFR and GJFBQ
-- DSFDNF is at 10067,10863

data Con a
  = At Point
  | Halfway a a
  -- | Extrap a a
  | Relative Point a
  deriving stock (Show, Eq, Ord, Functor, Foldable)

parseConstraint :: String -> (String, Con String)
parseConstraint str = case words str of
  p : rest -> (p,) case rest of
    ["is", "at", v] -> At $ parseV v
    ["is", "between", q, "and", r] -> Halfway q r
    ["is", v, "from", q] -> Relative (parseV v) q
    r -> error $ show r
  r -> error $ show r

parseV :: String -> Point
parseV = fmap (read . filter (/= '+')) . fromJust . listV2 . splitOn ","

day07a :: _ :~> _
day07a =
  MkSol
    { sParse =
        noFail $
          M.fromListWith (<>) . map (second NES.singleton . parseConstraint) . lines
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        noFail $ \mp ->
          let res = mp <&> \constr -> S.findMin . foldr1 S.intersection $ fmap go $ NES.toList constr
              go = \case
                At p -> S.singleton p
                Halfway q r -> S.singleton $ liftA2 div ((res M.! q) + (res M.! r)) 2
                Relative v q -> S.singleton $ (res M.! q) + v
           in res M.! "SHOVEL"
    }

-- invertMap :: Map String (NESet (Con String)) -> Map String (NESet (Con String))
-- invertMap mp = M.fromListWith (<>) do
--   (k, ctrs) <- M.toList mp
--   c <- toList ctrs
--   case c of
--     At p -> [(k, NES.singleton (At p))]
--     Halfway u v ->
--       [ (u, NES.singleton (Extrap v k))
--       , (v, NES.singleton (Extrap u k))
--       ]
--     Extrap u v -> [(v, NES.singleton (Halfway u k))]
--     Relative r u -> [(u, NES.singleton (Relative (negate r) k))]

(!) :: (Ord k, Show k) => Map k a -> k -> a
mp ! k = case M.lookup k mp of
  Nothing -> error (show k)
  Just v -> v

data Row c a = Row { rowConst :: V2 a, rowCoef :: Map c a }
  deriving (Eq, Ord, Show, Functor)

addRow :: (Num a, Ord c) => Row c a -> Row c a -> Row c a
addRow (Row r1 cs1) (Row r2 cs2) = Row (r1 + r2) (M.unionWith (+) cs1 cs2)

killZero :: (Eq a, Num a, Ord c) => Row c a -> Row c a
killZero r = r { rowCoef = M.filter (/= 0) (rowCoef r)}

coeffs :: Ord c => Con c -> Row c Rational
coeffs = \case
    At r -> Row (fromIntegral <$> r) M.empty
    Halfway a b -> Row 0 $ M.fromList [(a, 1/2), (b, 1/2)]
    Relative r a -> Row (fromIntegral <$> r) $ M.singleton a 1

addSelf :: (Num a, Ord c) => c -> Row c a -> Row c a
addSelf x r = r { rowCoef = M.insertWith (+) x (-1)  $ rowCoef r}

-- coeffs :: Ord a => Con a -> Map (Maybe a) (V2 Rational)
-- coeffs = \case
--     At r -> M.singleton Nothing (fromIntegral <$> r)
--     Halfway a b -> M.fromList [(Just a, 1/2), (Just b, 1/2)]
--     Extrap a b -> M.fromList [(Just a, -1), (Just b, 2)]
--     Relative r a -> M.fromList [(Just a, 1), (Nothing, fromIntegral <$> r)]

-- invertCoeffs :: Map a (Map (Maybe a) (V2 Rational)) -> Map a (Map (Maybe a) (V2 Rational))
-- invertCoeffs mp = M.unionWith (M.unionWith (+)) mp $ M.fromListWith (M.unionWith (+))
--     [ (b, M.singleton (Just a) (recip <$> c))
--       | (a, cs) <- M.toList mp
--     , (Just b, c) <- M.toList cs
--     ]

-- -- | check if there is anything that isn't fully reduced yet (only has a
-- -- Nothing or self) term and reduces a single variable off of it by finding a suitable
-- -- reducer and adding the row
-- stepReduce :: forall a. (Ord a) => Map a (Map (Maybe a) (V2 Rational)) -> Map a (Map (Maybe a) (V2 Rational))
-- stepReduce mp0 = M.mapWithKey go mp0
--   where
--     go :: a -> Map (Maybe a) (V2 Rational) -> Map (Maybe a) (V2 Rational)
--     go x cs = M.unionWith (+) sumTerm cs
--       where
--         sumTerm = M.unionsWith (+) . toList $ M.intersectionWithKey reduce reductionTargets mp0
--         reduce c factor row = (* (factor / selfTerm)) <$> row
--           where
--             selfTerm = row M.! Just c
--         reductionTargets = M.fromList
--           [ (y, c)
--             | (Just y, c) <- M.toList cs
--           , c /= 0
--           , y /= x
--           ]

-- | picks out a single privileged row for a key and uses it to reduce
-- everthing else out of it. 
reduceVar :: forall c. (Ord c) => c -> [Row c Rational] -> [Row c Rational]
reduceVar k clist = case firstJust (traverse goodRow) (zip [0..] clist) of
                      Nothing -> clist
                      Just (i, r) -> map (applyRow i r) (zip [0..] clist)
  where
    goodRow :: Row c Rational -> Maybe (Row c Rational)
    goodRow r = do
        guard (all (== 0) lt)
        x <- eq
        guard $ x /= 0
        pure $ fmap (/ x) r
      where 
        (lt, eq, _) = M.splitLookup k (rowCoef r)
    applyRow :: Int -> Row c Rational -> (Int, Row c Rational) -> Row c Rational
    applyRow n g (i, r) = case M.lookup k (rowCoef r) of
       Nothing -> r
       Just 0 -> killZero r
       Just y
        | n == i -> killZero r 
        | otherwise -> killZero $ addRow ((*negate y) <$> g) r

-- (2634, 10339) - 1/4 x = 0
-- (2634, 10339) = 1/4 x

    -- go :: a -> Map (Maybe a) (V2 Rational) -> Map (Maybe a) (V2 Rational)
    -- go x cs = M.unionWith (+) sumTerm cs
    --   where
    --     sumTerm = M.unionsWith (+) . toList $ M.intersectionWithKey reduce reductionTargets mp0
    --     reduce c factor row = (* (factor / selfTerm)) <$> row
    --       where
    --         selfTerm = row M.! Just c
    --     reductionTargets = M.fromList
    --       [ (y, c)
    --         | (Just y, c) <- M.toList cs
    --       , c /= 0
    --       , y /= x
    --       ]


-- WJB is -262,-301 from X        x + (-262,-301) = wjb
--                                x - wjb + (-262,-301) = 0
-- WJB is -262,-301 from FFQ      w + (-262,-301) = wjb
-- BF is at 9691,10374               (9691,10374) = bjf

day07b :: _ :~> _
day07b =
  MkSol
    { sParse =
        noFail $
          map parseConstraint . lines
    -- , sShow = show
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        \conList ->
            let coefList = map (uncurry addSelf . second coeffs) conList
                allKeys = foldMap (M.keysSet . rowCoef) coefList
                reduced = filter (not . M.null . rowCoef) $ S.foldl' (flip reduceVar) coefList allKeys
                weCareAbout = flip firstJust reduced $ \Row{..} -> do
                  guard $ M.keysSet rowCoef == S.singleton "X"
                  x <- M.lookup "X" rowCoef
                  pure (round . (/negate x) <$> rowConst)
             in weCareAbout

          -- Just
          --   let mp = M.unionWith (<>) mp0 $ invertMap mp0
          --       addSelf x = M.insertWith (+) (Just x) 1
          --       matrix = M.mapWithKey addSelf $ M.unionsWith (+) . map coeffs . toList <$> mp
          --    in matrix M.! "X"
            --     allStrings = foldMap (foldMap (S.fromList . toList)) mp
            --     numStrings = M.size mp
            --  in case someNatVal (fromIntegral numStrings * 2 + 1) of
            --       SomeNat @n _ -> H.toLists . HS.extract $ buildMat @n mp
                  --     res = mp <&> \constr -> S.findMin . foldr1 S.intersection $ fmap go $ NES.toList constr
                  --     go = \case
                  --       At p -> S.singleton p
                  --       Halfway q r -> S.singleton $ liftA2 div ((res ! q) + (res ! r)) 2
                  --       Extrap q r -> S.singleton $ liftA2 (\x y -> y + (y - x)) (res ! q) (res ! r)
                  --       Relative v q -> S.singleton $ (res ! q) + v
                  --  in res M.! "X"
                  -- let step :: Map String Point -> Map String Point
                  --     step solved = M.foldlWithKey' go solved mp
                  --     go :: Map String Point -> String -> NESet (Con String) -> Map String Point
                  --     go s0 k = foldl' go' s0
                  --       where
                  --         go' :: Map String Point -> Con String -> Map String Point
                  --         go' solved = \case
                  --           At p -> M.insert k p solved
                  --           Relative p u ->
                  --             mconcat
                  --               [ case M.lookup u solved of
                  --                   Nothing -> solved
                  --                   Just q -> M.insert k (q + p) solved
                  --               , case M.lookup k solved of
                  --                   Nothing -> solved
                  --                   Just q -> M.insert u (q - p) solved
                  --               ]
                  --           Halfway u v ->
                  --             mconcat
                  --               [ case (,) <$> M.lookup u solved <*> M.lookup v solved of
                  --                   Nothing -> solved
                  --                   Just (x, y) -> M.insert k (liftA2 div (x + y) 2) solved
                  --               , case (,) <$> M.lookup k solved <*> M.lookup v solved of
                  --                   Nothing -> solved
                  --                   Just (o, y) -> M.insert u (o - (y - o)) solved
                  --               , case (,) <$> M.lookup u solved <*> M.lookup k solved of
                  --                   Nothing -> solved
                  --                   Just (x, o) -> M.insert v (o + (o - x)) solved
                  --               ]
                  --  in Just $ (M.! "X") $ iterate step M.empty !! 10000
                  -- -- in (M.! "X") <$> firstRepeated (iterate step M.empty)
                  -- firstRepeated :: Ord a => [a] -> Maybe a
                  -- firstRepeated = firstRepeatedBy id
                  -- let mp = M.unionWith (<>) mp0 $ M.fromList
                  --       [ (q, NES.singleton (Relative (negate p) k))
                  --         |  (k, ctrs) <- M.toList mp0
                  --       , Relative p q <- toList $ NES.toList ctrs
                  --       ]
                  --     res = mp <&> \constr -> S.findMin . foldr1 S.intersection $ fmap go $ NES.toList constr
                  --     go = \case
                  --       At p -> S.singleton p
                  --       Halfway q r -> S.singleton $ liftA2 div ((res M.! q) + (res M.! r)) 2
                  --       Relative v q -> S.singleton $ (res M.! q) + v
                  --  in res M.! "X"
    }

-- buildMat :: forall n. KnownNat n => Map String (NESet (Con String)) -> HS.Sq n
-- buildMat mp =
--   let numStrings = M.size mp
--       mulVec = SV.generate @n \i ->
--         let (strIx, xOrY) = fromIntegral i `divMod` 2
--             indexor :: Lens' Point Int
--             indexor
--               | xOrY == 0 = _x
--               | otherwise = _y
--             onVar u = SV.generate @n \j ->
--               let (s', c') = fromIntegral j `divMod` 2
--                in if c' == xOrY && M.lookupIndex u mp == Just s' then 1 else 0
--             konst p = SV.generate @n \j -> if j == maxBound then fromIntegral (view indexor p) else 0
--          in if strIx == numStrings
--               then SV.generate @n \j -> if j == maxBound then 1 else 0
--               else
--                 sum
--                   [ case ctrs of
--                       At v -> konst v
--                       Halfway u v -> (/ 2) <$> (onVar u + onVar v)
--                       Extrap u v -> 2 * onVar v - onVar u
--                       Relative p u -> onVar u + konst p
--                   | ctrs <- toList . snd $ M.elemAt strIx mp
--                   ]
--    in HS.matrix (foldMap SV.toList mulVec)

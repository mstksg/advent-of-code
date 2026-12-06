-- |
-- Module      : AOC2017.Day18
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 18.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day18 (
  day18a,
  day18b,
)
where

import AOC.Solver (type (:~>) (..))
import Control.Applicative (many)
import Control.Lens (at, makeClassy, non, use, zoom, (.=))
import Control.Monad (guard, when)
import Control.Monad.Accum (MonadAccum (..))
import Control.Monad.State (MonadState, State, StateT, evalState, execStateT)
import Control.Monad.Trans.Accum (Accum, evalAccum)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Control.Monad.Writer (MonadWriter (..), WriterT, execWriterT)
import Data.Char (isAlpha)
import Data.Functor.Combinator (Free, inject, interpret, (!+!), type (:+:) (..))
import Data.Kind (Type)
import qualified Data.List.PointedList as P
import qualified Data.Map as M
import Data.Monoid (First (..), Last (..))
import qualified Data.Vector.Sized as V

{-
******************
*  The Language  *
******************
-}

type Addr = Either Char Int

addr :: String -> Addr
addr [c] | isAlpha c = Left c
addr str = Right (read str)

data Op
  = OSnd Addr
  | OBin (Int -> Int -> Int) Char Addr
  | ORcv Char
  | OJgz Addr Addr

parseOp :: String -> Op
parseOp inp = case words inp of
  "snd" : (addr -> c) : _ -> OSnd c
  "set" : (x : _) : (addr -> y) : _ -> OBin (const id) x y
  "add" : (x : _) : (addr -> y) : _ -> OBin (+) x y
  "mul" : (x : _) : (addr -> y) : _ -> OBin (*) x y
  "mod" : (x : _) : (addr -> y) : _ -> OBin mod x y
  "rcv" : (x : _) : _ -> ORcv x
  "jgz" : (addr -> x) : (addr -> y) : _ -> OJgz x y
  _ -> error "Bad parse"

parse :: String -> Maybe (P.PointedList Op)
parse = P.fromList . map parseOp . lines

{-
**************************
*  The Abstract Machine  *
**************************
-}

data Memory :: Type -> Type where
  MGet :: Char -> Memory Int
  MSet :: Char -> Int -> Memory ()
  MMov :: Int -> Memory ()
  MPk :: Memory Op

-- | Abstract data type describing "IO" available to the abstract machine
data Command :: Type -> Type where
  -- | input is current value of buffer
  CRcv :: Int -> Command Int
  -- | input is thing being sent
  CSnd :: Int -> Command ()

type Machine = Free (Memory :+: Command)

cRcv :: Int -> Machine Int
cRcv = inject . R1 . CRcv
cSnd :: Int -> Machine ()
cSnd = inject . R1 . CSnd
cGet :: Char -> Machine Int
cGet = inject . L1 . MGet
cSet :: Char -> Int -> Machine ()
cSet r = inject . L1 . MSet r
cMov :: Int -> Machine ()
cMov = inject . L1 . MMov
cPk :: Machine Op
cPk = inject $ L1 MPk

data ProgState = PS
  { _psTape :: P.PointedList Op
  , _psRegs :: M.Map Char Int
  }

makeClassy ''ProgState

-- | Single step through program tape.
stepTape :: Machine ()
stepTape =
  cPk >>= \case
    OSnd x -> do
      cSnd =<< addrVal x
      cMov 1
    OBin f x y -> do
      yVal <- addrVal y
      cSet x . (`f` yVal) =<< cGet x
      cMov 1
    ORcv x -> do
      y <- cRcv =<< cGet x
      cSet x y
      cMov 1
    OJgz x y -> do
      xVal <- addrVal x
      cMov
        =<< if xVal > 0
          then addrVal y
          else return 1
  where
    addrVal (Left r) = cGet r
    addrVal (Right x) = return x

interpMem ::
  (MonadState s m, MonadFail m, HasProgState s) =>
  Memory a ->
  m a
interpMem = \case
  MGet c -> use (psRegs . at c . non 0)
  MSet c x -> psRegs . at c . non 0 .= x
  MMov n -> do
    Just t' <- P.moveN n <$> use psTape
    psTape .= t'
  MPk -> use (psTape . P.focus)

{-
************************
*  Context for Part A  *
************************
-}

execPartA ::
  MaybeT (StateT ProgState (WriterT (First Int) (Accum (Last Int)))) a ->
  ProgState ->
  Maybe Int
execPartA p s =
  getFirst
    . flip evalAccum mempty
    . execWriterT
    . flip execStateT s
    . runMaybeT
    $ p

-- | Interpet Command for Part A
interpA ::
  (MonadAccum (Last Int) m, MonadWriter (First Int) m) =>
  Command a ->
  m a
interpA = \case
  CRcv x -> do
    when (x /= 0) $
      tell . First . getLast =<< look
    return x
  CSnd x ->
    add (Last (Just x))

day18a :: P.PointedList Op :~> Int
day18a =
  MkSol
    { sParse = parse
    , sShow = show
    , sSolve =
        execPartA (many . interpret (interpMem !+! interpA) $ stepTape)
          . (`PS` M.empty)
    }

{-
************************
*  Context for Part B  *
************************
-}

data Thread = T
  { _tState :: ProgState
  , _tBuffer :: [Int]
  }

makeClassy ''Thread

instance HasProgState Thread where
  progState = tState

-- | Interpet Command for Part B, with an [Int] writer side-channel
interpB ::
  (MonadFail m, MonadState s m, HasThread s) =>
  Command a ->
  WriterT [Int] m a
interpB = \case
  CSnd x -> tell [x]
  CRcv _ -> do
    x : xs <- use tBuffer
    tBuffer .= xs
    return x

type MultiState = V.Vector 2 Thread

-- | Single step through both threads.  Nothing = both threads terminate
stepThreads ::
  MaybeT (State MultiState) Int
stepThreads = do
  outA <-
    execWriterT . zoom (V.ix 0)
      $ many
      $ interpret (interpMem !+! interpB) stepTape
  outB <-
    execWriterT . zoom (V.ix 1)
      $ many
      $ interpret (interpMem !+! interpB) stepTape
  V.ix 0 . tBuffer .= outB
  V.ix 1 . tBuffer .= outA
  guard . not $ null outA && null outB
  return $ length outB

day18b :: P.PointedList Op :~> Int
day18b =
  MkSol
    { sParse = parse
    , sShow = show
    , sSolve = \t -> do
        ms <-
          V.fromList
            [ T (PS t (M.singleton 'p' 0)) []
            , T (PS t (M.singleton 'p' 1)) []
            ]
        pure
          . sum
          . concat
          . evalState (runMaybeT (many stepThreads))
          $ ms
    }

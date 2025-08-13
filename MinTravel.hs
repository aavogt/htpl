{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
module MinTravel where

import Control.Lens
import Control.Monad
import Control.Monad.LPMonad
import Data.LinearProgram
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Map as Map
import Data.Maybe (fromJust)
import Prelude (Double, Eq (..), IO, Int, Maybe (..), Ord (..), Show, length, map, otherwise, (!!), ($), Bool, (&&), error, (.), (||))
import qualified Prelude
import Data.List
import Data.Tuple

minimumTravel :: (Ord a, Show a) => a -> (a -> a -> Double) -> [(a, a)] -> IO [(a, a)]
minimumTravel p0 d segs = evalLPT $ do
  let n = length segs
      getPoint i
        | i == n = (p0, p0)
        | otherwise = segs !! i

      -- x_ijkl will be 1 if segment i and j are connected
      -- in the orientation specified by k and l.
      -- In other words, consider ik to be the index of one point
      -- and jl to be the other point
      -- only include j<i because distances are symmetric,
      -- so I'll figure out the direction later
      indices =
        [ (i, j, k, l)
          | i <- [0 .. n],
            j <- [0 .. i - 1],
            k <- [0 :: Int, 1],
            l <- [0 :: Int, 1]
        ]

  setObjective $
    M.fromList
      [ (ijkl, dist)
        | ijkl@(i, j, k, l) <- indices,
          let dist = select k (getPoint i) `d` select l (getPoint j)
      ]

  -- Every segment endpoint is to be connected once
  forM_ [0 .. n] \i -> forM_ [0,1] \ k -> do
    M.fromList [((i, j, k, l), 1) | j <- [0 .. i-1], l <- [0, 1]] `equalTo` 1
    M.fromList [((j, i, l, k), 1) | j <- [0 .. i-1], l <- [0, 1]] `equalTo` 1

  -- all variables are binary
  mapM_ (`setVarKind` BinVar) indices
  (retCode, Just (obj, solution)) <- glpSolve mipDefaults

  -- Extract the solution
  let selectedEdges = [ijkl | ijkl <- indices, solution Map.! ijkl > 0.5]

      ([p0ix, p0ix'], _) = partition (\(i,j,k,l) -> i == n) selectedEdges
      -- selectedEdges isn't sorted
      reorderedSegs = map (\(i, j, k, l) -> (select k (getPoint i), select l (getPoint j))) 
          $ reorderEdges p0ix selectedEdges

  return reorderedSegs
  where
    select 0 (a, _) = a
    select 1 (_, b) = b

type Ix = (Int, Int, Int, Int)

reorderEdges ix0 ixs = case next ix0 ixs of
  Just (a, bs) -> ix0 : reorderEdges a bs
  Nothing -> [ix0]

next :: Ix -> [Ix] -> Maybe (Ix, [Ix])
next (i,j,k,l) xs = case partition (\(i',j',k',l') -> i' == j && k' == l || i == i' && k == k') xs of
  (a:as, bs) -> Just (a, as ++ bs)
  _ -> Nothing

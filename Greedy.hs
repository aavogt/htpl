{-# LANGUAGE ScopedTypeVariables #-}

module Greedy where

import Control.Lens
import Data.List
import Test.Hspec
import Test.QuickCheck

minTravelObj :: ((Bool, a) -> (Bool, a) -> Double) -> [(Bool, a)] -> Double
minTravelObj d (x : y : ys) = d x y + minTravelObj d (y : ys)
minTravelObj _ _ = 0

minTravel :: (Eq a) => ((Bool, a) -> (Bool, a) -> Double) -> [a] -> (Bool, a) -> [(Bool, a)]
minTravel d xs x0 = case splitMin (d x0) [(b, x) | x <- xs, b <- [False, True]] of
  Just (a, bs) -> a : minTravel d [b | (True, b) <- bs, b /= snd a] (a & _1 %~ not)
  Nothing -> []

-- TODO expose more structure to minTravel ie, take a function -> V2 Double
-- generate a KDTree
-- so that splitMin won't have to test every point, but maybe it's fast enough for now?
splitMin :: (Ord b) => (a -> b) -> [a] -> Maybe (a, [a])
splitMin f xs = case sortOn fst [(f x, x) | x <- xs] of
  x : xs -> Just (snd x, map snd xs)
  _ -> Nothing

test = hspec $ do
  describe "minTravel" $ do
    it "produces a permutation of the input list" $
      property $
        \(Positive n) x0 ->
          let xs = [0 .. n :: Int]
              result = minTravel dummyDistance xs x0
           in sort (map snd result) == sort xs
    it "idempotent" $
      property $
        \(Positive n) x0 ->
          let xs = [0 .. n :: Int]
              result1 = minTravel dummyDistance xs x0
              result2 = minTravel dummyDistance (map snd result1) x0
           in minTravelObj dummyDistance result1 == minTravelObj dummyDistance result2

dummyDistance (b, i) (c, j) = fromIntegral (fromEnum b + 3 * fromEnum c) + 5 * fromIntegral i + 7 * fromIntegral j

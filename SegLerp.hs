{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PartialTypeSignatures #-}

module SegLerp where

import Control.Lens
import Data.Foldable (toList)
import qualified Data.Map.Strict as MM
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Linear
import Linear.Metric (distance)
import Linear.V2 (V2 (..))

segLerpMap :: (_) => Seq (v Double) -> Double -> Double -> Seq (v Double)
segLerpMap seg _ _ | Seq.length seg < 2 = seg
segLerpMap seg f t =
  let ab = seg `Seq.zip` Seq.drop 1 seg
      ds = Seq.scanl (\d (a, b) -> d + distance a b) 0 ab
      segM = MM.fromList $ toList $ Seq.zip ds ab
      (beforeF, atF, afterF) = MM.splitLookup f segM
      (beforeT, atT, afterT) = MM.splitLookup t m1
      m1 = afterF & at f .~ atF
      m2 = beforeT & at t .~ atT
      start = case MM.findMax m1 of
        (d, (p1, p2)) -> lerpl (f - d) p1 p2
      end = case MM.findMin m2 of
        (d, (p1, p2)) -> lerpl (t - d) p1 p2
      flatten = Seq.fromList . concatMap (\(a, b) -> [a, b]) . MM.elems
   in start :< (flatten beforeT :> end)

-- | `lerp` except the direction vector is normalized
lerpl d a b = a + d *^ normalize (b - a)

segLen :: (Metric v) => Seq (v Double) -> Double
segLen seg =
  let ab = seg `Seq.zip` Seq.drop 1 seg
   in foldl (\d (a, b) -> d + distance a b) 0 ab

-- | @segLerp seg f t@ returns part of seg which starts at distance f and ends at distance t along the line.
--
-- this does a linear search, segLerpMap builds a Map
segLerp seg f t = trimL f $ trimR (segLen seg - t) seg
  where
    trimL d (x :< y :< ys)
      | d < dxy = lerp (d / dxy) x y :< y :< ys
      | otherwise = trimL (d - dxy) (y :< ys)
      where
        dxy = distance x y
    trimL _ x = x

    trimR d (ys :> y :> x)
      | d < dxy = ys :> y :> lerp (d / dxy) x y
      | otherwise = trimR (d - dxy) (ys :> y)
      where
        dxy = distance x y
    trimR _ x = x

test1 =
  let s :: Seq (V2 Double)
      s = [0, 1, 3, 4]
   in (segLen s, segLerp s 0.5 3, segLerpMap s 0.5 3)

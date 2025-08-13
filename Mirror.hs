{-# LANGUAGE BlockArguments #-}
module Mirror where

import Linear
import Test.Hspec

mirrorAcross :: V2 Double -> V2 Double -> V2 Double -> V2 Double
mirrorAcross (V2 x1 y1) (V2 x2 y2) (V2 qx qy) = V2 (2 * px - qx) (2 * py - qy)
  where
    dx = x2 - x1
    dy = y2 - y1
    t = ((qx - x1) * dx + (qy - y1) * dy) / (dx * dx + dy * dy)
    px = x1 + t * dx
    py = y1 + t * dy

test = hspec do
  describe "mirrorAcross" $ do
    it "mirrors a point across a line" $ do
      let p1 = V2 0 0
          p2 = V2 1 1
          q = V2 1 0
          expected = V2 0 1
      mirrorAcross p1 p2 q `shouldBe` expected
    it "mirrors a point across the x-axis" $ do
      let p1 = V2 0 0
          p2 = V2 1 0
          q = V2 1 1
          expected = V2 1 (-1)
      mirrorAcross p1 p2 q `shouldBe` expected

    it "mirrors a point across the y-axis" $ do
      let p1 = V2 0 0
          p2 = V2 0 1
          q = V2 1 1
          expected = V2 (-1) 1
      mirrorAcross p1 p2 q `shouldBe` expected

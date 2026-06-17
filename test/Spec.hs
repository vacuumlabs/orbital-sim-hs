module Main where

import Test.Hspec
import Orbital.Vec2
import Orbital.Body

main :: IO ()
main = hspec $ do
  describe "Vec2" $ do
    it "adds componentwise" $
      Vec2 1 2 .+. Vec2 3 4 `shouldBe` Vec2 4 6
    it "subtracts componentwise" $
      Vec2 5 7 .-. Vec2 1 2 `shouldBe` Vec2 4 5
    it "scales by a scalar" $
      Vec2 1 2 .* 3 `shouldBe` Vec2 3 6
    it "computes the dot product" $
      Vec2 1 2 `dot` Vec2 3 4 `shouldBe` (11 :: Double)
    it "computes magnitude of (3,4) as 5" $
      magnitude (Vec2 3 4) `shouldBe` (5 :: Double)
    it "has a zero vector" $
      zero `shouldBe` Vec2 0 0

  describe "Body" $ do
    it "sums momentum (m*v) across all bodies" $ do
      let a = Body "A" 2 zero (Vec2 1 0)
          b = Body "B" 3 zero (Vec2 0 2)
      totalMomentum (World [a, b]) `shouldBe` Vec2 2 6
    it "has zero momentum for an empty world" $
      totalMomentum (World []) `shouldBe` zero

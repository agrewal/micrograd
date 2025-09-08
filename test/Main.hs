module Main (main) where

import Micrograd.Engine
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Micrograd.Engine" $ do
    it "evaluates Scalar" $ do
      evaluate (Scalar 5) `shouldBe` (5 :: Double)

    it "evaluates Negate" $ do
      evaluate (Negate (Scalar 5)) `shouldBe` (-5 :: Double)

    it "evaluates ReLU" $ do
      evaluate (ReLU (Scalar (-3))) `shouldBe` (0 :: Double)
      evaluate (ReLU (Scalar 3)) `shouldBe` (3 :: Double)

    it "evaluates Add" $ do
      evaluate (Add (Scalar 2) (Scalar 3)) `shouldBe` (5 :: Double)

    it "evaluates Multiply" $ do
      evaluate (Multiply (Scalar 2) (Scalar 3)) `shouldBe` (6 :: Double)

    it "backpropagates through Scalar" $ do
      backward (Scalar 5) 1 `shouldBe` (1 :: Double)

    it "backpropagates through Negate" $ do
      backward (Negate (Scalar 5)) 1 `shouldBe` (-1 :: Double)

    it "backpropagates through ReLU" $ do
      backward (ReLU (Scalar (-3))) 1 `shouldBe` (0 :: Double)
      backward (ReLU (Scalar 3)) 1 `shouldBe` (1 :: Double)

    it "backpropagates through Add" $ do
      backward (Add (Scalar 2) (Scalar 3)) 1 `shouldBe` (1 + 1 :: Double)

    it "backpropagates through Multiply" $ do
      backward (Multiply (Scalar 2) (Scalar 3)) 1 `shouldBe` (3 + 2 :: Double)

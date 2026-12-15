module Specs.Util.NumberSpec where

import System.Random
import Test.Hspec

import Shared.Util.Number

numberSpec =
  describe "Number" $
    describe "generateIntInRange" $ do
      it "is not derived from the global StdGen" $ do
        gen <- getStdGen
        number <- generateIntInRange 0 maxBound
        number `shouldNotBe` fst (randomR (0, maxBound :: Int) gen)
      it "stays in the range" $ do
        numbers <- mapM (const $ generateIntInRange 100000 999999) [1 .. 1000 :: Int]
        numbers `shouldSatisfy` all (\n -> n >= 100000 && n <= 999999)

module Specs.Util.UuidSpec where

import qualified Data.UUID as U
import System.Random
import Test.Hspec

import Shared.Util.Uuid

uuidSpec =
  describe "Uuid" $
    describe "generateUuid" $
      it "is not derived from the global StdGen" $ do
        gen <- getStdGen
        uuid <- generateUuid
        uuid `shouldNotBe` (fst (random gen) :: U.UUID)

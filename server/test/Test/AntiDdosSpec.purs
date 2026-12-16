module Test.AntiDdosSpec where

import Prelude

import Effect.Class (liftEffect)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.QuickCheck (quickCheck')


spec :: Spec Unit
spec = do
  describe "AntiDdos tests" do

    it "should prove that 1 equals 1" do
      1 `shouldEqual` 1

    it "should prove that 2 + 2 equals 4" do
      (2 + 2) `shouldEqual` 4

    it "adding zero preserves any integer" do
      liftEffect $ quickCheck' 100 \x ->
        x + 0 == x

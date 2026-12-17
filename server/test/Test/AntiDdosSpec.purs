module Test.AntiDdosSpec where

import Prelude

import AntiDdos
import Common
import Effect.Class (liftEffect)
import Data.Either (Either(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, fail)
import Test.QuickCheck (quickCheck')


spec :: Spec Unit
spec = do
  describe "AntiDdos tests" do

    it "should prove that 1 equals 1" do
      let
        options = defaultAntiDdosOptionsWith \o -> o { maxClients=2, maxTasks=2 }
        -- clientId1 = ClientId { Nothing, }
      liftEffect $ newAntiDdos options
      >>= \allClients ->
        case allClients of
          Left e -> fail $ "newAntiDdos failed: " <> show e
          Right _ -> do
            liftEffect $ isAllowedEff (RefBackend allClients) client1 now
            -- >>= \
      (2 + 2) `shouldEqual` 4

    it "should prove that 2 + 2 equals 4" do
      (2 + 2) `shouldEqual` 4

    it "adding zero preserves any integer" do
      liftEffect $ quickCheck' 100 \x ->
        x + 0 == x

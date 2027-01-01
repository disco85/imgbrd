module Test.AntiDdosSpec where

import Prelude

import AntiDdos
import Common
import Effect.Class (liftEffect)
import Data.Either (Either(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, fail)
import Test.QuickCheck (quickCheck')
import Ip as Ip


spec :: Spec Unit
spec = do
  describe "AntiDdos tests" do
    it "Simplest AntiDdos call" $ liftEffect do
      let
        options = defaultOptionsWith _ { maxClients=2, maxTasks=2 }
        clientId1 = clearnetClientId $ Ip.fromByte4 $ Ip.Byte4 192 168 1 1
      eitherAllClients <- newAntiDdos options
      case eitherAllClients of
        Left e -> fail $ "newAntiDdos failed: " <> show e
        Right allClients -> do
          decision <-
            runAntiDdosM allClients
              $ isAllowedImpl
                  clientId1
                  LinkPreviewTaskId
          decision `shouldEqual` Allowed

    it "should prove that 2 + 2 equals 4" do
      (2 + 2) `shouldEqual` 4

    it "adding zero preserves any integer" do
      liftEffect $ quickCheck' 100 \x ->
        x + 0 == x

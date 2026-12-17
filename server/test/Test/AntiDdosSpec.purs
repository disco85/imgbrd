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
    it "should prove that 1 equals 1" do
      let
        options = defaultAntiDdosOptionsWith \o -> o { maxClients=2, maxTasks=2 }
        clientId1 = clearnetClientId $ Ip.fromByte4 $ Ip.Byte4 192 168 1 1
      eitherAllClients <- liftEffect $ newAntiDdos options
      case eitherAllClients of
        Left e -> fail $ "newAntiDdos failed: " <> show e
        Right allClients -> liftEffect do
          now <- timeNow
          decision <- -- liftEffect
            isAllowedEff
              (RefBackend allClients)
              clientId1
              LinkPreviewTaskId
              now
          decision `shouldEqual` Allowed
      (2 + 2) `shouldEqual` 4

    it "should prove that 2 + 2 equals 4" do
      (2 + 2) `shouldEqual` 4

    it "adding zero preserves any integer" do
      liftEffect $ quickCheck' 100 \x ->
        x + 0 == x

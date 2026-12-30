module ModelTests where

import qualified Data.Map.Strict as M
import Simplex.Chat.Model (countedUserIds)
import Test.Hspec

modelTests :: Spec
modelTests =
  it "counts the active user and the users without a view password" $ do
    let hidden = M.fromList [(1, False), (2, True), (3, False), (4, True)]
    countedUserIds (Just 2) hidden `shouldBe` [2, 1, 3]
    countedUserIds (Just 1) hidden `shouldBe` [1, 3]
    countedUserIds Nothing hidden `shouldBe` [1, 3]

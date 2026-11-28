module ListsSpec where

import Data.Either (isLeft)
import Rules.Lists (renderStars)
import Test.Hspec

spec :: Spec
spec =
  describe "renderStars" $ do
    it "renders a star per point" $ do
      renderStars (Just "1") `shouldBe` Right "★"
      renderStars (Just "3") `shouldBe` Right "★★★"
    it "renders nothing when stars is missing or zero" $ do
      renderStars Nothing `shouldBe` Right ""
      renderStars (Just "0") `shouldBe` Right ""
    it "explains invalid values" $
      renderStars (Just "4.5") `shouldBe` Left "got 4.5 for stars; can only be 0, 1, 2 or 3"
    it "rejects other invalid values" $
      mapM_ (\s -> (s, isLeft (renderStars (Just s))) `shouldBe` (s, True)) ["three", "-1", "4", ""]

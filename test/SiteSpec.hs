module SiteSpec where

import Site (miscRoutePath)
import Test.Hspec

spec :: Spec
spec =
  describe "miscRoutePath" $ do
    it "drops the misc directory and sets the html extension" $
      miscRoutePath "misc/aug21.md" `shouldBe` "aug21.html"
    it "keeps nested directories" $
      miscRoutePath "misc/sailing/san-juan.md" `shouldBe` "sailing/san-juan.html"
    it "replaces other extensions" $
      miscRoutePath "misc/notes.markdown" `shouldBe` "notes.html"

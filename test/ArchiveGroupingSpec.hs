module ArchiveGroupingSpec where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Models.ArchiveGrouping
import Test.Hspec

aug2021, jul2021, aug2020 :: ArchiveGrouping
aug2021 = ArchiveGrouping{year = "2021", month = "August"}
jul2021 = ArchiveGrouping{year = "2021", month = "July"}
aug2020 = ArchiveGrouping{year = "2020", month = "August"}

spec :: Spec
spec = do
  describe "groupingFor" $
    it "takes the year and month name from the date" $
      groupingFor (UTCTime (fromGregorian 2021 8 21) 0) `shouldBe` aug2021

  describe "displayArchiveGrouping" $
    it "shows the month then the year" $
      displayArchiveGrouping aug2021 `shouldBe` "August 2021"

  describe "groupByArchive" $ do
    it "returns no groups for no posts" $
      groupByArchive ([] :: [(ArchiveGrouping, Int)]) `shouldBe` []
    it "groups posts from the same month, keeping their order" $
      groupByArchive [(aug2021, 1 :: Int), (aug2021, 2)] `shouldBe` [(aug2021, [1, 2])]
    it "starts a new group at a month boundary" $
      groupByArchive [(aug2021, 1 :: Int), (jul2021, 2)] `shouldBe` [(aug2021, [1]), (jul2021, [2])]
    it "keeps the same month in different years apart" $
      groupByArchive [(aug2021, 1 :: Int), (aug2020, 2)] `shouldBe` [(aug2021, [1]), (aug2020, [2])]
    it "only groups neighbours, so posts must be sorted first" $
      groupByArchive [(aug2021, 1 :: Int), (jul2021, 2), (aug2021, 3)]
        `shouldBe` [(aug2021, [1]), (jul2021, [2]), (aug2021, [3])]

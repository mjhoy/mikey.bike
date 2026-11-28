module Models.ArchiveGrouping
  ( ArchiveGrouping (..)
  , groupPosts
  , groupByArchive
  , groupingFor
  , displayArchiveGrouping
  ) where

import qualified Data.List.NonEmpty as NE
import Data.Time.Clock (UTCTime)
import Data.Time.Format
  ( defaultTimeLocale
  , formatTime
  )
import Hakyll

data ArchiveGrouping = ArchiveGrouping
  { year :: String
  , month :: String
  }
  deriving (Eq, Show)

-- Adapted from https://biosphere.cc/software-engineering/hakyll-group-posts-by-year/
groupPosts :: (MonadMetadata m, MonadFail m) => [Item a] -> m [(ArchiveGrouping, [Item a])]
groupPosts posts = do
  dates <- mapM (getItemUTC defaultTimeLocale . itemIdentifier) posts
  pure (groupByArchive (zip (map groupingFor dates) posts))

groupByArchive :: [(ArchiveGrouping, a)] -> [(ArchiveGrouping, [a])]
groupByArchive postsWithGrouping = map collect $ NE.groupWith fst postsWithGrouping
 where
  collect postsInGroup = (fst (NE.head postsInGroup), map snd (NE.toList postsInGroup))

groupingFor :: UTCTime -> ArchiveGrouping
groupingFor utcTime =
  ArchiveGrouping
    { year = formatTime defaultTimeLocale "%Y" utcTime
    , month = formatTime defaultTimeLocale "%B" utcTime
    }

displayArchiveGrouping :: ArchiveGrouping -> String
displayArchiveGrouping grouping = month grouping ++ " " ++ year grouping

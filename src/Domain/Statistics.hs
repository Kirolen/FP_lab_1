module Domain.Statistics (PublicationStatistics (..), rankStatistics) where

import Data.Int (Int64)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Domain.Publication (PublicationType)

data PublicationStatistics = PublicationStatistics
  { statsPublicationId :: Int64
  , statsTitle :: Text
  , statsType :: PublicationType
  , totalViews :: Int64
  , uniqueReaders :: Int64
  , totalReviews :: Int64
  } deriving (Eq, Show)

-- Equal view counts have stable order, including publications with no activity.
rankStatistics :: [PublicationStatistics] -> [PublicationStatistics]
rankStatistics = sortOn (\stats -> (Down (totalViews stats), statsPublicationId stats))

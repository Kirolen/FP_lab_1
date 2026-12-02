{-# LANGUAGE OverloadedStrings #-}
module Repository.Statistics (getStatistics, popularPublications) where

import Data.Int (Int64)
import Database.MySQL.Base
import Database.Query
import Domain.Publication (parseType)
import Domain.Statistics

-- Aggregate each child table BEFORE joining: otherwise views x reviews would
-- multiply counts. LEFT JOIN keeps materials without any reader activity.
statisticsSql :: Query
statisticsSql =
  "SELECT p.id,p.title,p.publication_type,CAST(COALESCE(v.view_count,0) AS SIGNED),CAST(COALESCE(v.reader_count,0) AS SIGNED),CAST(COALESCE(r.review_count,0) AS SIGNED) FROM publications p LEFT JOIN (SELECT publication_id,COUNT(*) AS view_count,COUNT(DISTINCT reader_id) AS reader_count FROM publication_views GROUP BY publication_id) v ON v.publication_id=p.id LEFT JOIN (SELECT publication_id,COUNT(*) AS review_count FROM reviews GROUP BY publication_id) r ON r.publication_id=p.id WHERE (? IS NULL OR p.id=?) ORDER BY p.id"

getStatistics :: MySQLConn -> Int64 -> IO (Maybe PublicationStatistics)
getStatistics conn identifier = do
  result <- rows conn statisticsSql [MySQLInt64 identifier, MySQLInt64 identifier] >>= decodeRows decodeStatistics
  pure $ case result of [] -> Nothing; stats : _ -> Just stats

popularPublications :: MySQLConn -> IO [PublicationStatistics]
popularPublications conn = rankStatistics <$> (rows conn statisticsSql [MySQLNull, MySQLNull] >>= decodeRows decodeStatistics)

decodeStatistics :: [MySQLValue] -> Either String PublicationStatistics
decodeStatistics [identifier, name, kind, views, readers, reviews] =
  PublicationStatistics <$> expectId identifier <*> expectText name
    <*> (expectText kind >>= parseType) <*> expectId views <*> expectId readers <*> expectId reviews
decodeStatistics _ = Left "Unexpected statistics row."

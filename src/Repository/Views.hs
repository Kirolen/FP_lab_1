{-# LANGUAGE OverloadedStrings #-}
module Repository.Views (recordView) where

import Data.Int (Int64)
import Database.MySQL.Base
import Database.Query
import Domain.View

-- A repeat read is a new event. Unique readers are calculated in statistics.
recordView :: MySQLConn -> ViewInput -> IO Int64
recordView conn view = do
  requireValid view
  fromIntegral . okLastInsertID <$> run conn
    "INSERT INTO publication_views(publication_id,reader_id) VALUES (?,?)"
    [MySQLInt64 (viewPublicationId view), MySQLInt64 (viewReaderId view)]

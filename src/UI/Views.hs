{-# LANGUAGE OverloadedStrings #-}
module UI.Views (recordReading) where

import Database.MySQL.Base (MySQLConn)
import Domain.View
import Domain.Person (personId)
import Domain.Publication (publicationId)
import qualified Repository.Views as Views
import UI.Selection (withPublicationAndReader)
import UI.Publications (showDetails)

recordReading :: MySQLConn -> IO ()
recordReading conn = withPublicationAndReader conn $ \publication reader -> do
  _ <- Views.recordView conn (ViewInput (publicationId publication) (personId reader))
  putStrLn "View recorded. Repeated reads count as separate views."
  showDetails conn publication

{-# LANGUAGE OverloadedStrings #-}
module UI.Statistics (statisticsMenu) where

import Control.Monad (forM_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.MySQL.Base (MySQLConn)
import Domain.Publication (typeText)
import Domain.Statistics
import qualified Repository.Statistics as Statistics
import UI.Input

statisticsMenu :: MySQLConn -> IO ()
statisticsMenu conn = menu "STATISTICS"
  [ ("1", "All publications by popularity", do
      result <- Statistics.popularPublications conn
      if null result then putStrLn "No publications yet." else do
        putStrLn "Ordered by views (descending), then ID."
        forM_ result showStatistics)
  , ("2", "One publication", do
      identifier <- askId "Publication ID"
      Statistics.getStatistics conn identifier >>= maybe (putStrLn "Publication not found.") showStatistics)
  ]

showStatistics :: PublicationStatistics -> IO ()
showStatistics stats = do
  TIO.putStrLn (T.pack (show (statsPublicationId stats)) <> " | " <> typeText (statsType stats) <> " | " <> statsTitle stats)
  putStrLn ("Views: " ++ show (totalViews stats) ++ " | Unique readers: " ++ show (uniqueReaders stats)
    ++ " | Reviews: " ++ show (totalReviews stats))

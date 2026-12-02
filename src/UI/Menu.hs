{-# LANGUAGE OverloadedStrings #-}
module UI.Menu (mainMenu) where

import Database.MySQL.Base (MySQLConn)
import Domain.Person (PersonKind (..))
import UI.Input (menu)
import UI.People (peopleMenu)
import UI.Publications (publicationsMenu)
import UI.Reviews (reviewsMenu)
import UI.Statistics (statisticsMenu)
import UI.Views (recordReading)

mainMenu :: MySQLConn -> IO ()
mainMenu conn = do
  putStrLn "Type :cancel during a form to cancel without saving."
  menu "FACULTY NEWSPAPER"
    [ ("1", "Authors", peopleMenu conn AuthorKind)
    , ("2", "Readers", peopleMenu conn ReaderKind)
    , ("3", "Publications", publicationsMenu conn)
    , ("4", "Reviews", reviewsMenu conn)
    , ("5", "Record a reader's view", recordReading conn)
    , ("6", "Statistics", statisticsMenu conn)
    ]
  putStrLn "Goodbye."

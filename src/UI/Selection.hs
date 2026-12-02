{-# LANGUAGE OverloadedStrings #-}
module UI.Selection (withPublicationAndReader) where

import Database.MySQL.Base (MySQLConn)
import Domain.Person
import Domain.Publication
import qualified Repository.People as People
import qualified Repository.Publications as Publications
import UI.Input
import UI.People (displayPeople)
import UI.Publications (showSummaries)

-- Empty catalogues return to the menu instead of trapping users at an ID prompt.
withPublicationAndReader :: MySQLConn -> (Publication -> Person -> IO ()) -> IO ()
withPublicationAndReader conn action = do
  publications <- Publications.searchPublications conn "" Nothing Nothing
  readers <- People.listPeople conn ReaderKind
  if null publications then putStrLn "Add a publication first. No publications are available."
  else if null readers then putStrLn "Add a reader first. No readers are available."
  else do
    putStrLn "Available publications:"
    showSummaries publications
    publication <- askParsed "Publication ID" Nothing (select publicationId publications)
    putStrLn "Available readers:"
    displayPeople readers
    reader <- askParsed "Reader ID" Nothing (select personId readers)
    action publication reader
  where
    select key values input = do
      identifier <- parseSelection (map key values) input
      case filter ((== identifier) . key) values of
        value : _ -> Right value
        [] -> Left "Choose an ID from the list."

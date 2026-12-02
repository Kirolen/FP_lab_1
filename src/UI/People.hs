{-# LANGUAGE OverloadedStrings #-}
module UI.People (peopleMenu, showPeople, displayPeople) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.MySQL.Base (MySQLConn)
import Domain.Person
import qualified Repository.People as People
import UI.Input

peopleMenu :: MySQLConn -> PersonKind -> IO ()
peopleMenu conn kind = menu (if kind == AuthorKind then "AUTHORS" else "READERS")
  [ ("1", "List", showPeople conn kind)
  , ("2", "Add", do
      person <- personForm conn kind Nothing
      identifier <- People.addPerson conn kind person
      putStrLn ("Created ID " ++ show identifier ++ "."))
  , ("3", "Edit", do
      identifier <- askId "ID to edit"
      existing <- People.getPerson conn kind identifier
      case existing of
        Nothing -> putStrLn "Record not found."
        Just person -> do
          putStrLn "Press Enter to keep the current value. Type :cancel to cancel."
          edited <- personForm conn kind (Just person)
          success <- People.updatePerson conn kind identifier edited
          putStrLn (if success then "Saved." else "Record not found."))
  ]

personForm :: MySQLConn -> PersonKind -> Maybe Person -> IO PersonInput
personForm conn kind existing = PersonInput
  <$> askRequired "First name" 100 (firstName <$> old)
  <*> askRequired "Last name" 100 (lastName <$> old)
  <*> askChecked "Email" (email <$> old) checkEmail
  <*> askOptional extraLabel 200 (old >>= extraInfo)
  where
    old = personDetails <$> existing
    checkEmail value = case validateEmail value of
      Left message -> pure (Left message)
      Right () -> do
        available <- People.emailAvailable conn kind (personId <$> existing) value
        pure $ if available then Right value else Left "Email is already in use. Enter another email."
    extraLabel :: Text
    extraLabel = if kind == AuthorKind then "Department" else "Student group"

showPeople :: MySQLConn -> PersonKind -> IO ()
showPeople conn kind = do
  people <- People.listPeople conn kind
  displayPeople people

displayPeople :: [Person] -> IO ()
displayPeople people =
  if null people then putStrLn "No records." else mapM_ display people
  where
    display (Person identifier person) = TIO.putStrLn $
      T.pack (show identifier) <> " | " <> firstName person <> " " <> lastName person
      <> " | " <> email person <> " | " <> maybe "-" id (extraInfo person)

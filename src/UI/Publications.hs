{-# LANGUAGE OverloadedStrings #-}
module UI.Publications (publicationsMenu, showDetails, showSummaries) where

import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.MySQL.Base (MySQLConn)
import Domain.Person
import Domain.Publication
import qualified Repository.People as People
import qualified Repository.Publications as Publications
import UI.Input
import UI.People (displayPeople)

publicationsMenu :: MySQLConn -> IO ()
publicationsMenu conn = menu "PUBLICATIONS"
  [ ("1", "List", Publications.searchPublications conn "" Nothing Nothing >>= showSummaries)
  , ("2", "View details", do
      identifier <- askId "Publication ID"
      Publications.getPublication conn identifier >>= maybe (putStrLn "Publication not found.") (showDetails conn))
  , ("3", "Add", do
      authors <- People.listPeople conn AuthorKind
      if null authors then putStrLn "Add an author before creating a publication." else do
        publication <- publicationForm authors Nothing
        identifier <- Publications.addPublication conn publication
        putStrLn ("Created publication ID " ++ show identifier ++ "."))
  , ("4", "Edit", do
      identifier <- askId "Publication ID"
      old <- Publications.getPublication conn identifier
      case old of
        Nothing -> putStrLn "Publication not found."
        Just publication -> do
          showDetails conn publication
          putStrLn "Press Enter to keep a value. Type :cancel to cancel."
          authors <- People.listPeople conn AuthorKind
          changed <- publicationForm authors (Just (publicationDetails publication))
          success <- Publications.updatePublication conn identifier changed
          putStrLn (if success then "Saved." else "Publication not found."))
  , ("5", "Search", do
      phrase <- askText "Title contains (blank = all)" Nothing
      author <- askParsed "Author ID (blank = any)" Nothing (optional parseId)
      kind <- askParsed "Type: article/graphic (blank = any)" Nothing (optional parseType)
      Publications.searchPublications conn phrase author kind >>= showSummaries)
  ]

optional :: (Text -> Either String a) -> Text -> Either String (Maybe a)
optional parser value = if T.null value then Right Nothing else Just <$> parser value

publicationForm :: [Person] -> Maybe PublicationInput -> IO PublicationInput
publicationForm available old = do
  name <- askRequired "Title" 255 (title <$> old)
  summary <- askRequired "Annotation" 16000 (annotation <$> old)
  kind <- askParsed "Type (article/graphic)" (typeText . publicationType <$> old) parseType
  putStrLn "Available authors:"
  displayPeople available
  authors <- askParsed "Author IDs (comma-separated)"
    (T.intercalate "," . map (T.pack . show) . authorIds <$> old)
    (parseSelections (map personId available))
  files <- case old of
    Nothing -> fileForm
    Just existing -> do
      replace <- askYesNo "Replace the file list?" False
      if replace then fileForm else pure (publicationFiles existing)
  pure (PublicationInput name summary kind authors files)

fileForm :: IO [FileInput]
fileForm = do
  putStrLn "File metadata (the file itself is not uploaded):"
  file <- FileInput <$> askRequired "File name" 255 Nothing
    <*> askRequired "Path or URL" 1000 Nothing
    <*> askRequired "MIME type (e.g. application/pdf)" 100 Nothing
  another <- askYesNo "Add another file?" False
  if another then (file :) <$> fileForm else pure [file]

showSummaries :: [Publication] -> IO ()
showSummaries [] = putStrLn "No publications found."
showSummaries publications = forM_ publications $ \publication -> do
  let details = publicationDetails publication
  TIO.putStrLn $ T.pack (show (publicationId publication)) <> " | "
    <> typeText (publicationType details) <> " | " <> title details

showDetails :: MySQLConn -> Publication -> IO ()
showDetails conn publication = do
  let details = publicationDetails publication
  showSummaries [publication]
  TIO.putStrLn ("Published (UTC): " <> publishedAt publication)
  TIO.putStrLn ("Annotation: " <> annotation details)
  putStrLn "Authors:"
  forM_ (authorIds details) $ \identifier -> do
    author <- People.getPerson conn AuthorKind identifier
    case author of
      Nothing -> putStrLn ("  " ++ show identifier ++ " (not found)")
      Just person -> TIO.putStrLn ("  " <> T.pack (show identifier) <> " | "
        <> firstName (personDetails person) <> " " <> lastName (personDetails person))
  putStrLn "Files:"
  forM_ (publicationFiles details) $ \file ->
    TIO.putStrLn ("  " <> fileName file <> " | " <> fileType file <> " | " <> fileLocation file)

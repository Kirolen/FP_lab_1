{-# LANGUAGE OverloadedStrings #-}
module UI.Reviews (reviewsMenu) where

import Control.Monad (forM_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.MySQL.Base (MySQLConn)
import Domain.Person
import Domain.Review
import qualified Repository.People as People
import qualified Repository.Publications as Publications
import qualified Repository.Reviews as Reviews
import UI.Input
import UI.Selection (withPublicationAndReader)
import Domain.Publication (publicationId)

reviewsMenu :: MySQLConn -> IO ()
reviewsMenu conn = menu "REVIEWS"
  [ ("1", "List for a publication", do
      publication <- askId "Publication ID"
      existing <- Publications.getPublication conn publication
      case existing of
        Nothing -> putStrLn "Publication not found."
        Just _ -> do
          reviews <- Reviews.listReviews conn publication
          if null reviews then putStrLn "No reviews yet." else forM_ reviews (showReview conn))
  , ("2", "Add", withPublicationAndReader conn $ \publication reader -> do
      content <- askRequired "Review text" 16000 Nothing
      identifier <- Reviews.addReview conn (ReviewInput (publicationId publication) (personId reader) content)
      putStrLn ("Created review ID " ++ show identifier ++ "."))
  , ("3", "Edit text", do
      identifier <- askId "Review ID"
      existing <- Reviews.getReview conn identifier
      case existing of
        Nothing -> putStrLn "Review not found."
        Just review -> do
          content <- askRequired "Review text (Enter keeps current value)" 16000 (Just (reviewText (reviewDetails review)))
          saved <- Reviews.updateReview conn identifier content
          putStrLn (if saved then "Saved." else "Review not found."))
  ]

showReview :: MySQLConn -> Review -> IO ()
showReview conn review = do
  let details = reviewDetails review
  reader <- People.getPerson conn ReaderKind (reviewReaderId details)
  let name = case reader of
        Nothing -> "Unknown reader"
        Just person -> firstName (personDetails person) <> " " <> lastName (personDetails person)
  TIO.putStrLn ("Review " <> T.pack (show (reviewId review)) <> " | " <> name
    <> " | " <> reviewCreatedAt review <> " UTC")
  TIO.putStrLn (reviewText details)

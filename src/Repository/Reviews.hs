{-# LANGUAGE OverloadedStrings #-}
module Repository.Reviews (addReview, getReview, listReviews, updateReview) where

import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import Database.MySQL.Base
import Database.Query
import Domain.Review
import Domain.Validation (requiredText)

addReview :: MySQLConn -> ReviewInput -> IO Int64
addReview conn review = do
  requireValid review
  fromIntegral . okLastInsertID <$> run conn
    "INSERT INTO reviews(publication_id,reader_id,review_text) VALUES (?,?,?)"
    [MySQLInt64 (reviewPublicationId review), MySQLInt64 (reviewReaderId review), textValue (reviewText review)]

getReview :: MySQLConn -> Int64 -> IO (Maybe Review)
getReview conn identifier = do
  reviews <- rows conn "SELECT id,publication_id,reader_id,review_text,CAST(created_at AS CHAR) FROM reviews WHERE id=?"
    [MySQLInt64 identifier] >>= decodeRows decodeReview
  pure $ case reviews of [] -> Nothing; review : _ -> Just review

listReviews :: MySQLConn -> Int64 -> IO [Review]
listReviews conn publication = rows conn
  "SELECT id,publication_id,reader_id,review_text,CAST(created_at AS CHAR) FROM reviews WHERE publication_id=? ORDER BY created_at,id"
  [MySQLInt64 publication] >>= decodeRows decodeReview

-- Editing changes only the text; authorship, publication and timestamp remain.
updateReview :: MySQLConn -> Int64 -> Text -> IO Bool
updateReview conn identifier content = do
  either (ioError . userError) pure (requiredText "Review text" 16000 content)
  withTransaction conn $ do
    existing <- rows conn "SELECT id FROM reviews WHERE id=? FOR UPDATE" [MySQLInt64 identifier]
    if null existing then pure False else do
      void $ run conn "UPDATE reviews SET review_text=? WHERE id=?" [textValue content, MySQLInt64 identifier]
      pure True

decodeReview :: [MySQLValue] -> Either String Review
decodeReview [identifier, publication, reader, content, created] =
  Review <$> expectId identifier
    <*> (ReviewInput <$> expectId publication <*> expectId reader <*> expectText content)
    <*> expectText created
decodeReview _ = Left "Unexpected review row."

{-# LANGUAGE OverloadedStrings #-}
module Repository.Publications (addPublication, updatePublication, getPublication, searchPublications) where

import Control.Monad (forM, forM_, void)
import Data.Int (Int64)
import Data.Text (Text)
import Database.MySQL.Base
import Database.Query
import Domain.Publication

saveChildren :: MySQLConn -> Int64 -> PublicationInput -> IO ()
saveChildren conn identifier publication = do
  forM_ (authorIds publication) $ \author -> void $
    run conn "INSERT INTO publication_authors(publication_id,author_id) VALUES (?,?)"
      [MySQLInt64 identifier, MySQLInt64 author]
  forM_ (publicationFiles publication) $ \file -> void $
    run conn "INSERT INTO publication_files(publication_id,file_name,file_location,file_type) VALUES (?,?,?,?)"
      [MySQLInt64 identifier, textValue (fileName file), textValue (fileLocation file), textValue (fileType file)]

baseValues :: PublicationInput -> [MySQLValue]
baseValues publication = map textValue [title publication, annotation publication, typeText (publicationType publication)]

addPublication :: MySQLConn -> PublicationInput -> IO Int64
addPublication conn publication = do
  requireValid publication
  withTransaction conn $ do
    result <- run conn "INSERT INTO publications(title,annotation,publication_type) VALUES (?,?,?)" (baseValues publication)
    let identifier = fromIntegral (okLastInsertID result)
    saveChildren conn identifier publication
    pure identifier

-- Replace child collections atomically, preserving the ID and publication date.
updatePublication :: MySQLConn -> Int64 -> PublicationInput -> IO Bool
updatePublication conn identifier publication = do
  requireValid publication
  withTransaction conn $ do
    existing <- rows conn "SELECT id FROM publications WHERE id=? FOR UPDATE" [MySQLInt64 identifier]
    if null existing then pure False else do
      void $ run conn "UPDATE publications SET title=?,annotation=?,publication_type=? WHERE id=?"
        (baseValues publication ++ [MySQLInt64 identifier])
      void $ run conn "DELETE FROM publication_authors WHERE publication_id=?" [MySQLInt64 identifier]
      void $ run conn "DELETE FROM publication_files WHERE publication_id=?" [MySQLInt64 identifier]
      saveChildren conn identifier publication
      pure True

getPublication :: MySQLConn -> Int64 -> IO (Maybe Publication)
getPublication conn identifier = do
  result <- rows conn "SELECT id,title,annotation,publication_type,CAST(published_at AS CHAR) FROM publications WHERE id=?" [MySQLInt64 identifier]
  case result of
    [] -> pure Nothing
    row : _ -> Just <$> hydrate conn row

-- LOCATE implements literal substring matching: % and _ remain ordinary text.
searchPublications :: MySQLConn -> Text -> Maybe Int64 -> Maybe PublicationType -> IO [Publication]
searchPublications conn phrase author kind = do
  result <- rows conn
    "SELECT p.id,p.title,p.annotation,p.publication_type,CAST(p.published_at AS CHAR) FROM publications p WHERE LOCATE(?,p.title)>0 AND (? IS NULL OR EXISTS (SELECT 1 FROM publication_authors pa WHERE pa.publication_id=p.id AND pa.author_id=?)) AND (? IS NULL OR p.publication_type=?) ORDER BY p.id"
    [textValue phrase, authorValue, authorValue, kindValue, kindValue]
  mapM (hydrate conn) result
  where
    authorValue = maybe MySQLNull MySQLInt64 author
    kindValue = maybe MySQLNull (textValue . typeText) kind

hydrate :: MySQLConn -> [MySQLValue] -> IO Publication
hydrate conn row = case row of
  [identifier, name, summary, kind, date] -> do
    (pid, nameText, summaryText, pubType, dateText) <- either (ioError . userError) pure $ do
      pid <- expectId identifier
      nameText <- expectText name
      summaryText <- expectText summary
      pubType <- expectText kind >>= parseType
      dateText <- expectText date
      pure (pid, nameText, summaryText, pubType, dateText)
    authors <- rows conn "SELECT author_id FROM publication_authors WHERE publication_id=? ORDER BY author_id" [MySQLInt64 pid]
      >>= decodeRows (\r -> case r of [a] -> expectId a; _ -> Left "Unexpected author link.")
    files <- rows conn "SELECT file_name,file_location,file_type FROM publication_files WHERE publication_id=? ORDER BY id" [MySQLInt64 pid]
    decodedFiles <- forM files $ \r -> either (ioError . userError) pure $ case r of
      [n,l,t] -> FileInput <$> expectText n <*> expectText l <*> expectText t
      _ -> Left "Unexpected file row."
    pure (Publication pid (PublicationInput nameText summaryText pubType authors decodedFiles) dateText)
  _ -> ioError (userError "Unexpected publication row.")

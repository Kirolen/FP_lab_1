{-# LANGUAGE OverloadedStrings #-}
module Repository.People (listPeople, getPerson, addPerson, updatePerson, emailAvailable) where

import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import Database.MySQL.Base
import Database.Query
import Domain.Person

selectSql :: PersonKind -> Query
selectSql AuthorKind = "SELECT id, first_name, last_name, email, department FROM authors"
selectSql ReaderKind = "SELECT id, first_name, last_name, email, student_group FROM readers"

appendSql :: Query -> Query -> Query
appendSql (Query a) (Query b) = Query (a <> b)

-- Compare using the same database collation as the UNIQUE constraint.
emailAvailable :: MySQLConn -> PersonKind -> Maybe Int64 -> Text -> IO Bool
emailAvailable conn kind current mail = null <$> rows conn
  (selectSql kind `appendSql` " WHERE email=? AND (? IS NULL OR id<>?)")
  [textValue mail, excluded, excluded]
  where excluded = maybe MySQLNull MySQLInt64 current

listPeople :: MySQLConn -> PersonKind -> IO [Person]
listPeople conn kind = rows conn (selectSql kind `appendSql` " ORDER BY id") [] >>= decodeRows decodePerson

getPerson :: MySQLConn -> PersonKind -> Int64 -> IO (Maybe Person)
getPerson conn kind identifier = do
  people <- rows conn (selectSql kind `appendSql` " WHERE id = ?") [MySQLInt64 identifier] >>= decodeRows decodePerson
  pure $ case people of [] -> Nothing; person : _ -> Just person

decodePerson :: [MySQLValue] -> Either String Person
decodePerson [identifier, first, lastN, mail, extra] =
  Person <$> expectId identifier <*> (PersonInput <$> expectText first <*> expectText lastN <*> expectText mail <*> expectOptional extra)
decodePerson _ = Left "Unexpected person row."

values :: PersonInput -> [MySQLValue]
values person = [textValue (firstName person), textValue (lastName person), textValue (email person), optionalValue (extraInfo person)]

addPerson :: MySQLConn -> PersonKind -> PersonInput -> IO Int64
addPerson conn kind person = do
  requireValid person
  fromIntegral . okLastInsertID <$> run conn sql (values person)
  where
    sql = case kind of
      AuthorKind -> "INSERT INTO authors(first_name,last_name,email,department) VALUES (?,?,?,?)"
      ReaderKind -> "INSERT INTO readers(first_name,last_name,email,student_group) VALUES (?,?,?,?)"

updatePerson :: MySQLConn -> PersonKind -> Int64 -> PersonInput -> IO Bool
updatePerson conn kind identifier person = do
  requireValid person
  withTransaction conn $ do
    existing <- rows conn (selectSql kind `appendSql` " WHERE id = ? FOR UPDATE") [MySQLInt64 identifier]
    if null existing then pure False else do
      void $ run conn sql (values person ++ [MySQLInt64 identifier])
      pure True
  where
    sql = case kind of
      AuthorKind -> "UPDATE authors SET first_name=?,last_name=?,email=?,department=? WHERE id=?"
      ReaderKind -> "UPDATE readers SET first_name=?,last_name=?,email=?,student_group=? WHERE id=?"

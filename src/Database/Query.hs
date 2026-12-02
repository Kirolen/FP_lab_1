{-# LANGUAGE OverloadedStrings #-}
module Database.Query (rows, run, textValue, optionalValue, decodeRows, expectId, expectText, expectOptional, requireValid) where

import Control.Exception (bracket)
import Data.Int (Int64)
import Data.Text (Text)
import Database.MySQL.Base
import Domain.Validation (Validatable (validate))
import qualified System.IO.Streams as Streams

-- Server-side parameters keep user input separate from SQL syntax.
rows :: MySQLConn -> Query -> [MySQLValue] -> IO [[MySQLValue]]
rows conn sql values = bracket (prepareStmt conn sql) (closeStmt conn) $ \statement -> do
  (_, stream) <- queryStmt conn statement values
  Streams.toList stream

run :: MySQLConn -> Query -> [MySQLValue] -> IO OK
run conn sql values = bracket (prepareStmt conn sql) (closeStmt conn) $ \statement ->
  executeStmt conn statement values

textValue :: Text -> MySQLValue
textValue = MySQLText

optionalValue :: Maybe Text -> MySQLValue
optionalValue = maybe MySQLNull MySQLText

decodeRows :: ([MySQLValue] -> Either String a) -> [[MySQLValue]] -> IO [a]
decodeRows decoder = either (ioError . userError) pure . traverse decoder

expectId :: MySQLValue -> Either String Int64
expectId (MySQLInt64 value) = Right value
expectId _ = Left "Unexpected database ID type."

expectText :: MySQLValue -> Either String Text
expectText (MySQLText value) = Right value
expectText _ = Left "Unexpected database text type."

expectOptional :: MySQLValue -> Either String (Maybe Text)
expectOptional MySQLNull = Right Nothing
expectOptional value = Just <$> expectText value

requireValid :: Validatable a => a -> IO ()
requireValid = either (ioError . userError) pure . validate

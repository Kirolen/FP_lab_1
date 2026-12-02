{-# LANGUAGE OverloadedStrings #-}
module Database.Schema (initializeSchema, seedDatabase, databaseStatus) where

import Control.Monad (forM_, void, unless)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Database.MySQL.Base
import Database.Query
import Paths_faculty_newspaper (getDataFileName)

-- Explicit separators in our checked-in SQL scripts, not a general SQL parser.
script :: MySQLConn -> FilePath -> IO ()
script conn name = do
  path <- getDataFileName name
  contents <- TIO.readFile path
  forM_ (T.splitOn "\n-- next\n" (T.replace "\r\n" "\n" contents)) $ \statement ->
    unless (T.null (T.strip statement)) $
      void $ execute_ conn (Query (BL.fromStrict (TE.encodeUtf8 statement)))

initializeSchema :: MySQLConn -> IO ()
initializeSchema conn = script conn "sql/schema.sql"

seedDatabase :: MySQLConn -> IO ()
seedDatabase conn = withTransaction conn $ do
  existing <- rows conn "SELECT id FROM authors UNION ALL SELECT id FROM readers UNION ALL SELECT id FROM publications LIMIT 1" []
  unless (null existing) $
    ioError (userError "Seed requires empty authors, readers and publications tables. Existing data was not changed.")
  script conn "sql/seed.sql"

databaseStatus :: MySQLConn -> IO ()
databaseStatus conn = do
  tables <- rows conn "SELECT table_name FROM information_schema.tables WHERE table_schema=DATABASE() ORDER BY table_name" []
  putStrLn "Connected to MySQL. Tables:"
  forM_ tables $ \row -> case row of
    [MySQLText name] -> TIO.putStrLn name
    _ -> ioError (userError "Unexpected table metadata.")

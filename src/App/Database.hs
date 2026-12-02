{-# LANGUAGE OverloadedStrings #-}
module App.Database (withDatabase) where

import App.Config (DatabaseConfig (..))
import Control.Exception (bracket)
import Control.Monad (void)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.MySQL.Base
  ( ConnectInfo (..)
  , MySQLConn
  , close
  , connect
  , defaultConnectInfo
  , execute_
  )

-- Release the connection on both normal completion and exceptions.
withDatabase :: DatabaseConfig -> (MySQLConn -> IO a) -> IO a
withDatabase config action = bracket (connect connectionInfo) close $ \conn -> do
  void $ execute_ conn "SET NAMES utf8mb4"
  void $ execute_ conn "SET time_zone = '+00:00'"
  action conn
  where
    connectionInfo = defaultConnectInfo
      { ciHost = databaseHost config
      , ciPort = fromIntegral (databasePort config)
      , ciUser = encode (databaseUser config)
      , ciPassword = encode (databasePassword config)
      , ciDatabase = encode (databaseName config)
      , ciCharset = 45
      }
    encode = TE.encodeUtf8 . T.pack

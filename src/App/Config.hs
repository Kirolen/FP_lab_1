module App.Config
  ( DatabaseConfig (..)
  , loadDatabaseConfig
  , parseDatabaseConfig
  ) where

import Configuration.Dotenv (defaultConfig, loadFile)
import Data.Char (isSpace)
import Data.Word (Word16)
import Domain.Validation (Validatable (..))
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

-- No Show instance: configuration contains a password.
data DatabaseConfig = DatabaseConfig
  { databaseHost :: String
  , databasePort :: Word16
  , databaseUser :: String
  , databasePassword :: String
  , databaseName :: String
  }

instance Validatable DatabaseConfig where
  validate config
    | blank (databaseHost config) = Left "DB_HOST must not be blank."
    | databasePort config == 0 = Left "DB_PORT must be between 1 and 65535."
    | blank (databaseUser config) = Left "DB_USER must not be blank."
    | null (databasePassword config) = Left "DB_PASSWORD must not be empty."
    | blank (databaseName config) = Left "DB_NAME must not be blank."
    | otherwise = Right ()
    where
      blank = all isSpace

loadDatabaseConfig :: IO (Either String DatabaseConfig)
loadDatabaseConfig = do
  _ <- loadFile defaultConfig
  values <- mapM readSetting ["DB_HOST", "DB_PORT", "DB_USER", "DB_PASSWORD", "DB_NAME"]
  pure (parseDatabaseConfig values)
  where
    readSetting key = do
      value <- lookupEnv key
      pure (key, value)

-- Parse before narrowing the port to Word16, so invalid values cannot wrap.
parseDatabaseConfig :: [(String, Maybe String)] -> Either String DatabaseConfig
parseDatabaseConfig values = do
  host <- required "DB_HOST"
  portText <- required "DB_PORT"
  port <- case readMaybe portText :: Maybe Integer of
    Just value | value >= 1 && value <= 65535 -> Right (fromInteger value)
    _ -> Left "DB_PORT must be an integer between 1 and 65535."
  user <- required "DB_USER"
  password <- required "DB_PASSWORD"
  name <- required "DB_NAME"
  let config = DatabaseConfig host port user password name
  validate config
  pure config
  where
    required key = case lookup key values of
      Just (Just value) -> Right value
      _ -> Left (key ++ " is required.")

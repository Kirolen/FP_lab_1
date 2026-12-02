module Main (main) where

import App.Config (DatabaseConfig (..), parseDatabaseConfig)
import Control.Monad (unless, forM_)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

type Settings = [(String, Maybe String)]

settings :: Settings
settings =
  [ ("DB_HOST", Just "127.0.0.1")
  , ("DB_PORT", Just "3306")
  , ("DB_USER", Just "faculty_app")
  , ("DB_PASSWORD", Just "test-secret")
  , ("DB_NAME", Just "faculty_newspaper")
  ]

set :: String -> Maybe String -> Settings
set key value = (key, value) : filter ((/= key) . fst) settings

assert :: String -> Bool -> IO ()
assert label condition = unless condition $ do
  putStrLn ("FAIL: " ++ label)
  exitFailure

rejects :: String -> Settings -> Bool
rejects key values = case parseDatabaseConfig values of
  Left message -> key `isInfixOf` message && not ("test-secret" `isInfixOf` message)
  Right _ -> False

main :: IO ()
main = do
  assert "valid configuration" $ case parseDatabaseConfig settings of
    Right config -> databasePort config == 3306
      && databaseName config == "faculty_newspaper"
      && databasePassword config == "test-secret"
    Left _ -> False
  forM_ ["DB_HOST", "DB_PORT", "DB_USER", "DB_PASSWORD", "DB_NAME"] $ \key ->
    assert ("missing " ++ key) (rejects key (set key Nothing))
  forM_ ["", "abc", "-1", "0", "65536", "999999999999999999999"] $ \port ->
    assert ("invalid port " ++ port) (rejects "DB_PORT" (set "DB_PORT" (Just port)))
  forM_ ["1", "65535"] $ \port ->
    assert ("port boundary " ++ port) $ case parseDatabaseConfig (set "DB_PORT" (Just port)) of
      Right _ -> True
      Left _ -> False
  forM_ ["DB_HOST", "DB_USER", "DB_NAME"] $ \key ->
    assert ("blank " ++ key) (rejects key (set key (Just "   ")))
  assert "empty password" (rejects "DB_PASSWORD" (set "DB_PASSWORD" (Just "")))
  assert "password is preserved" $ case parseDatabaseConfig (set "DB_PASSWORD" (Just " secret ")) of
    Right config -> databasePassword config == " secret "
    Left _ -> False
  putStrLn "All 19 configuration checks passed."

module Main (main) where

import App.Config (loadDatabaseConfig)
import App.Database (withDatabase)
import App.Error (runSafely)
import Control.Monad (unless)
import Database.Schema (databaseStatus, initializeSchema, seedDatabase)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr, stdin, stdout, hSetEncoding, utf8)
import UI.Menu (mainMenu)

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  success <- runSafely run
  unless success exitFailure

run :: IO ()
run = do
  args <- getArgs
  if args == ["--help"] then help else dispatch args

help :: IO ()
help = putStrLn $ unlines
  [ "Usage: faculty-newspaper [--init | --seed | --status | --help]"
  , "No arguments: open the interactive menu."
  , "--init: create missing tables without deleting existing data."
  , "--seed: load demo records; requires empty core tables."
  , "--status: list database tables."
  ]

dispatch :: [String] -> IO ()
dispatch args = do
  result <- loadDatabaseConfig
  case result of
    Left message -> do
      hPutStrLn stderr ("Configuration error: " ++ message)
      exitFailure
    Right config -> withDatabase config $ \conn -> case args of
      ["--init"] -> initializeSchema conn >> putStrLn "Schema ready (7 tables)."
      ["--seed"] -> seedDatabase conn >> putStrLn "Demo data added."
      [] -> mainMenu conn
      ["--status"] -> databaseStatus conn
      _ -> ioError (userError "Unknown arguments. Run with --help.")

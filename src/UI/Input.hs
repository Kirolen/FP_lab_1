{-# LANGUAGE OverloadedStrings #-}
module UI.Input
  ( prompt, askText, askRequired, askOptional, askParsed, askChecked, askId, askIds, askYesNo
  , parseId, parseIds, parseYesNo, parseSelection, parseSelections, menu
  ) where

import App.Error (runSafely)
import Control.Monad (void)
import Data.Int (Int64)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Domain.Validation (requiredText)
import System.Exit (exitSuccess)
import System.IO (hFlush, isEOF, stdout)
import Text.Read (readMaybe)

prompt :: Text -> IO Text
prompt label = do
  TIO.putStr (label <> ": ")
  hFlush stdout
  eof <- isEOF
  if eof then putStrLn "\nGoodbye." >> exitSuccess else do
    value <- T.strip <$> TIO.getLine
    if value == ":cancel" then ioError (userError "Operation cancelled.") else pure value

askText :: Text -> Maybe Text -> IO Text
askText label old = do
  value <- prompt (label <> maybe "" (\v -> " [" <> v <> "]") old)
  pure $ if T.null value then maybe value id old else value

askRequired :: Text -> Int -> Maybe Text -> IO Text
askRequired label limit old = askParsed label old $ \value ->
  requiredText (T.unpack label) limit value >> Right value

askOptional :: Text -> Int -> Maybe Text -> IO (Maybe Text)
askOptional label limit old = askParsed (label <> " (optional; '-' clears)") old $ \value ->
  if T.null value || value == "-" then Right Nothing
  else requiredText (T.unpack label) limit value >> Right (Just value)

askParsed :: Text -> Maybe Text -> (Text -> Either String a) -> IO a
askParsed label old parser = askChecked label old (pure . parser)

-- Retrying stays inside this field; values collected by the form are retained.
askChecked :: Text -> Maybe Text -> (Text -> IO (Either String a)) -> IO a
askChecked label old parser = do
  value <- askText label old
  result <- parser value
  case result of
    Left message -> putStrLn message >> askChecked label old parser
    Right parsed -> pure parsed

parseId :: Text -> Either String Int64
parseId value = case readMaybe (T.unpack (T.strip value)) :: Maybe Integer of
  Just identifier | identifier > 0 && identifier <= fromIntegral (maxBound :: Int64) -> Right (fromInteger identifier)
  _ -> Left "Enter a positive ID."

parseIds :: Text -> Either String [Int64]
parseIds value = do
  identifiers <- traverse parseId (T.splitOn "," value)
  if nub identifiers /= identifiers then Left "IDs must not repeat." else Right identifiers

parseSelection :: [Int64] -> Text -> Either String Int64
parseSelection available value = do
  identifier <- parseId value
  if identifier `elem` available then Right identifier else Left "Choose an ID from the list."

parseSelections :: [Int64] -> Text -> Either String [Int64]
parseSelections available value = do
  identifiers <- parseIds value
  if all (`elem` available) identifiers then Right identifiers else Left "Choose author IDs from the list."

askId :: Text -> IO Int64
askId label = askParsed label Nothing parseId

askIds :: Maybe [Int64] -> IO [Int64]
askIds old = askParsed "Author IDs (comma-separated)" (T.intercalate "," . map (T.pack . show) <$> old) parseIds

parseYesNo :: Bool -> Text -> Either String Bool
parseYesNo fallback value = case T.toLower (T.strip value) of
  "" -> Right fallback
  "y" -> Right True
  "yes" -> Right True
  "n" -> Right False
  "no" -> Right False
  _ -> Left "Enter y or n."

askYesNo :: Text -> Bool -> IO Bool
askYesNo label fallback = askParsed (label <> if fallback then " [Y/n]" else " [y/N]") Nothing (parseYesNo fallback)

menu :: Text -> [(Text, Text, IO ())] -> IO ()
menu heading choices = do
  TIO.putStrLn ("\n" <> heading)
  mapM_ (\(key,label,_) -> TIO.putStrLn (key <> ". " <> label)) choices
  putStrLn "0. Back / exit"
  choice <- prompt "Choice"
  if choice == "0" then pure () else do
    case [action | (key,_,action) <- choices, key == choice] of
      action : _ -> void (runSafely action)
      [] -> putStrLn "Unknown option."
    menu heading choices

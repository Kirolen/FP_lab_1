module Domain.Validation (Validatable (..), requiredText) where

import Data.Text (Text)
import qualified Data.Text as T

-- Shared validation interface; instances supply rules for each data type.
class Validatable a where
  validate :: a -> Either String ()

requiredText :: String -> Int -> Text -> Either String ()
requiredText label limit value
  | T.null (T.strip value) = Left (label ++ " must not be blank.")
  | T.length value > limit = Left (label ++ " is too long (maximum " ++ show limit ++ ").")
  | T.any (== '\0') value = Left (label ++ " must not contain NUL characters.")
  | otherwise = Right ()

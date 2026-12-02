{-# LANGUAGE OverloadedStrings #-}
module Domain.Person (PersonKind (..), PersonInput (..), Person (..), validateEmail) where

import Data.Char (isSpace)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Domain.Validation

data PersonKind = AuthorKind | ReaderKind deriving (Eq, Show)

data PersonInput = PersonInput
  { firstName :: Text
  , lastName :: Text
  , email :: Text
  , extraInfo :: Maybe Text
  } deriving (Eq, Show)

data Person = Person { personId :: Int64, personDetails :: PersonInput }
  deriving (Eq, Show)

instance Validatable PersonInput where
  validate person = do
    requiredText "First name" 100 (firstName person)
    requiredText "Last name" 100 (lastName person)
    validateEmail (email person)
    maybe (Right ()) (requiredText "Department or group" 200) (extraInfo person)

validateEmail :: Text -> Either String ()
validateEmail value = do
    requiredText "Email" 255 value
    case T.splitOn "@" value of
      [local, domain] | not (T.null local), not (T.null domain),
        not (T.any isSpace value) -> Right ()
      _ -> Left "Email must contain a local part and domain separated by @."

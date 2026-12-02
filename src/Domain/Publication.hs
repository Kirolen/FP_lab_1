{-# LANGUAGE OverloadedStrings #-}
module Domain.Publication
  ( PublicationType (..), typeText, parseType
  , FileInput (..), PublicationInput (..), Publication (..)
  ) where

import Data.Int (Int64)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Domain.Validation

data PublicationType = Article | Graphic deriving (Eq, Show)

typeText :: PublicationType -> Text
typeText Article = "article"
typeText Graphic = "graphic"

parseType :: Text -> Either String PublicationType
parseType value = case T.toLower (T.strip value) of
  "article" -> Right Article
  "graphic" -> Right Graphic
  _ -> Left "Type must be article or graphic."

data FileInput = FileInput
  { fileName :: Text, fileLocation :: Text, fileType :: Text }
  deriving (Eq, Show)

data PublicationInput = PublicationInput
  { title :: Text
  , annotation :: Text
  , publicationType :: PublicationType
  , authorIds :: [Int64]
  , publicationFiles :: [FileInput]
  } deriving (Eq, Show)

data Publication = Publication
  { publicationId :: Int64, publicationDetails :: PublicationInput, publishedAt :: Text }
  deriving (Eq, Show)

instance Validatable FileInput where
  validate file = do
    requiredText "File name" 255 (fileName file)
    requiredText "File location" 1000 (fileLocation file)
    requiredText "File type" 100 (fileType file)

instance Validatable PublicationInput where
  validate publication = do
    requiredText "Title" 255 (title publication)
    -- 16000 Unicode characters fit MySQL TEXT even at four UTF-8 bytes each.
    requiredText "Annotation" 16000 (annotation publication)
    if null (authorIds publication) || any (<= 0) (authorIds publication)
      then Left "At least one positive author ID is required." else Right ()
    if nub (authorIds publication) /= authorIds publication
      then Left "Author IDs must not repeat." else Right ()
    if null (publicationFiles publication)
      then Left "At least one file is required." else Right ()
    mapM_ validate (publicationFiles publication)

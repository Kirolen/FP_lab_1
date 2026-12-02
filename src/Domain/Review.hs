module Domain.Review (ReviewInput (..), Review (..)) where

import Data.Int (Int64)
import Data.Text (Text)
import Domain.Validation

data ReviewInput = ReviewInput
  { reviewPublicationId :: Int64
  , reviewReaderId :: Int64
  , reviewText :: Text
  } deriving (Eq, Show)

data Review = Review
  { reviewId :: Int64
  , reviewDetails :: ReviewInput
  , reviewCreatedAt :: Text
  } deriving (Eq, Show)

instance Validatable ReviewInput where
  validate review = do
    if reviewPublicationId review <= 0 then Left "Publication ID must be positive." else Right ()
    if reviewReaderId review <= 0 then Left "Reader ID must be positive." else Right ()
    requiredText "Review text" 16000 (reviewText review)

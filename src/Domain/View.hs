module Domain.View (ViewInput (..)) where

import Data.Int (Int64)
import Domain.Validation

data ViewInput = ViewInput
  { viewPublicationId :: Int64
  , viewReaderId :: Int64
  } deriving (Eq, Show)

instance Validatable ViewInput where
  validate view
    | viewPublicationId view <= 0 = Left "Publication ID must be positive."
    | viewReaderId view <= 0 = Left "Reader ID must be positive."
    | otherwise = Right ()

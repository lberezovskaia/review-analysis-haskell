module Types where

import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Time (Day)

data Review = Review
  { text :: T.Text,
    author :: T.Text,
    date :: Day,
    reviewProductId :: T.Text } deriving Show

data Product = Product
  { productId :: T.Text,
    description :: T.Text }

data Sentiment = Положительная | Отрицательная deriving (Show, Eq)

data Characteristic = Characteristic
  { word :: T.Text,
    polarity :: Sentiment,
    weight :: Double } deriving Show

newtype Dictionary = Dictionary (Map.Map T.Text Characteristic)

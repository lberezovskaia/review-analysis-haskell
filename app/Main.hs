module Main where

import Lib
import Data.Time
import qualified Data.Map as Map
import System.IO

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stdin utf8
  hSetEncoding stderr utf8

  today <- utctDay <$> getCurrentTime

  products <- loadProducts "data/products.txt"
  reviews  <- loadReviews "data/reviews.txt"
  dict     <- loadDict "data/dictionary.txt"

  let grouped = groupReviews reviews
  result <- generateAllReportsSorted today dict products grouped

  writeFileUtf8 "output/output.txt" result
  putStrLn "The result was successfully written to a file output.txt"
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

  productsE <- loadProducts "data/products.txt"
  reviewsE <- loadReviews "data/reviews.txt"
  dictE <- loadDict "data/dictionary.txt"

  case (productsE, reviewsE, dictE) of
    (Right products, Right reviews, Right dict) -> do
      let grouped = groupReviews reviews
      result <- generateAllReportsSorted today dict products grouped
      writeFileUtf8 "output/project-output.txt" result
      putStrLn "The result was successfully written to output/project-output.txt"

    (Left err, _, _) -> putStrLn ("Products error: " ++ err)
    (_, Left err, _) -> putStrLn ("Reviews error: " ++ err)
    (_, _, Left err) -> putStrLn ("Dictionary error: " ++ err)

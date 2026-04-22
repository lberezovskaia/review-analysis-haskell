{-# LANGUAGE OverloadedStrings #-}

module IOUtils
  ( readUtf8File,
    writeFileUtf8,
    loadProducts,
    loadReviews,
    loadDict
  ) where

import Types
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Map.Strict as Map
import Data.Time (defaultTimeLocale, parseTimeM)
import Data.Maybe (mapMaybe)
import System.IO (IO, FilePath, utf8, hSetEncoding, hPutStr, openFile, IOMode(WriteMode, ReadMode), hClose)

readUtf8File :: FilePath -> IO T.Text
readUtf8File fp = do
  h <- openFile fp ReadMode
  hSetEncoding h utf8
  TIO.hGetContents h

writeFileUtf8 :: FilePath -> String -> IO ()
writeFileUtf8 fp content = do
  h <- openFile fp WriteMode
  hSetEncoding h utf8
  hPutStr h content
  hClose h

loadProducts :: FilePath -> IO (Either String [Product])
loadProducts fp = do
  content <- readUtf8File fp
  let parsed = map parseLine (filter (not . T.null . T.strip) (T.lines content))
  return $ sequence parsed
  where
    parseLine l =
      case T.splitOn "|" l of
        [a,b] -> Right $ Product (T.strip a) (T.strip b)
        _ -> Left "Invalid product format."

loadReviews :: FilePath -> IO (Either String [Review])
loadReviews fp = do
  content <- readUtf8File fp
  let ls = filter (not . T.null . T.strip) (T.lines content)
  let parsed = map parseLine ls
  return $ sequence parsed
  where
    parseLine l =
      case T.splitOn "|" l of
        [p,a,d,t] ->
          case parseTimeM True defaultTimeLocale "%Y-%m-%d" (T.unpack d) of
            Just day -> Right $ Review t a day p
            Nothing  -> Left "Invalid date format in reviews file."
        _ -> Left "Invalid review format."

loadDict :: FilePath -> IO (Either String Dictionary)
loadDict fp = do
  content <- readUtf8File fp
  let ls = filter (not . T.null . T.strip) (T.lines content)
  case traverse parseLine ls of
    Left err -> return (Left err)
    Right entries ->
      case findDuplicate entries of
        Just _ -> return (Left "Duplicate entry found in dictionary. Remove one of the repeated words.")
        Nothing ->
          return $ Right $ Dictionary (Map.fromList [(word e, e) | e <- entries])
  where
    parseLine :: T.Text -> Either String Characteristic
    parseLine l =
      case T.words l of
        [w, p, wg] ->
          case parsePolarity p of
            Left _ -> Left "Invalid polarity in dictionary."
            Right pol ->
              case reads (T.unpack wg) of
                [(val, "")] -> Right $ Characteristic w pol val
                _ -> Left "Invalid weight in dictionary."
        _ -> Left "Invalid dictionary format."

    parsePolarity :: T.Text -> Either String Sentiment
    parsePolarity p =
      case T.toLower p of
        "pos" -> Right Положительная
        "neg" -> Right Отрицательная
        _     -> Left "Invalid polarity"

    findDuplicate :: [Characteristic] -> Maybe T.Text
    findDuplicate entries =
      let wordsList = map word entries
          counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsList]
      in fst <$> safeHead [(w, c) | (w, c) <- Map.toList counts, c > 1]

    safeHead :: [a] -> Maybe a
    safeHead [] = Nothing
    safeHead (x:_) = Just x

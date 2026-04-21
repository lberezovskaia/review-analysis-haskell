{-# LANGUAGE OverloadedStrings #-}

module TextProcessing
  ( stopWords,
    clean,
    lemmatizeText,
    tokenize
  ) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import System.IO (hClose)
import System.Process (createProcess, proc, std_in, std_out, StdStream(..))

stopWords :: [T.Text]
stopWords = ["и","в","на","с","по","это","как","но","а","то","же","очень"]

clean :: T.Text -> T.Text
clean = T.filter (\c -> c `notElem` [',','.','!','?','\'', '-', '"', ':'])

lemmatizeText :: T.Text -> IO [T.Text]
lemmatizeText input = do
  (Just hin, Just hout, _, _) <-
    createProcess (proc "C:\\Users\\User\\AppData\\Local\\Programs\\Python\\Python39\\python.exe"
                   ["-X", "utf8", "python/lemmatize.py"])
      { std_in = CreatePipe, std_out = CreatePipe }

  BS.hPutStr hin (TE.encodeUtf8 input)
  BS.hPutStr hin (TE.encodeUtf8 "\n")
  hClose hin

  out <- BS.hGetContents hout
  let textOut = TE.decodeUtf8 out
  return $ T.words textOut

tokenize :: T.Text -> IO [T.Text]
tokenize txt = do
  let cleaned = T.toLower (clean txt)
  lemmas <- lemmatizeText cleaned
  return $ filter (`notElem` stopWords) lemmas

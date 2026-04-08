{-# LANGUAGE OverloadedStrings #-}

module Lib where

-- ===== ИМПОРТЫ =====

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map

import Data.Time (diffDays, defaultTimeLocale, parseTimeM, Day)
import Data.List (sortOn, group, sort, intercalate, maximumBy)
import Data.Ord (Down(..))
import Data.Maybe (mapMaybe)
import Data.Function (on)

import System.IO (IO, FilePath, utf8, hSetEncoding, hPutStr, openFile, IOMode(WriteMode, ReadMode), hClose)
import System.Process (createProcess, proc, std_in, std_out, StdStream(..))

import Text.Printf (printf)

-- ===== ТИПЫ ДАННЫХ =====

data Review = Review
  { text :: T.Text,
    author :: T.Text,
    date :: Day,
    reviewProductId :: T.Text
  } deriving Show

data Product = Product
  { productId :: T.Text,
    description :: T.Text
  }

data Sentiment = Positive | Negative deriving (Show, Eq)

data Characteristic = Characteristic
  { word :: T.Text,
    polarity :: Sentiment,
    weight :: Double
  } deriving Show

newtype Dictionary = Dictionary (Map.Map T.Text Characteristic)

-- ===== ЧТЕНИЕ ФАЙЛОВ =====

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

-- ===== ПАРСИНГ =====

loadProducts :: FilePath -> IO [Product]
loadProducts fp = do
  content <- readUtf8File fp
  mapM parseLine (filter (not . T.null) (T.lines content))
  where
    parseLine l =
      case T.splitOn "|" l of
        [a,b] -> return $ Product (T.strip a) (T.strip b)
        _     -> error ("Invalid product format: " ++ T.unpack l)

loadReviews :: FilePath -> IO [Review]
loadReviews fp = do
  content <- readUtf8File fp
  let ls = filter (not . T.null . T.strip) (T.lines content)
  mapM parseLine ls
  where
    parseLine l =
      case T.splitOn "|" l of
        [p,a,d,t] -> do
          day <- parseTimeM True defaultTimeLocale "%Y-%m-%d" (T.unpack d)
          return $ Review t a day p
        _ -> error ("Invalid review format: " ++ T.unpack l)

loadDict :: FilePath -> IO Dictionary
loadDict fp = do
  content <- readUtf8File fp
  let entries = mapMaybe parseLine (T.lines content)
  return $ Dictionary (Map.fromList [(word e, e) | e <- entries])
  where
    parseLine l
      | T.null (T.strip l) = Nothing
      | otherwise =
          case T.words l of
            (w:p:wg:_) ->
              let pol = case T.toLower p of
                          "pos" -> Positive
                          "neg" -> Negative
                          _     -> Positive
              in Just $ Characteristic w pol (read (T.unpack wg))
            _ -> Nothing

-- ===== ПРЕДОБРАБОТКА ТЕКСТА =====

stopWords :: [T.Text]
stopWords = ["и","в","на","с","по","это","как","но","а","то","же","очень"]

clean :: T.Text -> T.Text
clean = T.filter (\c -> c `notElem` [',','.','!','?','\'', '-', '"', ':'])

lemmatizeText :: T.Text -> IO [T.Text]
lemmatizeText input = do
  (Just hin, Just hout, _, _) <-
    createProcess (proc "C:\\Users\\User\\AppData\\Local\\Programs\\Python\\Python39\\python.exe" ["-X", "utf8", "python/lemmatize.py"])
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

-- ===== ПОДСЧЕТ РЕЙТИНГА =====

-- Правило 1: учет давности отзыва
dateWeight :: Integer -> Double
dateWeight d
  | d < 30   = 1.0
  | d < 180  = 0.8
  | d < 365  = 0.6
  | otherwise = 0.4

-- Правило 2: штраф за повтор слов
repeatPenalty :: [T.Text] -> Double
repeatPenalty tokens =
  let counts = Map.fromListWith (+) [(t, 1 :: Int) | t <- tokens]
      repeats = sum [fromIntegral (c - 2) | c <- Map.elems counts, c > 2]
  in 1 / (1 + repeats)

-- Правило 3: итоговая формула оценки отзыва
scoreReview :: Day -> Dictionary -> Review -> IO Double
scoreReview today (Dictionary dict) r = do
  let cleaned = T.toLower (clean (text r))
  lemmas <- lemmatizeText cleaned
  let filtered = filter (`notElem` stopWords) lemmas
      matched =
        [ weight e
        | w <- filtered
        , Just e <- [Map.lookup w dict]
        ]
      base =
        if null matched
        then 0
        else sum matched / fromIntegral (length matched)
      confidence = min 1.0 (fromIntegral (length matched) / 3)
      days = diffDays today (date r)
  let penalty = repeatPenalty filtered
  return $ base * confidence * dateWeight days * penalty

normalizeScore :: Double -> Double
normalizeScore s =
  let clamped = max (-1.0) (min 1.0 s)
  in (clamped + 1.0) / 2 * 5

calculateProductScore :: Day -> Dictionary -> [Review] -> IO Double
calculateProductScore today dict rs = do
  scores <- mapM (scoreReview today dict) rs
  return $
    if null scores then 0 else sum scores / fromIntegral (length scores)

-- ===== АНАЛИТИКА =====

groupReviews :: [Review] -> Map.Map T.Text [Review]
groupReviews rs =
  Map.fromListWith (++) [(reviewProductId r, [r]) | r <- rs]

topWords :: Dictionary -> Sentiment -> [Review] -> IO [T.Text]
topWords (Dictionary dict) pol rs = do
  allWords <- mapM (tokenize . text) rs
  let ws = concat allWords
  return $
    take 3
    . map fst
    . sortOn (Down . snd)
    . map (\g -> (head g, length g))
    . group
    . sort
    $ [ w
      | w <- ws
      , Just e <- [Map.lookup w dict]
      , polarity e == pol
      ]

tokensFromReview :: Review -> IO [T.Text]
tokensFromReview r = tokenize (text r)

bestReview :: Day -> Dictionary -> [Review] -> IO (Maybe Review)
bestReview today dict rs =
  if null rs then return Nothing
  else do
    scored <- mapM (\r -> do
        s <- scoreReview today dict r
        toks <- tokenize (text r)
        let lenBonus = fromIntegral (length toks) * 0.05
        return (r, s + lenBonus)
      ) rs

    let positive = filter (\(_,s) -> s > 0) scored
        candidates = if null positive then scored else positive

    return $ Just $
      fst $ maximumBy (compare `on` snd) candidates

-- ===== ФОРМИРОВАНИЕ ВЫВОД =====

formatProductReport :: Day -> Dictionary -> Product -> [Review] -> IO String
formatProductReport today dict p rs = do
  score <- calculateProductScore today dict rs
  best  <- bestReview today dict rs
  pos <- topWords dict Positive rs
  neg <- topWords dict Negative rs

  return $ unlines $
       [ "[" ++ T.unpack (description p) ++ "]"
       , "Рейтинг: " ++ printf "%.2f" (normalizeScore score)
       , "Плюсы: " ++ intercalate ", " (map T.unpack pos)
       , "Минусы: " ++ intercalate ", " (map T.unpack neg)
       ] ++
       case best of
         Nothing -> []
         Just r  -> ["Лучший отзыв: " ++ T.unpack (text r)]

generateAllReportsSorted
  :: Day -> Dictionary -> [Product] -> Map.Map T.Text [Review] -> IO String
generateAllReportsSorted today dict products grouped = do
  scored <- mapM (\p -> do
      let rs = Map.findWithDefault [] (productId p) grouped
      score <- calculateProductScore today dict rs
      return (p, rs, score)
    ) products

  let sorted = sortOn (\(_,_,s) -> Down s) scored

  reports <- mapM (\(p, rs, _) ->
      formatProductReport today dict p rs
    ) sorted

  return $ unlines reports

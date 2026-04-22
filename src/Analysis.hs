{-# LANGUAGE OverloadedStrings #-}

module Analysis
  ( dateWeight,
    repeatWords,
    wordScoresWithNegation,
    taggedWordsWithNegation,
    scoreReview,
    normalizeScore,
    calculateProductScore,
    groupReviews,
    topWords,
    bestReview,
    formatProductReport,
    generateAllReportsSorted
  ) where

import Types
import TextProcessing

import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Time (diffDays, Day)
import Data.List (sortOn, group, sort, intercalate, maximumBy)
import Data.Ord (Down(..))
import Data.Function (on)
import Text.Printf (printf)

dateWeight :: Integer -> Double
dateWeight d
  | d < 30    = 1.0
  | d < 180   = 0.8
  | d < 365   = 0.6
  | otherwise = 0.4

rawWords :: T.Text -> [T.Text]
rawWords =
  T.words . T.toLower . clean

repeatWords :: T.Text -> Double
repeatWords txt =
  let ws = rawWords txt
      consecutiveRepeats = length
        [ () | (a, b) <- zip ws (drop 1 ws), a == b ]
  in max 0.7 (1.0 - 0.15 * fromIntegral consecutiveRepeats)

wordScoresWithNegation :: Dictionary -> [T.Text] -> [Double]
wordScoresWithNegation (Dictionary dict) toks = go toks
  where
    go (neg:w:rest)
      | neg == "не" =
          case Map.lookup w dict of
            Just e  -> (- weight e) : go rest
            Nothing -> go rest
    go (w:rest) =
      case Map.lookup w dict of
        Just e  -> weight e : go rest
        Nothing -> go rest
    go [] = []

taggedWordsWithNegation :: Dictionary -> [T.Text] -> [(T.Text, Sentiment)]
taggedWordsWithNegation (Dictionary dict) toks = go toks
  where
    invert Положительная = Отрицательная
    invert Отрицательная = Положительная

    go (neg:w:rest)
      | neg == "не" =
          case Map.lookup w dict of
            Just e  -> (neg <> " " <> w, invert (polarity e)) : go rest
            Nothing -> go rest
    go (w:rest) =
      case Map.lookup w dict of
        Just e  -> (w, polarity e) : go rest
        Nothing -> go rest
    go [] = []

scoreReview :: Dictionary -> Review -> IO Double
scoreReview dict r = do
  filtered <- tokenize (text r)
  let matched = wordScoresWithNegation dict filtered
      base = if null matched then 0 else sum matched / fromIntegral (length matched)
      confidence = 0.5 + 0.5 * min 1.0 (fromIntegral (length matched) / 3.0)
      penalty = repeatWords (text r)
  return $ base * confidence * penalty

normalizeScore :: Double -> Double
normalizeScore s =
  let clamped = max (-0.8) (min 0.8 s)
  in (clamped + 0.8) / 1.6 * 5

calculateProductScore :: Day -> Dictionary -> [Review] -> IO Double
calculateProductScore today dict rs = do
  scored <- mapM (\r -> do
      s <- scoreReview dict r
      let w = dateWeight (diffDays today (date r))
      return (s, w)
    ) rs
  let weightedSum = sum [s * w | (s, w) <- scored] 
      totalWeight = sum [w | (_, w) <- scored]
  return $ if null rs || totalWeight == 0 then 0 else weightedSum / totalWeight

groupReviews :: [Review] -> Map.Map T.Text [Review]
groupReviews rs = Map.fromListWith (++) [(reviewProductId r, [r]) | r <- rs]

topWords :: Dictionary -> Sentiment -> [Review] -> IO [T.Text]
topWords dict pol rs = do
  allTokens <- mapM (tokenize . text) rs
  let taggedWords = concatMap (taggedWordsWithNegation dict) allTokens
  return $
    take 3
    . map fst
    . sortOn (Down . snd)
    . map (\g -> (head g, length g))
    . group
    . sort
    $ [ phrase
      | (phrase, actualPol) <- taggedWords
      , actualPol == pol
      ]

bestReview :: Day -> Dictionary -> [Review] -> IO (Maybe Review)
bestReview today dict rs =
  if null rs then return Nothing
  else do
    scored <- mapM (\r -> do
        s <- scoreReview dict r
        toks <- tokenize (text r)
        let lenBonus = fromIntegral (length toks) * 0.05
        return (r, s + lenBonus)
      ) rs
    let positive = filter (\(_,s) -> s > 0) scored
        candidates = if null positive then scored else positive
    return $ Just $ fst $ maximumBy (compare `on` snd) candidates

formatProductReport :: Day -> Dictionary -> Product -> [Review] -> IO String
formatProductReport today dict p rs = do
  score <- calculateProductScore today dict rs
  best <- bestReview today dict rs
  pos <- topWords dict Положительная rs
  neg <- topWords dict Отрицательная rs
  return $ unlines $
       [ "[" ++ T.unpack (description p) ++ "]",
         "Рейтинг: " ++ printf "%.2f" (normalizeScore score),
         "Плюсы: " ++ intercalate ", " (map T.unpack pos),
         "Минусы: " ++ intercalate ", " (map T.unpack neg)
       ] ++
       case best of
         Nothing -> []
         Just r  -> ["Лучший отзыв: " ++ T.unpack (text r)]

generateAllReportsSorted :: Day -> Dictionary -> [Product] -> Map.Map T.Text [Review] -> IO String
generateAllReportsSorted today dict products grouped = do
  scored <- mapM (\p -> do
      let rs = Map.findWithDefault [] (productId p) grouped
      score <- calculateProductScore today dict rs
      return (p, rs, score)
    ) products
  let sorted = sortOn (\(_,_,s) -> Down s) scored
  reports <- mapM (\(p, rs, _) -> formatProductReport today dict p rs) sorted
  return $ unlines reports

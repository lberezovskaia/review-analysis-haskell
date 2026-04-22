{-# LANGUAGE OverloadedStrings #-}

module Main where

import Lib
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Time (fromGregorian, diffDays)
import Text.Printf (printf)
import System.IO

section :: String -> String
section title = "=== " ++ title ++ " ===\n"

showTextList :: [T.Text] -> String
showTextList xs = "[" ++ go (map T.unpack xs) ++ "]"
  where
    go [] = ""
    go [x] = x
    go (x:rest) = x ++ ", " ++ go rest

showTagged :: [(T.Text, Sentiment)] -> String
showTagged xs = unlines [ "  " ++ T.unpack w ++ " -> " ++ show pol | (w, pol) <- xs]

testTextProcessing :: IO String
testTextProcessing = do
  let sample = "Не липкий и запах хороший!"
  lemmas <- lemmatizeText (T.toLower (clean sample))
  toks <- tokenize sample

  return $
    section "ТЕСТ 1: Предобработка текста"
    ++ "Исходный текст: " ++ T.unpack sample ++ "\n"
    ++ "После очистки: " ++ T.unpack (clean sample) ++ "\n"
    ++ "Леммы: " ++ showTextList lemmas ++ "\n"
    ++ "Токены: " ++ showTextList toks ++ "\n"

testNegation :: Dictionary -> IO String
testNegation dict = do
  let sample = "Не липкий, не приятный, не плохой, хороший"
  toks <- tokenize sample
  let scores = wordScoresWithNegation dict toks
      tagged = taggedWordsWithNegation dict toks

  return $
    section "ТЕСТ 2: Обработка отрицания"
    ++ "Входной текст: " ++ T.unpack sample ++ "\n"
    ++ "Токены: " ++ showTextList toks ++ "\n"
    ++ "Веса: " ++ show scores ++ "\n"
    ++ "Слова с тональностью:\n" ++ showTagged tagged

testRepeatPenalty :: IO String
testRepeatPenalty = do
  let badText = "Хороший хороший хороший товар"
      goodText = "Красивый фасон, красивый цвет"

  return $
    section "ТЕСТ 3: Штраф за повтор"
    ++ "Текст 1: " ++ T.unpack badText ++ "\n"
    ++ "Штраф: " ++ printf "%.2f" (repeatWords badText) ++ "\n"
    ++ "Текст 2: " ++ T.unpack goodText ++ "\n"
    ++ "Штраф: " ++ printf "%.2f" (repeatWords goodText) ++ "\n"

showMatchedWords :: [(T.Text, Double)] -> String
showMatchedWords xs =
  "[" ++ go xs ++ "]"
  where
    go [] = ""
    go [(w, s)] = "(" ++ T.unpack w ++ ", " ++ printf "%.2f" s ++ ")"
    go ((w, s):rest) =
      "(" ++ T.unpack w ++ ", " ++ printf "%.2f" s ++ "), " ++ go rest

testSingleReviewScore :: Dictionary -> IO String
testSingleReviewScore dict@(Dictionary dictMap) = do
  let review =
        Review
          { text = "Не липкий, приятный и хороший блеск",
            author = "TestUser",
            date = fromGregorian 2026 4 1,
            reviewProductId = "test"
          }

  toks <- tokenize (text review)
  let matchedScores = wordScoresWithNegation dict toks
      matchedWords = [ (w, weight e) | w <- toks, Just e <- [Map.lookup w dictMap]]
      base :: Double
      base =
        if null matchedScores
        then 0
        else sum matchedScores / fromIntegral (length matchedScores)
      confidence :: Double
      confidence =
        0.5 + 0.5 * min 1.0 (fromIntegral (length matchedScores) / 3.0)
      penalty = repeatWords (text review)
  finalScore <- scoreReview dict review

  return $
    section "ТЕСТ 4: Оценка одного отзыва"
    ++ "Текст отзыва: " ++ T.unpack (text review) ++ "\n"
    ++ "Токены: " ++ showTextList toks ++ "\n"
    ++ "Найденные слова: " ++ showMatchedWords matchedWords ++ "\n"
    ++ "Веса с учетом частицы 'не': " ++ show matchedScores ++ "\n"
    ++ "Базовая оценка: " ++ printf "%.2f" base ++ "\n"
    ++ "Коэффициент уверенности: " ++ printf "%.2f" confidence ++ "\n"
    ++ "Штраф: " ++ printf "%.2f" penalty ++ "\n"
    ++ "Итоговая оценка отзыва: " ++ printf "%.2f" finalScore ++ "\n"

testDateWeight :: IO String
testDateWeight = do
  let d1 = fromGregorian 2026 4 1
      d2 = fromGregorian 2025 12 1
      d3 = fromGregorian 2025 4 1
      today = fromGregorian 2026 4 21

  return $
    section "ТЕСТ 5: Вес по дате"
    ++ "Текущая дата: " ++ show today ++ "\n"
    ++ "Дата отзыва 1: " ++ show d1 ++ ", разница в днях = " ++ show (diffDays today d1) ++ "\n"
    ++ "Вес отзыва: " ++ printf "%.2f" (dateWeight (diffDays today d1)) ++ "\n"
    ++ "Дата отзыва 2: " ++ show d2 ++ ", разница в днях = " ++ show (diffDays today d2) ++ "\n"
    ++ "Вес отзыва: " ++ printf "%.2f" (dateWeight (diffDays today d2)) ++ "\n"
    ++ "Дата отзыва 3: " ++ show d3 ++ ", разница в днях = " ++ show (diffDays today d3) ++ "\n"
    ++ "Вес отзыва: " ++ printf "%.2f" (dateWeight (diffDays today d3)) ++ "\n"

testProductScore :: Dictionary -> IO String
testProductScore dict = do
  let reviews =
        [ Review "Очень хороший и удобный товар" "A" (fromGregorian 2026 4 1) "p_test",
          Review "Не удобный и слабый" "B" (fromGregorian 2026 4 2) "p_test",
          Review "Не плохой вариант" "C" (fromGregorian 2026 4 3) "p_test",
          Review "Хороший хороший хороший товар" "D" (fromGregorian 2026 4 4) "p_test"
        ]
      today = fromGregorian 2026 4 21
  rows <- mapM
    (\r -> do
        s <- scoreReview dict r
        let w = dateWeight (diffDays today (date r))
        return $
          "  " ++ T.unpack (author r)
          ++ ": рейтинг = " ++ printf "%.2f" s
          ++ ", вес по дате = " ++ printf "%.2f" w
          ++ ", текст = " ++ T.unpack (text r) ++ "\n"
    )
    reviews
  productScore <- calculateProductScore today dict reviews

  return $
    section "ТЕСТ 6: Итоговый рейтинг товара по нескольким отзывам"
    ++ "Отзывы по отдельности:\n"
    ++ concat rows
    ++ "Итоговый 'сырой' рейтинг: " ++ printf "%.2f" productScore ++ "\n"
    ++ "Нормализованный рейтинг: " ++ printf "%.2f" (normalizeScore productScore) ++ "\n"

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stdin utf8
  hSetEncoding stderr utf8
  dictE <- loadDict "data/dictionary.txt"
  case dictE of
    Left err ->
      putStrLn ("Dictionary error: " ++ err)

    Right dict -> do
      p1 <- testTextProcessing
      p2 <- testNegation dict
      p3 <- testRepeatPenalty
      p4 <- testSingleReviewScore dict
      p5 <- testDateWeight
      p6 <- testProductScore dict

      let result = p1 ++ "\n" ++ p2 ++ "\n" ++ p3 ++ "\n" ++ p4 ++ "\n" ++ p5 ++ "\n" ++ p6

      writeFileUtf8 "output/test-output.txt" result
      putStrLn "Test results were successfully written to output/test-output.txt"
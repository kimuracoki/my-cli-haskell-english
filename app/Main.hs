{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.IO (hSetBuffering, BufferMode(NoBuffering), stdout)
import System.Random (randomRIO)
import Data.Maybe (mapMaybe)

-- | 1行を (English, Japanese) にパース
parseLine :: T.Text -> Maybe (T.Text, T.Text)
parseLine line =
  case T.splitOn "\t" line of
    (_id1:eng:_id2:jpn:_) -> Just (eng, jpn)
    _                     -> Nothing

-- | TSVファイル全体を読み込んでリスト化
loadCorpus :: FilePath -> IO [(T.Text, T.Text)]
loadCorpus path = do
  content <- T.readFile path
  pure $ mapMaybe parseLine (T.lines content)

-- | ランダムで1問選ぶ
randomPair :: [(T.Text, T.Text)] -> IO (T.Text, T.Text)
randomPair pairs = do
  i <- randomRIO (0, length pairs - 1)
  pure (pairs !! i)

-- | メイン
main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  T.putStrLn "English Practice CLI"
  corpus <- loadCorpus "data/corpus.tsv"
  loop corpus

-- | ループ処理
loop :: [(T.Text, T.Text)] -> IO ()
loop corpus = do
  (_eng, jpn) <- randomPair corpus
  T.putStrLn $ "\nJapanese: " <> jpn
  T.putStr "Your English: "
  userAns <- T.getLine
  if T.strip userAns == ":q"
    then T.putStrLn "Goodbye."
    else do
      T.putStrLn "\nModel answer:"
      T.putStrLn _eng
      T.putStrLn "--------------------------------"
      loop corpus
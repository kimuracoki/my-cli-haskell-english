{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Main where

import qualified Data.Text as T
import qualified Data.Text.IO as T
import           System.IO (hSetBuffering, BufferMode(NoBuffering), stdout)
import           System.Random (randomRIO)
import           Data.Maybe (mapMaybe)
import           Data.Char (isAlpha, isPunctuation)
import qualified Data.Set as Set
import           GHC.Generics (Generic)

import qualified Data.Aeson as Aeson
import           Data.Aeson (FromJSON)
import qualified Data.Text.Encoding as TE
import           Network.HTTP.Simple
  ( httpLBS
  , parseRequest
  , setRequestMethod
  , setRequestHeader
  , setRequestBodyURLEncoded
  , getResponseStatusCode
  , getResponseBody
  )

--------------------------------------------------------------------------------
-- コーパス読み込み

-- 1行を (English, Japanese) にパース
parseLine :: T.Text -> Maybe (T.Text, T.Text)
parseLine line =
  case T.splitOn "\t" line of
    (_id1:eng:_id2:jpn:_) -> Just (eng, jpn)
    _                     -> Nothing

-- TSVファイル全体を読み込んでリスト化
loadCorpus :: FilePath -> IO [(T.Text, T.Text)]
loadCorpus path = do
  content <- T.readFile path
  pure $ mapMaybe parseLine (T.lines content)

-- ランダムで1問選ぶ
randomPair :: [(T.Text, T.Text)] -> IO (T.Text, T.Text)
randomPair pairs = do
  i <- randomRIO (0, length pairs - 1)
  pure (pairs !! i)

--------------------------------------------------------------------------------
-- 評価ロジック（完全一致／惜しい／違う）

-- 句読点・大文字小文字を無視して完全一致を見る
normalizeExact :: T.Text -> T.Text
normalizeExact =
  T.toLower
  . T.filter (not . isPunctuation)
  . T.strip

-- 単語トークン化（英字のみ、lowercase）
tokenize :: T.Text -> [T.Text]
tokenize =
  filter (not . T.null)
  . map clean
  . T.words
  where
    clean = T.toLower . T.filter (\c -> isAlpha c || c == '\'')

jaccardSimilarity :: [T.Text] -> [T.Text] -> Double
jaccardSimilarity xs ys
  | denom == 0 = 0
  | otherwise  = num / denom
  where
    sx    = Set.fromList xs
    sy    = Set.fromList ys
    inter = Set.size (Set.intersection sx sy)
    num   = fromIntegral inter * 2.0
    denom = fromIntegral (Set.size sx + Set.size sy)

evaluateAnswer :: T.Text -> T.Text -> T.Text
evaluateAnswer model user
  | normalizeExact model == normalizeExact user =
      "◎ 完全一致です。"
  | sim >= 0.8 =
      "○ かなり近い表現です。細部を見直してみてください。"
  | sim >= 0.5 =
      "△ 一部は合っていますが、表現がだいぶ異なります。"
  | otherwise =
      "× 意味や構造が大きく異なります。模範解答を参考にしてください。"
  where
    sim = jaccardSimilarity (tokenize model) (tokenize user)

--------------------------------------------------------------------------------
-- LanguageTool 文法チェック

newtype LTReplacement = LTReplacement { value :: T.Text }
  deriving (Show, Generic)

instance FromJSON LTReplacement

data LTMatch = LTMatch
  { message      :: T.Text
  , replacements :: [LTReplacement]
  } deriving (Show, Generic)

instance FromJSON LTMatch

newtype LTResponse = LTResponse { matches :: [LTMatch] }
  deriving (Show, Generic)

instance FromJSON LTResponse

checkGrammar :: T.Text -> IO [T.Text]
checkGrammar sentence = do
  req0 <- parseRequest "https://api.languagetool.org/v2/check"
  let body =
        [ ("text",     TE.encodeUtf8 sentence)
        , ("language", "en-US")
        ]
  let req =
        setRequestMethod "POST"
        $ setRequestHeader "Content-Type" ["application/x-www-form-urlencoded"]
        $ setRequestBodyURLEncoded body req0

  res <- httpLBS req
  let status = getResponseStatusCode res
      bodyL  = getResponseBody res

  if status /= 200
    then pure [ "LanguageTool HTTPエラー: " <> T.pack (show status) ]
    else case Aeson.eitherDecode bodyL of
      Left err ->
        pure [ "LanguageTool レスポンス解析エラー: " <> T.pack err ]
      Right (LTResponse ms) ->
        pure (formatMatches ms)

formatMatches :: [LTMatch] -> [T.Text]
formatMatches [] = ["文法上の問題は特に見つかりませんでした。"]
formatMatches ms = concatMap formatOne (zip [1 :: Int ..] ms)
  where
    formatOne (i, LTMatch msg reps) =
      let header = T.pack (show i) <> ". " <> msg
          sugg   = case reps of
                     (r:_) -> "   → Suggestion: " <> value r
                     []    -> ""
      in if T.null sugg then [header] else [header, sugg]

--------------------------------------------------------------------------------
-- メインループ

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  T.putStrLn "English Practice CLI (:q で終了)"
  corpus <- loadCorpus "data/corpus.tsv"
  loop corpus

loop :: [(T.Text, T.Text)] -> IO ()
loop corpus = do
  (eng, jpn) <- randomPair corpus
  T.putStrLn $ "\nJapanese: " <> jpn
  T.putStr   "Your English: "
  userAns <- T.getLine

  if T.strip userAns == ":q"
    then T.putStrLn "Goodbye."
    else do
      -- 模範解答表示
      T.putStrLn "\nModel answer:"
      T.putStrLn eng

      -- 完全一致 / 惜しい / 違う の評価
      T.putStrLn ""
      T.putStrLn $ "Result: " <> evaluateAnswer eng userAns

      -- 文法チェック
      T.putStrLn "\nGrammar check (LanguageTool):"
      msgs <- checkGrammar userAns
      mapM_ T.putStrLn msgs

      T.putStrLn "--------------------------------"
      loop corpus
-- |
-- Module      : Data.ModelName
-- Description : Parse AI model IDs and display names into parts you can compare
-- License     : MIT
--
-- Every lab names things a little differently. Anthropic used to write
-- @claude-3-5-sonnet@ and now writes @claude-sonnet-4-5@. OpenAI uses dots,
-- OpenRouter puts the vendor in front, Mistral and DeepSeek tack a date code
-- on the end. 'parse' reads all of those and gives back the same shape, so
-- @claude-3-5-sonnet-20241022@ and @Claude Sonnet 4.5@ both land in the
-- @claude-sonnet@ family.
--
-- >>> family (parse "anthropic/claude-sonnet-4-5")
-- "claude-sonnet"
-- >>> version (parse "claude-opus-4-1-20250805")
-- "4.1"
--
-- It's heuristic, not a registry. Most of the test cases are names listed at
-- <https://whizi.io/models/>, which is a handy place to see what's out there
-- right now.
module Data.ModelName
  ( Model (..)
  , parse
  , compareModels
  , latest
  ) where

import Data.Char (isAsciiLower, isDigit, isSpace, toLower)
import Data.List (dropWhileEnd, findIndex, intercalate, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Time.Calendar (Day, fromGregorianValid)

-- | A parsed model name. Fields that weren't in the name are empty.
data Model = Model
  { modelId  :: String     -- ^ the input, unchanged
  , vendor   :: String     -- ^ @"anthropic"@, @"openai"@, ... or @""@ if unknown
  , family   :: String     -- ^ name words joined with @-@, e.g. @"gemini-flash-lite"@
  , version  :: String     -- ^ @"4.5"@, @"4o"@, @"k2.7"@
  , size     :: String     -- ^ parameter count if given: @"70b"@, @"35b-a3b"@
  , date     :: Maybe Day  -- ^ only set for full dates like 20241022
  , snapshot :: String     -- ^ short date codes like @"0731"@ or @"2512"@
  , tags     :: [String]   -- ^ @"preview"@, @"latest"@, @"thinking"@, ...
  } deriving (Eq, Show)

tagWords :: [String]
tagWords = ["preview", "latest", "exp", "experimental", "instruct", "thinking", "beta", "free"]

-- | Split a model ID or display name into its parts. It never fails;
-- anything it doesn't recognise ends up in 'family'.
parse :: String -> Model
parse input = finish (go 0 start [])
  where
    s0 = map toLower (trim input)
    (beforeColon, colonTags) = case break (== ':') s0 of
      (a, ':' : rest) -> (a, filter (not . null) (splitOn ':' rest))
      (a, _)          -> (a, [])
    (prefix, name) = case lastIndex '/' beforeColon of
      Just i  -> (take i beforeColon, drop (i + 1) beforeColon)
      Nothing -> ("", beforeColon)
    toks = tokenize name
    n = length toks
    at i = toks !! i
    start = Model input "" "" "" "" Nothing "" colonTags

    finish (m, ws) = m { family = intercalate "-" ws, vendor = vendorFor prefix ws }

    go :: Int -> Model -> [String] -> (Model, [String])
    go i m ws
      | i >= n = (m, ws)
      | otherwise = step i (at i) m ws

    step i t m ws
      | i + 2 < n && isYear t && isDigits [2] (at (i + 1)) && isDigits [2] (at (i + 2)) =
          case toDay (t ++ at (i + 1) ++ at (i + 2)) of
            Just d  -> go (i + 3) m { date = Just d } ws
            Nothing -> go (i + 1) m { snapshot = t } ws
      | isDigits [8] t =
          case toDay t of
            Just d  -> go (i + 1) m { date = Just d } ws
            Nothing -> go (i + 1) m { snapshot = t } ws
      | isSize t =
          if i + 1 < n && isActive (at (i + 1))
            then go (i + 2) m { size = t ++ "-" ++ at (i + 1) } ws
            else go (i + 1) m { size = t } ws
      | t `elem` tagWords = go (i + 1) m { tags = tags m ++ [t] } ws
      | null (version m) && startsWithDigit t && not (isLongNumber t) =
          absorb i m { version = t } ws
      | null (version m) && i == 0 && not (null (splitGlued t)) =
          let v = splitGlued t
          in absorb i m { version = v } (ws ++ [take (length t - length v) t])
      | null (version m) && i > 0 && isLetterVersion t =
          let v = case t of
                    ('v' : rest) | startsWithDigit rest -> rest
                    _ -> t
          in absorb i m { version = v } ws
      | isLongNumber t = go (i + 1) m { snapshot = t } ws
      | not (null (version m)) && isDigits [1, 2] t =
          let sn = if null (snapshot m) then t else snapshot m ++ "-" ++ t
          in go (i + 1) m { snapshot = sn } ws
      | otherwise = go (i + 1) m (ws ++ [t])

    -- Joins dash-separated version parts, so claude-opus-4-1 reads as 4.1.
    absorb i m ws
      | i + 1 < n && isDigits [1, 2] (at (i + 1)) =
          absorb (i + 1) m { version = version m ++ "." ++ at (i + 1) } ws
      | otherwise = go (i + 1) m ws

-- | Order two models from the same family, oldest first.
--
-- Version wins, then the full date, then the short date code. Comparing
-- across families works but doesn't mean much: gpt-5 vs claude-sonnet-4.5
-- just compares 5 with 4.5.
compareModels :: Model -> Model -> Ordering
compareModels a b =
  natural (version a) (version b) <> compare (date a) (date b) <> natural (snapshot a) (snapshot b)

-- | The newest ID in the list whose family matches. Handy for picking a
-- default out of a provider's /models list.
latest :: String -> [String] -> Maybe String
latest fam = fmap modelId . foldl pick Nothing . filter ((== fam) . family) . map parse
  where
    pick Nothing m = Just m
    pick (Just best) m = Just (if compareModels m best == GT then m else best)

vendors :: Map.Map String String
vendors = Map.fromList
  [ ("aya", "cohere"), ("chatgpt", "openai"), ("claude", "anthropic")
  , ("codestral", "mistral"), ("codex", "openai"), ("command", "cohere")
  , ("deepseek", "deepseek"), ("devstral", "mistral"), ("ernie", "baidu")
  , ("gemini", "google"), ("gemma", "google"), ("glm", "zhipu"), ("gpt", "openai")
  , ("granite", "ibm"), ("grok", "xai"), ("hunyuan", "tencent"), ("hy", "tencent")
  , ("jamba", "ai21"), ("kimi", "moonshot"), ("ling", "inclusionai"), ("llama", "meta")
  , ("longcat", "meituan"), ("magistral", "mistral"), ("mercury", "inception")
  , ("mimo", "xiaomi"), ("minimax", "minimax"), ("ministral", "mistral")
  , ("mistral", "mistral"), ("mixtral", "mistral"), ("muse", "meta")
  , ("nemotron", "nvidia"), ("nova", "amazon"), ("o1", "openai"), ("o3", "openai")
  , ("o4", "openai"), ("phi", "microsoft"), ("pixtral", "mistral"), ("qwen", "alibaba")
  , ("qwq", "alibaba"), ("r1", "deepseek"), ("ring", "inclusionai"), ("seed", "bytedance")
  , ("solar", "upstage"), ("sonar", "perplexity"), ("step", "stepfun")
  ]

-- OpenRouter and friends put the vendor in front, spelled their own way.
prefixes :: Map.Map String String
prefixes = Map.fromList
  [ ("ibm-granite", "ibm"), ("meta-llama", "meta"), ("mistralai", "mistral")
  , ("moonshotai", "moonshot"), ("qwen", "alibaba"), ("x-ai", "xai"), ("z-ai", "zhipu")
  ]

vendorFor :: String -> [String] -> String
vendorFor prefix ws
  | not (null prefix) = Map.findWithDefault prefix prefix prefixes
  | (w : _) <- ws = Map.findWithDefault "" w vendors
  | otherwise = ""

-- Helpers

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, _ : rest) -> a : splitOn c rest
  (a, [])       -> [a]

lastIndex :: Char -> String -> Maybe Int
lastIndex c s = case [i | (i, x) <- zip [0 ..] s, x == c] of
  [] -> Nothing
  is -> Just (last is)

tokenize :: String -> [String]
tokenize = filter (not . null) . map (trimWith (`elem` ".,")) . fields
  where
    sep x = x `elem` "-_ ()"
    fields str = case dropWhile sep str of
      ""   -> []
      rest -> let (w, r) = break sep rest in w : fields r
    trimWith p = dropWhileEnd p . dropWhile p

isDigits :: [Int] -> String -> Bool
isDigits lengths t = not (null t) && all isDigit t && length t `elem` lengths

isYear :: String -> Bool
isYear t = isDigits [4] t && take 2 t == "20"

-- Three or more plain digits is a date code, not a version.
isLongNumber :: String -> Bool
isLongNumber = isDigits [3 .. 7]

startsWithDigit :: String -> Bool
startsWithDigit (c : _) = isDigit c
startsWithDigit _ = False

toDay :: String -> Maybe Day
toDay [y1, y2, y3, y4, m1, m2, d1, d2] =
  fromGregorianValid (read [y1, y2, y3, y4]) (read [m1, m2]) (read [d1, d2])
toDay _ = Nothing

-- Parameter counts: 8b, 70b, 2.4t, 135m.
isSize :: String -> Bool
isSize t = length t >= 2 && any (\u -> [u] `isSuffixOf` t) "bmt" && isNumber (dropLast t)

-- The active-parameter half of a MoE size, like a3b.
isActive :: String -> Bool
isActive ('a' : rest) = length rest >= 2 && "b" `isSuffixOf` rest && isNumber (dropLast rest)
isActive _ = False

dropLast :: [a] -> [a]
dropLast = reverse . drop 1 . reverse

isNumber :: String -> Bool
isNumber t =
  not (null t) && take 1 t /= "." && not ("." `isSuffixOf` t)
    && all (\c -> isDigit c || c == '.') t
    && length (filter (== '.') t) <= 1

-- The trailing version of a name like qwen3.5 or hy3. Single letters are
-- left alone so o3 and r1 stay names.
splitGlued :: String -> String
splitGlued t = case findIndex isDigit t of
  Just i | i >= 2, isVersionish (drop i t), all isAsciiLower (take i t) -> drop i t
  _ -> ""

-- v2.5, k2, m2, n2, mk1.
isLetterVersion :: String -> Bool
isLetterVersion t = case findIndex isDigit t of
  Just i | i >= 1, i <= 2 -> all isAsciiLower (take i t) && isVersionish (drop i t)
  _ -> False

isVersionish :: String -> Bool
isVersionish t = isNumber (filter (/= '.') t) && not ("." `isSuffixOf` t)

-- Strings with runs of digits compared as numbers, so "3.10" sorts after
-- "3.9" and "k3" after "k2.7".
natural :: String -> String -> Ordering
natural [] [] = EQ
natural [] _ = LT
natural _ [] = GT
natural a b =
  let (ca, ra) = chunk a
      (cb, rb) = chunk b
  in compareChunk ca cb <> natural ra rb

chunk :: String -> (String, String)
chunk s@(c : _) = span (\x -> isDigit x == isDigit c) s
chunk [] = ([], [])

compareChunk :: String -> String -> Ordering
compareChunk a b
  | startsWithDigit a && startsWithDigit b =
      let a' = trimZeros a
          b' = trimZeros b
      in compare (length a') (length b') <> compare a' b'
  | otherwise = compare a b

trimZeros :: String -> String
trimZeros ('0' : rest@(_ : _)) = trimZeros rest
trimZeros s = s

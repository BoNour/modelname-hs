module Main (main) where

import Control.Monad (unless, when)
import Data.List (sort)
import Data.ModelName
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Exit (exitFailure)

-- input, vendor, family, version, size, snapshot, date, tags
type Case = (String, String, String, String, String, String, String, [String])

cases :: [Case]
cases =
  -- API IDs
  [ ("claude-3-5-sonnet-20241022", "anthropic", "claude-sonnet", "3.5", "", "", "2024-10-22", [])
  , ("claude-sonnet-4-5", "anthropic", "claude-sonnet", "4.5", "", "", "", [])
  , ("claude-opus-4-1-20250805", "anthropic", "claude-opus", "4.1", "", "", "2025-08-05", [])
  , ("anthropic/claude-haiku-4.5", "anthropic", "claude-haiku", "4.5", "", "", "", [])
  , ("gpt-4o-2024-08-06", "openai", "gpt", "4o", "", "", "2024-08-06", [])
  , ("gpt-4.1-mini", "openai", "gpt-mini", "4.1", "", "", "", [])
  , ("gpt-4-0613", "openai", "gpt", "4", "", "0613", "", [])
  , ("chatgpt-4o-latest", "openai", "chatgpt", "4o", "", "", "", ["latest"])
  , ("o3-mini", "openai", "o3-mini", "", "", "", "", [])
  , ("gemini-2.0-flash-001", "google", "gemini-flash", "2.0", "", "001", "", [])
  , ("gemini-2.5-pro-exp-03-25", "google", "gemini-pro", "2.5", "", "03-25", "", ["exp"])
  , ("x-ai/grok-4", "xai", "grok", "4", "", "", "", [])
  , ("meta-llama/llama-3.3-70b-instruct:free", "meta", "llama", "3.3", "70b", "", "", ["free", "instruct"])
  , ("mistral-large-2411", "mistral", "mistral-large", "", "", "2411", "", [])
  , ("mistral-7b-instruct-v0.2", "mistral", "mistral", "0.2", "7b", "", "", ["instruct"])
  , ("deepseek/deepseek-v3.2", "deepseek", "deepseek", "3.2", "", "", "", [])
  , ("deepseek-chat-v3-1", "deepseek", "deepseek-chat", "3.1", "", "", "", [])
  , ("qwen/qwen3-235b-a22b", "alibaba", "qwen", "3", "235b-a22b", "", "", [])
  , ("moonshotai/kimi-k2", "moonshot", "kimi", "k2", "", "", "", [])
  , ("glm-4-6", "zhipu", "glm", "4.6", "", "", "", [])
  -- Display names, from https://whizi.io/models/
  , ("Claude Opus 4.8", "anthropic", "claude-opus", "4.8", "", "", "", [])
  , ("Claude Fable 5", "anthropic", "claude-fable", "5", "", "", "", [])
  , ("GPT-5.4 Nano", "openai", "gpt-nano", "5.4", "", "", "", [])
  , ("GPT-6.1 Sol", "openai", "gpt-sol", "6.1", "", "", "", [])
  , ("GPT Chat Latest", "openai", "gpt-chat", "", "", "", "", ["latest"])
  , ("Gemini 3.1 Pro Preview", "google", "gemini-pro", "3.1", "", "", "", ["preview"])
  , ("Gemini 3.5 Flash Lite", "google", "gemini-flash-lite", "3.5", "", "", "", [])
  , ("Grok Build 0.1", "xai", "grok-build", "0.1", "", "", "", [])
  , ("DeepSeek V4 Pro 0813", "deepseek", "deepseek-pro", "4", "", "0813", "", [])
  , ("DeepSeek V4.1 Flash", "deepseek", "deepseek-flash", "4.1", "", "", "", [])
  , ("R1", "deepseek", "r1", "", "", "", "", [])
  , ("Qwen3.5 Plus 2026-04-20", "alibaba", "qwen-plus", "3.5", "", "", "2026-04-20", [])
  , ("Qwen3.6 35B A3B", "alibaba", "qwen", "3.6", "35b-a3b", "", "", [])
  , ("Qwen3.8 2.4T A95B", "alibaba", "qwen", "3.8", "2.4t-a95b", "", "", [])
  , ("Qwen3 Coder Next", "alibaba", "qwen-coder-next", "3", "", "", "", [])
  , ("Kimi K2 0711", "moonshot", "kimi", "k2", "", "0711", "", [])
  , ("Kimi K2.7 Code", "moonshot", "kimi-code", "k2.7", "", "", "", [])
  , ("Kimi K2 Thinking", "moonshot", "kimi", "k2", "", "", "", ["thinking"])
  , ("MiniMax M3", "minimax", "minimax", "m3", "", "", "", [])
  , ("MiMo-V2.6-Pro-UltraSpeed", "xiaomi", "mimo-pro-ultraspeed", "2.6", "", "", "", [])
  , ("Mistral Large 3 2512", "mistral", "mistral-large", "3", "", "2512", "", [])
  , ("Codestral 2508", "mistral", "codestral", "", "", "2508", "", [])
  , ("Llama 3.3 70B Instruct", "meta", "llama", "3.3", "70b", "", "", ["instruct"])
  , ("Llama 4 Maverick", "meta", "llama-maverick", "4", "", "", "", [])
  , ("Granite 4.2 8B", "ibm", "granite", "4.2", "8b", "", "", [])
  , ("Nemotron 3 Ultra", "nvidia", "nemotron-ultra", "3", "", "", "", [])
  , ("Command A+", "cohere", "command-a+", "", "", "", "", [])
  , ("Hy4 preview", "tencent", "hy", "4", "", "", "", ["preview"])
  , ("Ring-2.6-1T", "inclusionai", "ring", "2.6", "1t", "", "", [])
  , ("KAT-Coder-Pro V2.5", "", "kat-coder-pro", "2.5", "", "", "", [])
  , ("Nova Pro 1.0", "amazon", "nova-pro", "1.0", "", "", "", [])
  , ("Phi 4", "microsoft", "phi", "4", "", "", "", [])
  , ("Solar Pro 4", "upstage", "solar-pro", "4", "", "", "", [])
  , ("Perceptron Mk1", "", "perceptron", "mk1", "", "", "", [])
  , ("Inkling Small", "", "inkling-small", "", "", "", "", [])
  ]

check :: Case -> [String]
check c@(input, v, f, ver, sz, sn, d, ts) =
  let m = parse input
      got = ( input, vendor m, family m, version m, size m, snapshot m
            , maybe "" (formatTime defaultTimeLocale "%Y-%m-%d") (date m), sort (tags m) )
  in [ "parse " ++ show input ++ "\n   got " ++ show got ++ "\n  want " ++ show c | got /= c' ]
  where c' = (input, v, f, ver, sz, sn, d, sort ts)

ordered :: [String]
ordered =
  [ older ++ " < " ++ newer
  | (older, newer) <-
      [ ("gemini-2.5-flash", "gemini-3.10-flash"), ("gemini-3.9-flash", "gemini-3.10-flash")
      , ("kimi-k2-0711", "kimi-k2.7-code"), ("kimi-k2-0905", "kimi-k3")
      , ("claude-opus-4-1-20250805", "claude-opus-4-1-20250901")
      , ("claude-3-5-sonnet-20240620", "claude-3-5-sonnet-20241022")
      , ("claude-3-5-sonnet-20241022", "Claude Sonnet 4.5")
      ]
  , compareModels (parse older) (parse newer) /= LT || compareModels (parse newer) (parse older) /= GT
  ]

others :: [String]
others = concat
  [ [ "gpt-5 and GPT-5 should compare equal" | compareModels (parse "gpt-5") (parse "GPT-5") /= EQ ]
  , [ "claude-3-5-sonnet and Claude Sonnet 4.5 should share a family"
    | family (parse "claude-3-5-sonnet-20241022") /= family (parse "Claude Sonnet 4.5") ]
  , [ "latest claude-sonnet: " ++ show got | let got = latest "claude-sonnet" ids, got /= Just "claude-sonnet-4-6" ]
  , [ "found a llama that isn't there" | latest "llama" ids /= Nothing ]
  ]
  where
    ids = [ "gpt-4o", "claude-sonnet-4-5", "claude-3-7-sonnet-20250219"
          , "claude-sonnet-4-6", "claude-opus-5", "gemini-2.5-flash" ]

main :: IO ()
main = do
  let failures = concatMap check cases ++ map ("want " ++) ordered ++ others
  mapM_ putStrLn failures
  unless (null failures) exitFailure
  when (null failures) $ putStrLn ("ok, " ++ show (length cases) ++ " names parsed")

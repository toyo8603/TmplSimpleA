
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Snippets (loop, jpLocale, jpTimeFormat, oneLineEntry, oneLineEntry', manyEntries,regexEx1) where

import Data.Time ( defaultTimeLocale, TimeLocale(wDays), formatTime, getZonedTime )
import System.Console.Haskeline
import System.Random ( randomRIO )
import Text.Regex.TDFA ( (=~) )
-- import qualified Data.Text as T
import Data.Text (unpack, Text)
import Control.Monad.Trans.State (StateT (runStateT), modify, get)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Text.Printf ( printf )
import Data.List (intercalate)
import Data.List.Extra (trim)

loop :: Int -> IO [(Int, Int)]
loop n = loop' [] n 1
  where
    loop' acc n m = do
      if n == 0
      then return acc
      else do
        rnd <- randomRIO (1,100::Int)
        loop' (acc ++ [(m, rnd)]) (n - 1) (m + 1)

jpLocale :: TimeLocale
jpLocale = defaultTimeLocale { wDays = [ ( e:"曜日", [e] ) | e <- "日月火水木金土" ] }

jpTimeFormat :: String
jpTimeFormat = "%Y年%m月%d日(%a) %p %I時%M分%S秒"

now :: IO String
now =  do
  formatTime jpLocale jpTimeFormat <$> getZonedTime

now' :: IO ()
now' = now >>= putStrLn

oneLineEntry' :: IO (Maybe String)
oneLineEntry' = runInputT defaultSettings $ getInputLineWithInitial ">> " ("本田", "昭子")

oneLineEntry :: IO ()
oneLineEntry = do
  let initState = 0:: Int
  (result, finalState) <- runStateT (runInputT defaultSettings oneLineEntrySpouse) initState
  printf "最終state: %d\n入力値: %s\n" (show result) finalState

oneLineEntrySpouse :: InputT (StateT Int IO) (Maybe String, Int)
oneLineEntrySpouse = do
  input <- getInputLine "入力>> "
  liftIO $ putStrLn $ show input ++  "\nファイルに書き込み中..."
  lift $ modify (+1)  -- StateT操作は lift で持ち上げる
  count <- lift get   -- これも lift が必要
  liftIO $ putStrLn $ "カウント: " ++ show count
  return (input, count)

manyEntries :: IO ()
manyEntries = do
  let initState = 0:: Int
  (result, finalState) <- runStateT (runInputT defaultSettings manyEntriesSpouse) initState
  printf "入力値: %s\n最終state:%d\n" (reformatStrings result) finalState

manyEntriesSpouse :: InputT (StateT Int IO) [String]
manyEntriesSpouse = loop [] 1 -- where 1 is the initial prompt number
  where
    loop :: [String]  -> Int -> InputT (StateT Int IO) [String]
    loop acc n = do
      ans <- getInputLine $ show n ++ ">> "
      case ans of
        Nothing -> do
          return acc
        Just "" -> return acc
        Just input -> do
          liftIO $ do
            putStrLn $ maybe "?" trim ans
            putStrLn "\nファイルに書き込み中..."
          lift $ modify (+1)
          st <- lift get
          liftIO $ putStrLn $ "状態: " ++ show st
          loop (acc ++ [input]) (n + 1)

regexEx1 :: IO ()
regexEx1 = do
  let source = "user mail adresses: honda=hdr1227@gmail.com yamada=yama9872@gmail.com" :: Text
      pattern = "[a-zA-Z0-9._-]+@[a-zA-Z0-9._-]+\\.[a-zA-Z]+" :: Text

  let matches = source =~ pattern :: [[Text]]
  mapM_ (putStrLn . unpack . head) matches
  print matches

reprintStrings :: [String] -> IO ()
reprintStrings sa = putStrLn $ "[\"" ++ intercalate "\",\"" sa ++ "\"]"

reformatStrings :: [String] -> String
reformatStrings sa = "[\"" ++ intercalate "\",\"" sa ++ "\"]"

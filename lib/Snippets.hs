module Snippets (loop, jpLocale, jpTimeFormat, oneLineEntry) where

import Data.Time ( defaultTimeLocale, TimeLocale(wDays) )
import System.Console.Haskeline
import System.Random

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

oneLineEntry :: IO (Maybe String)
oneLineEntry = runInputT defaultSettings $ getInputLineWithInitial ">> " ("本田", "昭子")



module Lib(jpLocale, jpTimeFormat, oneLineEntry) where

import Data.Time ( defaultTimeLocale, TimeLocale(wDays) )
import System.Console.Haskeline

jpLocale :: TimeLocale
jpLocale = defaultTimeLocale { wDays = [ ( e:"曜日", [e] ) | e <- "日月火水木金土" ] }

jpTimeFormat :: String
jpTimeFormat = "%Y年%m月%d日(%a) %p %I時%M分%S秒"

oneLineEntry :: IO (Maybe String)
oneLineEntry = runInputT defaultSettings $ getInputLineWithInitial ">> " ("本田", "昭子")


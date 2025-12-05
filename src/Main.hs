module Main (main) where

import Data.Time ( formatTime, getZonedTime )
import qualified Snippets as SS

main :: IO ()
main = do
  putStrLn "\n -- make world to create X11 world ... 🍺"
  getZonedTime >>= putStrLn . formatTime SS.jpLocale SS.jpTimeFormat
  line <- SS.oneLineEntry
  case line of
    Nothing -> putStrLn "No input received."
    Just input -> putStrLn $ "You entered: " ++ input


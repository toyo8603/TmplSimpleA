module Main (main) where

import qualified Snippets as SS
import qualified UseLiftIOex1 as UL
import qualified Ex1
main :: IO ()
main = do
  putStrLn "\n -- make world to create X11 world ... 🍺"
  line <- SS.oneLineEntry'
  case line of
    Nothing -> putStrLn "No input received."
    Just input -> putStrLn $ "You entered: " ++ input

  SS.regexEx1
  UL.main
  SS.manyEntries
  Ex1.ex1st
  Ex1.ex2nd

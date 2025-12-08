{-# LANGUAGE OverloadedStrings #-}

module HowToRegex( useRegex ) where

import Text.Regex.TDFA ( (=~), MatchText, getAllTextMatches )
import Data.Text (Text, unpack)
import Text.Printf ( printf )
import Data.Array ( elems )

useRegex :: IO ()
useRegex = do
  let source = "ID:123 Name:Bob ID:456 Name:Alice" :: Text
      pattern = "(ID:([0-9]+))" :: Text
  let matches2 = getAllTextMatches (source =~ pattern) :: [Text]
  printf "source  =>  %s\n" $ unpack source
  printf "pattern =>  %s\n" $ unpack pattern
  putStrLn "--------------------------"
  print matches2

  let matches = source =~ pattern :: [MatchText Text]
  print matches

  putStrLn "match text: start length"
  mapM_ (xyz . head . tail . elems) matches
    where
      xyz ss = do
         let (text, (begin, size)) = ss
         printf "%8s: %3d %3d\n" text begin size


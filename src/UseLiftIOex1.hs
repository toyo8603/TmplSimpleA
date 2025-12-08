module UseLiftIOex1 (main, toUTC) where

import Control.Monad.Trans.State ( get, modify, StateT(runStateT) ) 
import Control.Monad.Trans.Class (lift)
import System.Console.Haskeline
    ( defaultSettings, getInputLine, runInputT, InputT )
import Control.Monad.IO.Class (liftIO)
import Text.Printf (printf)
import Data.Time
import Data.List.Extra (trim)

example :: InputT (StateT Int IO) (Maybe String)
example = do
  input <- getInputLine "入力>> "
  liftIO $ putStrLn $ show input ++  "\nファイルに書き込み中..." 
  --  lift $ modify (+1)  
  lift $ modify (+1)  -- StateT操作は lift で持ち上げる
  count <- lift get   -- これも lift が必要
  liftIO $ putStrLn $ "カウント: " ++ show count
  return input

toUTC :: Integer -> Int -> Int -> DiffTime -> DiffTime -> DiffTime -> UTCTime
toUTC year month day hour min' secs = UTCTime {
      utctDay = fromGregorian year month day,
      utctDayTime = hour * 3600 + min' * 60 + secs
     }
       
data Emp = Emp {
    empName :: String,
    empId :: Int,
    empJoinDate :: UTCTime
  } deriving (Show) 
    
main :: IO ()
main = do
  let initState = 0:: Int
  (result, finalState) <- runStateT (runInputT defaultSettings example) initState
  printf "最終state: %d\n 入力結果: %s\n" finalState (maybe "?" trim result)
  


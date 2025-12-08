{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Ex1 (ex1st, ex2nd) where

import Data.IORef
import Text.Printf (printf)
import Control.Monad.Trans.State (StateT, runStateT, get, modify)
import Control.Monad.Trans.Class (lift)
import Control.Monad.IO.Class (liftIO)
import Control.Concurrent (threadDelay)

data Emp = Emp { 
    empName :: String, 
    empId :: Int,
    empRunSt :: RunState
  } deriving (Show)

data RunState = Running | Stopped deriving (Show, Eq)

ex1st :: IO ()
ex1st = do
  let e1 = Emp "Alice" 1 Running
  printf "e1::Emp initialized     as %s\n" (show e1)
  empRef <- newIORef e1
  
  modifyIORef empRef (\e -> e { empName = "Bob" }) >>
    readIORef empRef >>= \e -> 
      printf "e1::Emp updated empName as %s\n" (show e) 
  
  modifyIORef empRef (\e -> e { empId = empId e + 1 })
  readIORef empRef >>= \e -> 
    printf "e1::Emp updated empId   as %s\n" (show e) 
  
  modifyIORef empRef (\e -> e { empId = empId e + 1, empRunSt = Stopped })
  readIORef empRef >>= \e -> 
    printf "e1::Emp updated empId   as %s\n" (show e)

ex2nd :: IO ()
ex2nd = do
  let initState = Emp "Charlie" 100 Running
  (result, finalState) <- runStateT thinking initState
  printf "Final result: %s\nFinal state: %s\n" (show result) (show finalState)
  where
    thinking :: StateT Emp IO String
    thinking = do
      e <- get
      lift $ printf "Initial state: %s\n" (show e)
      modify (\e -> e { empId = empId e + 1 })
      liftIO $ putStrLn "Thinking...1 secs"
      lift $ threadDelay 1000000  -- 1秒待つ
      e' <- get
      lift $ printf "Updated empId: %s\n" (show e')
      modify (\emp -> emp { empRunSt = Stopped })
      e' <- get
      lift $ printf "Updated state: %s\n" (show e')
      return "Done"

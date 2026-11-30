module Main (main) where

import Runtime
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.IO

main :: IO ()
main = do
  -- Ensure written output is shown immediately
  hSetBuffering stdout NoBuffering
  args <- getArgs
  initialEnv <- case args of
    [] -> return newEnvironment
    (filename : _) -> do
      exists <- doesFileExist filename
      if exists then do
        contents <- readFile filename
        envAfter <- interpret newEnvironment contents
        return envAfter
      else do
        putStrLn $ "Error loading file: '" ++ filename ++ "' not found."
        return newEnvironment
  loop initialEnv

loop :: Environment -> IO ()
loop env = do
  putStr "> "
  input <- getLine
  if input == "quit" then
    putStrLn "Exiting interpreter."
  else do
    newEnv <- interpret env input
    loop newEnv

module Main (main) where
import System.IO (hFlush, stdout, isEOF)
import Control.Monad (unless)

replLoop :: IO ()
replLoop = do
  putStr "REPL> "
  hFlush stdout
  eof <- isEOF
  unless eof $ do
    input <- getLine
    unless (input == ":quit") $ do 
      putStrLn input
      replLoop

main :: IO ()
main = replLoop

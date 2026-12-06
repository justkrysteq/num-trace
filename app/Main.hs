module Main (main) where

import Control.Monad (unless)
import NumTrace.Audit
import NumTrace.Query
import NumTrace.Engine (analyzeNumber)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, isEOF, stdout)

replLoop :: Bool -> IO ()
replLoop traceOn = do
  putStr "num-trace> "
  hFlush stdout
  eof <- isEOF
  unless eof $ do
    line <- getLine
    case parseCommand line of
      Left err -> do
        putStrLn ("[ERROR] " ++ err)
        replLoop traceOn
      Right CmdQuit -> pure ()
      Right CmdHelp -> do
        putStrLn "HELPELPELPELEPL"
        replLoop traceOn
      Right (CmdTrace isOn) -> do
        putStrLn ("[INFO] Following Audit Monad: " ++ (if isOn then "ON" else "OFF"))
        replLoop isOn
      Right (CmdAnalyze num) -> do
        printAudited traceOn (analyzeNumber num) -- NOTE: This needs finished engine
        -- putStrLn $ show num
        replLoop traceOn
      Right (CmdQuery query) -> do
        printAudited traceOn (evalQuery query)
        replLoop traceOn
      Right (CmdPythagoreanTriple num) -> do
        printAudited traceOn (evalVariant (CmdPythagoreanTriple num))
        replLoop traceOn

printAudited :: (Reportable a) => Bool -> Audit a -> IO ()
printAudited traceOn action = do
  let (result, logs) = runAudit action
  if traceOn
    then mapM_ (putStrLn . ("[AUDIT] " ++)) logs
    else pure ()
  putStrLn ("Result: " ++ toReport result)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering -- turn on LineBuffering for stdout for prompt to always be on time
  replLoop False

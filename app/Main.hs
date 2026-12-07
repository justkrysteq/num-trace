module Main (main) where

import Control.Monad (unless)
import NumTrace.Audit
import NumTrace.Engine (analyzeNumber)
import NumTrace.Query
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, isEOF, stdout)

helpText :: String
helpText =
  unlines
    [ "NumTrace - Help Menu",
      "",
      "Available Commands:",
      "  <agg> <source> [RPN filter]   Run a query on a number stream",
      "  analyze <n>                   Display a complete divisor and factor profile for <n>",
      "  pythagorean <n>               Find the largest primitive Pythagorean triple with circumference <= <n>",
      "  :trace on | off               Enable or disable Audit monad tracing output",
      "  :help                         Display this help message",
      "  :quit                         Exit the REPL",
      "",
      "Stream Sources:",
      "  take <num> <stream>           Take the first <num> elements matching the filter",
      "  upto <limit> <stream>         Take elements from the stream up to <limit>",
      "",
      "Stream Kinds:",
      "  primes                        Stream of prime numbers",
      "  fib                           Stream of Fibonacci numbers",
      "  nat                           Stream of natural numbers (starting from 0)",
      "",
      "Aggregations:",
      "  list                          Return results as a list",
      "  count                         Return the total count of matching numbers",
      "  sum                           Return the sum of matching numbers",
      "  max                           Return the maximum matching number",
      "",
      "RPN (Reverse Polish Notation) Filter Predicates:",
      "  prime                         Check if a number is prime",
      "  balanced                      Check if a number has balanced digits (sum of halves are equal)",
      "  nonmono                       Check if a number has non-monotonic digits",
      "  palindrome <b>                Check if a number is a palindrome in base <b>",
      "  mod <divisor> <remainder>     Check if (number `mod` divisor == remainder)",
      "",
      "Logical Operators (RPN):",
      "  AND                           Conjunction of two expressions",
      "  OR                            Disjunction of two expressions",
      "  NOT                           Negation of an expression"
    ]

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
        putStrLn helpText
        replLoop traceOn
      Right (CmdTrace isOn) -> do
        putStrLn ("[INFO] Following Audit Monad: " ++ (if isOn then "ON" else "OFF"))
        replLoop isOn
      Right (CmdAnalyze num) -> do
        printAudited traceOn (analyzeNumber num)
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

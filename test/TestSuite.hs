module Test where

import NumTrace.Audit (Reportable (toReport), evalAudit, runAudit, tellAudit)
import NumTrace.Query
  ( Aggregation (..),
    Command (..),
    FilterExpr (..),
    Predicate (..),
    Query (..),
    QueryResult (..),
    StreamKind (..),
    StreamSource (..),
    compileFilter,
    evalQuery,
    parseCommand,
    parseRpn,
  )
import System.Exit (exitFailure)

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq label expected actual
  | expected == actual = putStrLn ("OK  " ++ label)
  | otherwise = do
      putStrLn ("FAIL " ++ label)
      putStrLn ("  Expected: " ++ show expected)
      putStrLn ("  Got:  " ++ show actual)
      exitFailure

main :: IO ()
main = do
  assertEq
    "tellAudit records messages in order"
    (1, ["a", "b"])
    (runAudit (tellAudit "a" >> tellAudit "b" >> pure (1 :: Int)))

  assertEq
    "evalAudit returns the value"
    42
    (evalAudit (tellAudit "x" >> pure (42 :: Int)))

  assertEq
    "pure records no messages"
    (1, [])
    (runAudit (pure (1 :: Int)))

  -- Functor law: fmap id v == v
  let v = tellAudit "v" >> pure (7 :: Int)
  assertEq
    "functor law: fmap id v == v"
    (runAudit v)
    (runAudit (fmap id v))

  -- Applicative law: pure id <*> v == v
  assertEq
    "applicative law: pure id <*> v == v"
    (runAudit v)
    (runAudit (pure id <*> v))

  -- Monad associativity law
  let m = tellAudit "m" >> pure (2 :: Int)
      f x = tellAudit ("f" ++ show x) >> pure (x + 3)
      g x = tellAudit ("g" ++ show x) >> pure (x * 2)

  assertEq
    "monad law: bind associativity"
    (runAudit ((m >>= f) >>= g))
    (runAudit (m >>= (\x -> f x >>= g)))

  -- RPN parser
  assertEq
    "parseRpn builds an AND tree"
    (Right (And (Pred (PIsPalindrome 10)) (Pred (PModEq 4 1))))
    (parseRpn ["palindrome", "10", "mod", "4", "1", "AND"] [])

  assertEq
    "parseRpn rejects too few operands"
    (Left "Incorrect RPN expression (not enough arguments for operator: AND)")
    (parseRpn ["AND"] [])

  assertEq
    "parseRpn rejects an unknown token"
    (Left "Unknown RPN token: nope")
    (parseRpn ["nope"] [])

  assertEq
    "parseRpn rejects a bad palindrome base"
    (Left "Invalid Integer: x")
    (parseRpn ["palindrome", "x"] [])

  -- Command parser
  assertEq
    "parseCommand: take without filter means AlwaysTrue"
    (Right (CmdQuery (Query AggList (StreamTake 5 KPrimes) AlwaysTrue)))
    (parseCommand "list take 5 primes")

  assertEq
    "parseCommand: complex RPN query"
    ( Right
        ( CmdQuery
            ( Query
                AggList
                (StreamTake 5 KPrimes)
                (And (Pred (PIsPalindrome 10)) (Pred (PModEq 4 1)))
            )
        )
    )
    (parseCommand "list take 5 primes palindrome 10 mod 4 1 AND")

  assertEq
    "parseCommand: analyze"
    (Right (CmdAnalyze 284))
    (parseCommand "analyze 284")

  assertEq
    "parseCommand: :trace on"
    (Right (CmdTrace True))
    (parseCommand ":trace on")

  assertEq
    "parseCommand rejects a negative take"
    (Left "Non-negative Int required, got: -1")
    (parseCommand "list take -1 primes")

  assertEq
    "parseCommand rejects an unknown aggregation"
    (Left "Unknown aggregation: bogus")
    (parseCommand "bogus take 5 primes")

  assertEq
    "parseCommand rejects an unknown stream"
    (Left "Unknown stream kind: squares")
    (parseCommand "list take 5 squares")

  -- Filter compiler
  let oddPrime = compileFilter (And (Pred PPrime) (Not (Pred (PModEq 2 0))))
  assertEq "compileFilter: 2 is not an odd prime" False (oddPrime 2)
  assertEq "compileFilter: 3 is an odd prime" True (oddPrime 3)
  assertEq "compileFilter: 9 is not prime" False (oddPrime 9)

  -- Lazy query evaluator
  assertEq
    "evalQuery: list take 5 primes palindrome 10 mod 4 1"
    (ResList [5, 101, 181, 313, 353])
    ( evalAudit
        ( evalQuery
            ( Query
                AggList
                (StreamTake 5 KPrimes)
                (And (Pred (PIsPalindrome 10)) (Pred (PModEq 4 1)))
            )
        )
    )

  assertEq
    "evalQuery: sum upto 100 fib mod 2 0"
    (ResSum 44)
    ( evalAudit
        (evalQuery (Query AggSum (StreamUpto 100 KFib) (Pred (PModEq 2 0))))
    )

  assertEq
    "evalQuery: count upto 30 nat prime"
    (ResCount 10)
    ( evalAudit
        (evalQuery (Query AggCount (StreamUpto 30 KNat) (Pred PPrime)))
    )

  assertEq
    "evalQuery: max upto 100 nat mod 7 0"
    (ResMax (Just 98))
    ( evalAudit
        (evalQuery (Query AggMax (StreamUpto 100 KNat) (Pred (PModEq 7 0))))
    )

  assertEq
    "evalQuery: empty max returns Nothing"
    (ResMax Nothing)
    ( evalAudit
        (evalQuery (Query AggMax (StreamUpto 5 KNat) (Pred (PModEq 7 6))))
    )

  assertEq
    "evalQuery records source and filter in the audit log"
    2
    ( length
        ( snd
            ( runAudit
                (evalQuery (Query AggCount (StreamTake 0 KPrimes) AlwaysTrue))
            )
        )
    )

  -- Reportable instance
  assertEq "toReport ResList" "[1,2,3]" (toReport (ResList [1, 2, 3]))
  assertEq "toReport ResCount" "10" (toReport (ResCount 10))
  assertEq "toReport ResMax Nothing" "nothing" (toReport (ResMax Nothing))

  putStrLn "All tests passed."

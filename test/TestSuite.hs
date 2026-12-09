module Main where

import NumTrace.Audit (Reportable (toReport), evalAudit, runAudit, tellAudit)
import NumTrace.Query (
    Aggregation (..),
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

import NumTrace.Engine (
    NumberClass (..),
    NumberProfile (..),
    aliquotSum,
    analyzeNumber,
    classifyNumber,
    divisors,
    fibonacci,
    isBalanced,
    isNonMonotonic,
    isPalindromeBase,
    isPrime,
    isqrt,
    primeFactors,
    primes,
    properDivisors,
    pythagoreanTriple,
    toDigitsBase,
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

    assertEq
        "parseRpn rejects palindrome base 0"
        (Left "Palindrome base must be at least 2, got: 0")
        (parseRpn ["palindrome", "0"] [])

    assertEq
        "parseRpn rejects palindrome base 1"
        (Left "Palindrome base must be at least 2, got: 1")
        (parseRpn ["palindrome", "1"] [])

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
        (Left "Non-negative Integer required, got: -1")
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

    assertEq
        "isqrt handles boundary values"
        [0, 1, 1, 3, 4, 4, 1000000]
        (map isqrt [0, 1, 2, 15, 16, 17, 1000000000000])

    assertEq
        "isqrt maps negative values to zero"
        0
        (isqrt (-1))

    -- 36 is 6 squared; 6 should appear only once
    assertEq
        "divisors are sorted and unique"
        ([1, 2, 4, 7, 14, 28], [1, 2, 3, 4, 6, 9, 12, 18, 36])
        (divisors 28, divisors 36)

    assertEq
        "non-positive values have no divisors"
        ([], [])
        (divisors 0, divisors (-6))

    assertEq
        "proper divisors and aliquot sum"
        ([1, 2, 4, 71, 142], 220)
        (properDivisors 284, aliquotSum 284)

    assertEq
        "number classification"
        (Perfect, Abundant, Deficient, Deficient)
        (classifyNumber 28, classifyNumber 12, classifyNumber 8, classifyNumber 1)

    assertEq
        "first ten primes"
        [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
        (take 10 primes)

    assertEq
        "primality checks"
        (False, False, True, True, False)
        (isPrime 0, isPrime 1, isPrime 2, isPrime 97, isPrime 91)

    assertEq
        "prime factorization handles composites and boundaries"
        ([(2, 2), (71, 1)], [], [], [])
        (primeFactors 284, primeFactors 1, primeFactors 0, primeFactors (-10))

    assertEq
        "palindrome checks in decimal and binary"
        (True, True, False)
        ( isPalindromeBase 10 585
        , isPalindromeBase 2 585
        , isPalindromeBase 2 10
        )

    assertEq
        "palindrome checks reject bases below 2"
        (False, False, [])
        (isPalindromeBase 0 10, isPalindromeBase 1 10, toDigitsBase 1 10)

    assertEq
        "analyzeNumber marks 284 as non-palindrome in base 10 and 2"
        (False, False)
        (let np = evalAudit (analyzeNumber 284) in (npPalBase10 np, npPalBase2 np))

    assertEq
        "fibonacci stream"
        [0, 1, 1, 2, 3]
        (take 5 fibonacci)

    -- Variant D: balanced digit checks
    assertEq
        "balanced digit checks"
        (True, True, False)
        (isBalanced 3737, isBalanced 1231222, isBalanced 1234)

    -- Variant D: non-monotonic digit checks
    assertEq
        "non-monotonic digit checks"
        (True, False, False)
        (isNonMonotonic 253, isNonMonotonic 123, isNonMonotonic 321)

    -- Variant D: pythagorean triples
    assertEq
        "pythagorean triples for various perimeters"
        (Just (3, 4, 5), Just (5, 12, 13), Just (9, 40, 41), Nothing, Nothing, Nothing)
        ( pythagoreanTriple 12
        , pythagoreanTriple 30
        , pythagoreanTriple 100
        , pythagoreanTriple 5
        , pythagoreanTriple 0
        , pythagoreanTriple (-1)
        )

    -- Variant D: RPN parser with balanced and non-monotonic predicates
    assertEq
        "parseRpn with variant D predicates"
        (Right (And (Pred PIsBalanced) (Pred PIsNonMonotonic)))
        (parseRpn ["balanced", "nonmono", "AND"] [])

    putStrLn "All tests passed."

module Test where

import NumTrace.Audit (Reportable (toReport), evalAudit, runAudit, tellAudit)
import NumTrace.Engine
  ( NumberClass (..),
    NumberProfile (..),
    aliquotSum,
    analyzeNumber,
    classifyNumber,
    divisors,
    fibonacci,
    isPalindromeBase,
    isPrime,
    isqrt,
    primeFactors,
    primes,
    properDivisors,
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

  let v = tellAudit "v" >> pure (7 :: Int)
  assertEq
    "functor law: fmap id v == v"
    (runAudit v)
    (runAudit (fmap id v))

  assertEq
    "applicative law: pure id <*> v == v"
    (runAudit v)
    (runAudit (pure id <*> v))

  let m = tellAudit "m" >> pure (2 :: Int)
      f x = tellAudit ("f" ++ show x) >> pure (x + 3)
      g x = tellAudit ("g" ++ show x) >> pure (x * 2)

  assertEq
    "monad law: bind associativity"
    (runAudit ((m >>= f) >>= g))
    (runAudit (m >>= (\x -> f x >>= g)))

  -- Argumenty assertEq to: nazwa testu, oczekiwany wynik, wynik funkcji.
  -- Duża liczba sprawdza, że isqrt działa bez konwersji do Double.
  assertEq
    "isqrt handles boundary values"
    [0, 1, 1, 3, 4, 4, 1000000]
    (map isqrt [0, 1, 2, 15, 16, 17, 1000000000000])

  assertEq
    "isqrt maps negative values to zero"
    0
    (isqrt (-1))

  -- 36 jest kwadratem; jego pierwiastek 6 powinien pojawić się tylko raz.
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
    (classifyNumber 28, classifyNumber 12, classifyNumber 8, classifyNumber 0)

  -- primes jest nieskończoną listą, więc take pobiera tylko pierwsze 10 elementów.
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

  -- Te dwie istniejące funkcje przyjmują najpierw bazę, potem liczbę.
  assertEq
    "digit conversion handles bases and boundaries"
    ([2, 5, 5], [0])
    (toDigitsBase 10 255, toDigitsBase 2 0)

  assertEq
    "palindrome checks in decimal and binary"
    (True, True, False)
    ( isPalindromeBase 10 585,
      isPalindromeBase 2 585,
      isPalindromeBase 2 10
    )

  assertEq
    "fibonacci stream"
    [0, 1, 1, 2, 3]
    (take 5 fibonacci)

  -- runAudit zwraca parę: obliczony profil oraz listę wpisów w logu.
  let (profile, profileLogs) = runAudit (analyzeNumber 284)
  assertEq
    "analyzeNumber profile"
    (NumberProfile 284 Deficient [(2, 2), (71, 1)] False False)
    profile
  assertEq
    "analyzeNumber records exactly two logs"
    [ "Klasyfikacja dzielnikowa: Deficient (s(284) = 220)",
      "Faktoryzacja: [(2,2),(71,1)]"
    ]
    profileLogs
  assertEq
    "NumberProfile report"
    "284 | Klasa: Deficient | Czynniki: [(2,2),(71,1)] | Palindrom(10/2): Nie/Nie"
    (toReport profile)

  putStrLn "All tests passed."

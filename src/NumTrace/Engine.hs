module NumTrace.Engine
  ( primes,
    isPrime,
    isPalindromeBase,
    isNonMonotonic,
    isBalanced,
    fibonacci,
    NumberClass (..),
    classifyNumber,
    primeFactors,
    toDigitsBase,
    NumberProfile (..),
    analyzeNumber,
    isqrt,
    divisors,
    properDivisors,
    pythagoreanTriple,
    aliquotSum,
  )
where

import Control.Monad (forM_)
import NumTrace.Audit (Audit, Reportable (toReport), tellAudit)

primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

isPrime :: Integer -> Bool
isPrime num
  | num < 2 = False
  | otherwise =
      let divisors' = takeWhile (\prime -> prime * prime <= num) primes -- gets all possible divisors, takeWhile expects a function passed as a check, so a lambda helper func is used here
       in all (\prime -> num `mod` prime /= 0) divisors' -- all (test) (list), if all tests pass for list returns true

fibonacci :: [Integer]
fibonacci = 0 : 1 : [a + b | (a, b) <- fibonacci `zip` (drop 1 fibonacci)] -- zips (fibonacci) with (fibonacci without the first value), ex. [0, 1, 1] zip [1, 1, 2] => (0, 1), (1, 1), (1, 2); then takes each pair, adds the numbers in it and appends to the list, one by one

-- checks if a number is a palindrome in a number system with a given base
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase base num =
  let digits = toDigitsBase base num
   in digits == reverse digits

-- returns a list of digits of a given number in a number system with a given base
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase base num
  | num < base = [num]
  | otherwise = toDigitsBase base (num `div` base) ++ [num `mod` base]

-- returns true if digits (base 10) on the left side (half) are equal to these on the right side, example: 3232 returns True, 1234 returns False
isBalanced :: Integer -> Bool
isBalanced num
  | num < 0 = False
  | otherwise =
      let digits = toDigitsBase 10 num
          halfLength = (length digits + 1) `div` 2
          digitsLeft = take halfLength digits
          digitsRight = drop (length digits - halfLength) digits
       in sum digitsLeft == sum digitsRight

-- returns true if the number's digits change "direction" at least once, where direction is one of "increasing" or "decreasing" example: 123 returns False, 132 returns True
isNonMonotonic :: Integer -> Bool
isNonMonotonic num
  | num < 0 = False
  | otherwise =
      let digits = toDigitsBase 10 num
          isNonDecreasing = and (zipWith (<=) digits (drop 1 digits))
          isNonIncreasing = and (zipWith (>=) digits (drop 1 digits))
       in not (isNonDecreasing || isNonIncreasing)

-- returns the positive integer square root of a given number
isqrt :: Integer -> Integer
isqrt num -- NOTE: This function needs more review and it is not working properly
  | num <= 0 = 0
  | otherwise =
      let execute = forM_ [0 .. num] $ \i ->
            if i * i > num
              then Left (i - 1)
              else Right ()
       in case execute of
            Left result -> result
            Right () -> num

divisors :: Integer -> [Integer]
divisors n = [x | x <- [1 .. n], n `mod` x == 0]

-- lists all divisors for a given number
properDivisors :: Integer -> [Integer]
properDivisors n = [x | x <- [1 .. n - 1], n `mod` x == 0]

aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

data NumberClass = Deficient | Perfect | Abundant
  deriving (Eq, Show)

classifyNumber :: Integer -> NumberClass
classifyNumber num
  | s < num = Deficient
  | s == num = Perfect
  | otherwise = Abundant
  where
    s = sum (properDivisors num)

-- NOTE: This and everything below needs review
primeFactors :: Integer -> [(Integer, Integer)]
primeFactors n
  | n <= 1 = []
  | otherwise = go n 2
  where
    go 1 _ = []
    go m d
      | m `mod` d == 0 = (d, ile) : go reszta (d + 1)
      | otherwise = go m (d + 1)
      where
        (ile, reszta) = dziel m d 0

    dziel :: Integer -> Integer -> Integer -> (Integer, Integer)
    dziel m d k
      | m `mod` d == 0 = dziel (m `div` d) d (k + 1)
      | otherwise = (k, m)

pythagoreanTriple :: Integer -> Maybe (Integer, Integer, Integer)
pythagoreanTriple circumference
  | circumference <= 0 = Nothing
  | otherwise =
      let maxM = isqrt (circumference `div` 2)
          candidates =
            [ (caseCircumference, (min a b, max a b, c))
            | m <- [2 .. maxM],
              k <- [1 .. m - 1],
              gcd m k == 1,
              odd (m - k),
              let a = m * m - k * k,
              let b = 2 * m * k,
              let c = m * m + k * k,
              let caseCircumference = a + b + c,
              caseCircumference <= circumference
            ]
          better bestSoFar next = if fst next > fst bestSoFar then next else bestSoFar
       in case candidates of
            [] -> Nothing
            (firstCandidate : restOfCandidates) ->
              Just (snd (foldl' better firstCandidate restOfCandidates))

data NumberProfile = NumberProfile
  { npValue :: Integer,
    npClass :: NumberClass,
    npPrimeFactors :: [(Integer, Integer)],
    npPalBase10 :: Bool,
    npPalBase2 :: Bool
  }
  deriving (Show, Eq)

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  let cls = classifyNumber n
      s = aliquotSum n
  tellAudit ("Divisor classification:" ++ show cls ++ " (s(" ++ show n ++ ") = " ++ show s ++ ")")
  let fs = primeFactors n
  tellAudit ("Factorization:" ++ show fs)
  pure
    NumberProfile
      { npValue = n,
        npClass = cls,
        npPrimeFactors = fs,
        npPalBase10 = isPalindromeBase n 10,
        npPalBase2 = isPalindromeBase n 2
      }

instance Reportable NumberProfile where
  toReport np =
    show (npValue np)
      ++ " | Class:"
      ++ show (npClass np)
      ++ " | Factors: "
      ++ show (npPrimeFactors np)
      ++ " | Palindrome(10/2): "
      ++ takNie (npPalBase10 np)
      ++ "/"
      ++ takNie (npPalBase2 np)
    where
      takNie True = "Yes"
      takNie False = "No"

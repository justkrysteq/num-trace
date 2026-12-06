module NumTrace.Engine
  ( primes,
    isPrime,
    isPalindromeBase,
    isNonMonotonic,
    isBalanced,
    fibonacci,
    NumberClass(..),
    classifyNumber,
    primeFactors,
    toDigitsBase,
    NumberProfile(..),
    analyzeNumber,
    isqrt,
    divisors,
    properDivisors,
    pythagoreanTriple,
    aliquotSum
  )
where

import Control.Monad (forM_)
import NumTrace.Audit (Audit, Reportable (toReport), tellAudit)

primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

isPrime :: Integer -> Bool
isPrime num
  | num < 2 = False
  | otherwise =  -- gets all possible divisors, takeWhile expects a function passed as a check, so a lambda helper func is used here
      let divisors' = takeWhile (\prime -> prime * prime <= num) primes -- all (test) (list), if all tests pass for list returns true
       in all (\prime -> num `mod` prime /= 0) divisors'

fibonacci :: [Integer]
fibonacci = 0 : 1 : [a + b | (a, b) <- fibonacci `zip` (drop 1 fibonacci)]  -- zips (fibonacci) with (fibonacci without the first value), ex. [0, 1, 1] zip [1, 1, 2] => (0, 1), (1, 1), (1, 2); then takes each pair, adds the numbers in it and appends to the list, one by one

-- checks if a number is a palindrome in a number system with a given base
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase base num =
  let digits = toDigitsBase base num
   in digits == reverse digits

isBalanced :: Integer -> Bool
isBalanced num
  | num < 0 = False
  | otherwise =
    let digits = toDigitsBase 10 num
        halfLength = (length digits + 1) `div` 2
        digitsLeft = take halfLength digits
        digitsRight = drop (length digits - halfLength) digits
    in sum digitsLeft == sum digitsRight

isNonMonotonic :: Integer -> Bool
isNonMonotonic num
  | num < 0 = False
  | otherwise = 
    let digits = toDigitsBase 10 num
        isNonDecreasing = and (zipWith (<=) digits (drop 1 digits))
        isNonIncreasing = and (zipWith (>=) digits (drop 1 digits))
    in not (isNonDecreasing || isNonIncreasing)

-- returns a list of digits of a given number in a number system with a given base
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase base num
  | num < base = [num]
  | otherwise = toDigitsBase base (num `div` base) ++ [num `mod` base]

isqrt :: Integer -> Integer
isqrt n 
  | n <= 0 = 0
  | otherwise = case execute of
            Left result -> result
            Right () -> n -- to głownie dla 0
  where
    execute = forM_ [0..n] $ \i ->
      if i*i > n
        then Left (i - 1)
        else Right ()

divisors :: Integer -> [Integer]
divisors n = [x | x <- [1..n], n `mod` x == 0]

properDivisors :: Integer -> [Integer]
properDivisors n = [x | x <- [1..n-1], n `mod` x == 0]

aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

data NumberClass = Deficient | Perfect | Abundant
  deriving (Eq, Show)

classifyNumber :: Integer -> NumberClass
classifyNumber n
  | s < n     = Deficient
  | s == n    = Perfect
  | otherwise = Abundant
  where
    s = sum (properDivisors n)

primeFactors :: Integer -> [(Integer, Integer)]
primeFactors n
  | n <= 1    = []
  | otherwise = go n 2
  where
    go 1 _ = []
    go m d
      | m `mod` d == 0 = (d, ile) : go reszta (d + 1)
      | otherwise      = go m (d + 1)
      where
        (ile, reszta) = dziel m d 0

    dziel :: Integer -> Integer -> Integer -> (Integer, Integer)
    dziel m d k
      | m `mod` d == 0 = dziel (m `div` d) d (k + 1)
      | otherwise      = (k, m)

pythagoreanTriple :: Integer -> Maybe (Integer, Integer, Integer)
pythagoreanTriple circumference
  | circumference <= 0 = Nothing
  | otherwise = 
    let maxM = isqrt (circumference `div` 2)
        candidates = 
          [(caseCircumference, (min a b, max a b, c))
          | m <- [2 .. maxM]
          , k <- [1 .. m-1]
          , gcd m k == 1
          , odd (m - k)
          , let a = m*m - k*k
          , let b = 2*m*k
          , let c = m*m + k*k
          , let caseCircumference = a+b+c
          , caseCircumference <= circumference
          ]
        better bestSoFar next = if fst next > fst bestSoFar then next else bestSoFar
    in case candidates of
      [] -> Nothing
      (firstCandidate:restOfCandidates) -> 
        Just (snd (foldl' better firstCandidate restOfCandidates))

data NumberProfile = NumberProfile
  { npValue        :: Integer
  , npClass        :: NumberClass
  , npPrimeFactors :: [(Integer, Integer)]
  , npPalBase10    :: Bool
  , npPalBase2     :: Bool
  } deriving (Show, Eq)

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  let cls = classifyNumber n
      s   = aliquotSum n
  tellAudit ("Klasyfikacja dzielnikowa: " ++ show cls ++ " (s(" ++ show n ++ ") = " ++ show s ++ ")")
  let fs = primeFactors n
  tellAudit ("Faktoryzacja: " ++ show fs)
  pure NumberProfile
    { npValue        = n
    , npClass        = cls
    , npPrimeFactors = fs
    , npPalBase10    = isPalindromeBase n 10
    , npPalBase2     = isPalindromeBase n 2
    }

instance Reportable NumberProfile where
  toReport np =
    show (npValue np)
      ++ " | Klasa: " ++ show (npClass np)
      ++ " | Czynniki: " ++ show (npPrimeFactors np)
      ++ " | Palindrom(10/2): " ++ takNie (npPalBase10 np) ++ "/" ++ takNie (npPalBase2 np)
    where
      takNie True  = "Tak"
      takNie False = "Nie"

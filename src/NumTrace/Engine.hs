module NumTrace.Engine
  ( isqrt,
    divisors,
    properDivisors,
    aliquotSum,
    NumberClass (..),
    classifyNumber,
    primes,
    isPrime,
    primeFactors,
    toDigitsBase,
    isPalindromeBase,
    fibonacci,
    NumberProfile (..),
    analyzeNumber,
  )
where

import qualified Data.List as L
import NumTrace.Audit (Audit, Reportable (..), tellAudit)

isqrt :: Integer -> Integer
isqrt n
  | n <= 0 = 0
  | otherwise = search 0 n
  where
    search lo hi
      | lo == hi = lo
      | mid * mid <= n = search mid hi
      | otherwise = search lo (mid - 1)
      where
        mid = (lo + hi + 1) `div` 2

divisors :: Integer -> [Integer]
divisors n
  | n <= 0 = []
  | otherwise = L.sort (concatMap pairedDivisors [1 .. isqrt n])
  where
    pairedDivisors d
      | n `mod` d /= 0 = []
      | d == n `div` d = [d]
      | otherwise = [d, n `div` d]

properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

data NumberClass = Deficient | Perfect | Abundant
  deriving (Show, Eq)

classifyNumber :: Integer -> NumberClass
classifyNumber n
  | n <= 0 = Deficient
  | s < n = Deficient
  | s == n = Perfect
  | otherwise = Abundant
  where
    s = aliquotSum n

primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

isPrime :: Integer -> Bool
isPrime n =
  n > 1
    && all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

primeFactors :: Integer -> [(Integer, Int)]
primeFactors n
  | n <= 1 = []
  | otherwise = factor n primes
  where
    factor 1 _ = []
    factor m (p : ps)
      | p * p > m = [(m, 1)]
      | m `mod` p == 0 =
          let (multiplicity, remaining) = countFactor p m
           in (p, multiplicity) : factor remaining ps
      | otherwise = factor m ps
    factor _ [] = []

    countFactor p = count 0
      where
        count multiplicity value
          | value `mod` p == 0 = count (multiplicity + 1) (value `div` p)
          | otherwise = (multiplicity, value)

toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase n base
  | base < 2 = []
  | n < 0 = []
  | n == 0 = [0]
  | otherwise = reverse (digits n)
  where
    digits 0 = []
    digits value =
      let (quotient, remainder) = value `divMod` base
       in remainder : digits quotient

isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase n base
  | base < 2 = False
  | n < 0 = False
  | otherwise =
      let ds = toDigitsBase n base
       in not (null ds) && ds == reverse ds

fibonacci :: [Integer]
fibonacci = 0 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

data NumberProfile = NumberProfile
  { npValue :: Integer,
    npClass :: NumberClass,
    npPrimeFactors :: [(Integer, Int)],
    npPalBase10 :: Bool,
    npPalBase2 :: Bool
  }
  deriving (Show, Eq)

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  let numberClass = classifyNumber n
      sumOfProperDivisors = aliquotSum n
  tellAudit
    ( "Klasyfikacja dzielnikowa: "
        ++ show numberClass
        ++ " (s("
        ++ show n
        ++ ") = "
        ++ show sumOfProperDivisors
        ++ ")"
    )
  let factors = primeFactors n
  tellAudit ("Faktoryzacja: " ++ show factors)
  pure
    NumberProfile
      { npValue = n,
        npClass = numberClass,
        npPrimeFactors = factors,
        npPalBase10 = isPalindromeBase n 10,
        npPalBase2 = isPalindromeBase n 2
      }

instance Reportable NumberProfile where
  toReport profile =
    show (npValue profile)
      ++ " | Klasa: "
      ++ show (npClass profile)
      ++ " | Czynniki: "
      ++ show (npPrimeFactors profile)
      ++ " | Palindrom(10/2): "
      ++ yesNo (npPalBase10 profile)
      ++ "/"
      ++ yesNo (npPalBase2 profile)
    where
      yesNo True = "Tak"
      yesNo False = "Nie"

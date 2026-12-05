-- Eksporty modułu są jego publicznym API; pozostałe definicje są prywatne.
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

import Data.List (sort)
import NumTrace.Audit (Audit, Reportable (..), tellAudit)

primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

isPrime :: Integer -> Bool
isPrime num
  | num < 2 = False
  | otherwise =
      let divisors = takeWhile (\prime -> prime ^ 2 <= num) primes -- gets all possible divisors, takeWhile expects a function passed as a check, so a lambda helper func is used here
       in all (\prime -> num `mod` prime /= 0) divisors -- all (test) (list), if all tests pass for list returns true

fibonacci :: [Integer]
fibonacci = 0 : 1 : [a + b | (a, b) <- fibonacci `zip` (drop 1 fibonacci)] -- zips (fibonacci) with (fibonacci without the first value), ex. (0, 1, 1) zip (1, 1, 2) => (0, 1), (1, 1), (1, 2); then takes each pair, adds the numbers in it and appends to the list, one by one


--- KOD HUBERTA

-- Integer, w przeciwieństwie do Int/long w C#, nie ma stałego limitu rozmiaru.
-- Szukamy największego k, dla którego k * k <= n, bez używania przybliżonego Double.
isqrt :: Integer -> Integer
isqrt n
  | n <= 0 = 0
  | otherwise = search 0 n
  where
    -- search to lokalna funkcja pomocnicza; lo i hi są końcami sprawdzanego zakresu.
    -- Wyszukiwanie binarne odrzuca połowę zakresu w każdym kroku.
    search lo hi
      | lo == hi = lo
      | mid * mid <= n = search mid hi
      | otherwise = search lo (mid - 1)
      where
        -- Górny środek zakresu pozwala przesunąć lo, nie powtarzając tego samego kroku.
        mid = (lo + hi + 1) `div` 2

-- Dzielniki sprawdzamy tylko do pierwiastka; reszta występuje w parze n / d.
divisors :: Integer -> [Integer]
divisors n
  -- Przyjmujemy tylko dodatnie liczby, więc dla zera i liczb ujemnych lista jest pusta.
  | n <= 0 = []
  | otherwise = sort (smallDivisors ++ largeDivisors)
  where
    -- Lista składana działa jak pętla: dla każdego d zachowuje je, gdy n dzieli się bez reszty.
    smallDivisors = [d | d <- [1 .. isqrt n], n `mod` d == 0]
    -- Do każdego małego dzielnika dodajemy jego parę. Dla pierwiastka kwadratu nie dublujemy.
    largeDivisors = [n `div` d | d <- smallDivisors, d /= n `div` d]

properDivisors :: Integer -> [Integer]
-- Dzielniki właściwe to wszystkie dzielniki poza samą liczbą n.
-- filter (< n) zachowuje tylko elementy mniejsze od n (podobnie jak Where w LINQ).
properDivisors n = filter (< n) (divisors n)

aliquotSum :: Integer -> Integer
-- sum dodaje wszystkie elementy listy (jak Sum() w LINQ).
aliquotSum n = sum (properDivisors n)

-- To typ z trzema możliwymi wartościami, podobny do enum w C#.
-- deriving (Show, Eq) automatycznie pozwala wypisywać i porównywać te wartości.
data NumberClass = Deficient | Perfect | Abundant
  deriving (Show, Eq)

classifyNumber :: Integer -> NumberClass
-- Warunki po | są sprawdzane od góry do dołu; pierwsze pasujące wybiera wynik.
classifyNumber n
  | n <= 0 = Deficient
  | s < n = Deficient
  | s == n = Perfect
  | otherwise = Abundant
  where
    s = aliquotSum n

-- Wynik to lista par (czynnik pierwszy, wykładnik), np. 12 -> [(2,2),(3,1)].
primeFactors :: Integer -> [(Integer, Int)]
primeFactors n
  | n <= 1 = []
  | otherwise = factor n primes
  where
    -- Gdy pozostało 1, rozkład jest gotowy.
    factor 1 _ = []
    -- (p : ps) rozdziela listę na pierwszy element p i resztę ps.
    factor m (p : ps)
      | p * p > m = [(m, 1)]
      | m `mod` p == 0 =
          -- Liczymy, ile razy p dzieli m; potem pracujemy na tym, co pozostało.
          let (multiplicity, remaining) = countFactor p m
           in (p, multiplicity) : factor remaining ps
      | otherwise = factor m ps
    -- Zabezpieczenie listy przypadków; primes normalnie jest nieskończone.
    factor _ [] = []

    -- Zwiększamy wykładnik i zmniejszamy liczbę, dopóki p dzieli ją bez reszty.
    countFactor p number = count 0 number
      where
        count multiplicity value
          | value `mod` p == 0 = count (multiplicity + 1) (value `div` p)
          | otherwise = (multiplicity, value)

toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase base num -- returns a list of digits of a given number in a number system with a given base
  | num < base = [num]
  | otherwise = toDigitsBase base (num `div` base) ++ [num `mod` base]

isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase base num = -- checks if a number is a palindrome in a number system with a given base
  let digits = toDigitsBase base num
   in digits == reverse digits

-- Rekord przechowuje pola, a np. npValue jest automatycznie utworzonym getterem.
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
  -- do zapisuje kroki po kolei; let tworzy lokalne wartości, tak jak zmienne w metodzie.
  let numberClass = classifyNumber n
      sumOfProperDivisors = aliquotSum n
  -- tellAudit dopisuje tekst do logu, ale nie zmienia obliczonej wartości.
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
  -- pure zwraca końcowy profil bez dodawania kolejnego wpisu do logu.
  pure
    NumberProfile
      { npValue = n,
        npClass = numberClass,
        npPrimeFactors = factors,
        npPalBase10 = isPalindromeBase 10 n,
        npPalBase2 = isPalindromeBase 2 n
      }

instance Reportable NumberProfile where
  -- Ta instancja mówi, jak zamienić NumberProfile na tekst raportu.
  -- Klasa typu pełni tu rolę zbliżoną do interfejsu w C#.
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

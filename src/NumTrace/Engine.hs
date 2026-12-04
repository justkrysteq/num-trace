module NumTrace.Engine
  ( primes,
    isPrime,
    isPalindromeBase,
    fibonacci,
  )
where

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

isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase base num = -- checks if a number is a palindrome in a number system with a given base
  let digits = toDigitsBase base num
   in digits == reverse digits

toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase base num -- returns a list of digits of a given number in a number system with a given base
  | num < base = [num]
  | otherwise = toDigitsBase base (num `div` base) ++ [num `mod` base]

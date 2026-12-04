module Test where

import NumTrace.Audit (evalAudit, runAudit, tellAudit)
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

  putStrLn "All tests passed."

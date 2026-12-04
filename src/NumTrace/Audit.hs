module NumTrace.Audit
  ( Audit (..),
    tellAudit,
    runAudit,
    evalAudit,
    Reportable (..),
  )
where

data Audit a = Audit [String] a deriving (Show, Eq)

instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)

instance Applicative Audit where
  pure value = Audit [] value
  Audit log1 f <*> Audit log2 value = Audit (log1 ++ log2) (f value) -- Concat audit logs and apply f to value

instance Monad Audit where
  Audit log1 value >>= f =
    let Audit log2 result = f value
     in Audit (log1 ++ log2) result

tellAudit :: String -> Audit ()
tellAudit s = Audit [s] ()

runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

class Reportable a where
  toReport :: a -> String

module NumTrace.Query (
    StreamKind (..),
    StreamSource (..),
    Predicate (..),
    FilterExpr (..),
    Aggregation (..),
    Query (..),
    QueryResult (..),
    PythagoreanResult (..),
    Command (..),
    parseInteger,
    parseNonNegInteger,
    parseCommand,
    parseSource,
    parseRpn,
    compilePredicate,
    compileFilter,
    evalQuery,
    evalVariant,
)
where

import qualified Data.List as L
import NumTrace.Audit (Audit, Reportable (toReport), tellAudit)
import NumTrace.Engine (fibonacci, isBalanced, isNonMonotonic, isPalindromeBase, isPrime, primes, pythagoreanTriple)
import Text.Read (readMaybe)

data StreamKind = KPrimes | KFib | KNat
    deriving (Show, Eq)

data StreamSource
    = StreamTake Integer StreamKind
    | StreamUpto Integer StreamKind
    deriving (Show, Eq)

data Predicate
    = PPrime
    | PIsPalindrome Integer
    | PModEq Integer Integer
    | PIsBalanced
    | PIsNonMonotonic
    deriving (Show, Eq)

data FilterExpr
    = AlwaysTrue
    | Pred Predicate
    | Not FilterExpr
    | And FilterExpr FilterExpr
    | Or FilterExpr FilterExpr
    deriving (Show, Eq)

data Aggregation = AggList | AggCount | AggSum | AggMax
    deriving (Show, Eq)

data Query = Query Aggregation StreamSource FilterExpr
    deriving (Show, Eq)

data QueryResult
    = ResList [Integer]
    | ResCount Integer
    | ResSum Integer
    | ResMax (Maybe Integer)
    deriving (Show, Eq)

data Command
    = CmdQuery Query
    | CmdPythagoreanTriple Integer
    | CmdAnalyze Integer
    | CmdTrace Bool
    | CmdHelp
    | CmdQuit
    deriving (Show, Eq)

parseIntegerGeneral :: (Integer -> Bool) -> String -> String -> Either String Integer
parseIntegerGeneral conditional conNotMetMessage str =
    case readMaybe str of
        Just num
            | conditional num -> Right num
            | otherwise -> Left (conNotMetMessage ++ ", got: " ++ str)
        Nothing -> Left ("Invalid Integer: " ++ str)

parseNonNegInteger :: String -> Either String Integer
parseNonNegInteger = parseIntegerGeneral (>= 0) "Non-negative Integer required"

parseInteger :: String -> Either String Integer
parseInteger = parseIntegerGeneral (\_ -> True) "All Integers allowed"

parsePositiveInteger :: String -> Either String Integer
parsePositiveInteger = parseIntegerGeneral (> 0) "Positive Integer required"

parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : numStr : streamKindStr : rest) = do
    num <- parseNonNegInteger numStr
    streamKind <- parseStreamKind streamKindStr
    pure (StreamTake num streamKind, rest)
parseSource ("upto" : limitStr : streamKindStr : rest) = do
    limit <- parseInteger limitStr
    streamKind <- parseStreamKind streamKindStr
    pure (StreamUpto limit streamKind, rest)
parseSource _ =
    Left "Use: <list|count|sum|max> <take num streamKind | upto limit streamKind> [RPN]"

parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right KPrimes
parseStreamKind "fib" = Right KFib
parseStreamKind "nat" = Right KNat
parseStreamKind streamKind = Left ("Unknown stream kind: " ++ streamKind)

-- Below tokens are an operator or operand in a given expression, basically like individual string items in a list, example: ["item1", "item2", "item3"], each item of that string is a token
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [result] = Right result
parseRpn ("AND" : tokens) (b : a : stack) =
    parseRpn tokens (a `And` b : stack)
parseRpn ("NOT" : tokens) (a : stack) =
    parseRpn tokens (Not a : stack)
parseRpn ("OR" : tokens) (b : a : stack) =
    parseRpn tokens (a `Or` b : stack)
parseRpn (operator : _) _
    | operator `elem` ["NOT", "AND", "OR"] =
        Left ("Incorrect RPN expression (not enough arguments for operator: " ++ operator ++ ")")
parseRpn [] _ = Left "Incorrect RPN expression (wrong number of operators or operands)"
parseRpn (token : tokens) stack =
    parseAtom token tokens stack

parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" tokens stack =
    parseRpn tokens (Pred PPrime : stack)
parseAtom "balanced" tokens stack =
    parseRpn tokens (Pred PIsBalanced : stack)
parseAtom "nonmono" tokens stack =
    parseRpn tokens (Pred PIsNonMonotonic : stack)
parseAtom "palindrome" (baseStr : tokens) stack = do
    base <- parseNonNegInteger baseStr
    if base < 2
        then Left ("Palindrome base must be at least 2, got: " ++ baseStr)
        else parseRpn tokens (Pred (PIsPalindrome base) : stack)
parseAtom "mod" (divisorStr : remainderStr : tokens) stack = do
    divisor <- parseInteger divisorStr
    remainder <- parseInteger remainderStr
    parseRpn tokens (Pred (PModEq divisor remainder) : stack)
parseAtom token _ _ =
    Left ("Unknown RPN token: " ++ token)

parseCommand :: String -> Either String Command
parseCommand line =
    case words line of
        [":quit"] -> Right CmdQuit
        [":help"] -> Right CmdHelp
        [":trace", "on"] -> Right (CmdTrace True)
        [":trace", "off"] -> Right (CmdTrace False)
        (":trace" : _) -> Left "Use: :trace on|off"
        ["analyze", n] -> CmdAnalyze <$> parsePositiveInteger n
        ["pythagorean", n] -> CmdPythagoreanTriple <$> parseNonNegInteger n
        (aggregationStr : rest) -> do
            aggregation <- parseAggregation aggregationStr
            (source, rpn) <- parseSource rest
            filterExpr <- if null rpn then Right AlwaysTrue else parseRpn rpn []
            pure (CmdQuery (Query aggregation source filterExpr))
        [] -> Left "Empty command"

parseAggregation :: String -> Either String Aggregation
parseAggregation "list" = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum" = Right AggSum
parseAggregation "max" = Right AggMax
parseAggregation aggregation = Left ("Unknown aggregation: " ++ aggregation)

compilePredicate :: Predicate -> (Integer -> Bool)
compilePredicate PPrime = isPrime
compilePredicate (PIsPalindrome base) = isPalindromeBase base
compilePredicate (PModEq divisor remainder) = \x -> divisor /= 0 && x `mod` divisor == remainder
compilePredicate (PIsBalanced) = isBalanced
compilePredicate (PIsNonMonotonic) = isNonMonotonic

compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred predicate) = compilePredicate predicate
compileFilter (Not expression) = not . compileFilter expression
compileFilter (a `And` b) =
    let filterA = compileFilter a
        filterB = compileFilter b
     in \num -> filterA num && filterB num
compileFilter (a `Or` b) =
    let filterA = compileFilter a
        filterB = compileFilter b
     in \num -> filterA num || filterB num

evalQuery :: Query -> Audit QueryResult
evalQuery (Query aggregation source filterExpr) = do
    tellAudit ("Source: " ++ show source)
    tellAudit ("RPN filter: " ++ show filterExpr)
    let compiledFilter = compileFilter filterExpr
        filteredValues = applySource compiledFilter source
    pure (aggregate aggregation filteredValues)

evalVariant :: Command -> Audit PythagoreanResult
evalVariant (CmdPythagoreanTriple circumference) = do
    tellAudit ("Looking for a pythagorean triple for a circumference: " ++ show circumference)
    pure (PythagoreanResult (pythagoreanTriple circumference))
evalVariant _ = pure (PythagoreanResult Nothing)

streamOf :: StreamKind -> [Integer]
streamOf KPrimes = primes
streamOf KFib = fibonacci
streamOf KNat = [0 ..]

applySource :: (Integer -> Bool) -> StreamSource -> [Integer]
applySource predicate (StreamTake num kind) =
    L.genericTake num (filter predicate (streamOf kind))
applySource predicate (StreamUpto limit kind) =
    filter predicate (takeWhile (<= limit) (streamOf kind))

aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList nums = ResList nums
aggregate AggCount nums = ResCount (L.foldl' (\count _ -> count + 1) 0 nums)
aggregate AggSum nums = ResSum (L.foldl' (+) 0 nums)
aggregate AggMax nums =
    let step Nothing num = Just num
        step (Just maxNum) num = Just (max maxNum num)
     in ResMax (L.foldl' step Nothing nums)

newtype PythagoreanResult
    = PythagoreanResult (Maybe (Integer, Integer, Integer))
    deriving (Show, Eq)

instance Reportable PythagoreanResult where
    toReport (PythagoreanResult (Just t)) = show t
    toReport (PythagoreanResult Nothing) = "nothing"

instance Reportable QueryResult where -- converts result to string
    toReport (ResList nums) = show nums
    toReport (ResCount numCount) = show numCount
    toReport (ResSum numSum) = show numSum
    toReport (ResMax Nothing) = "nothing"
    toReport (ResMax (Just maxNum)) = show maxNum

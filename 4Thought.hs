module Main where
import Data.List (findIndex)
import GHC.Prim.Panic (panicError)
import Control.Monad (replicateM)

-- 4 thought: https://open.kattis.com/problems/4thought

parseInput :: IO [Int]
parseInput = do
    len <- read <$> getLine
    map read <$> replicateM len getLine

permutations3 :: [Int] -> [[Int]]
permutations3 elements =
    [ [a, b, c]
    | a <- elements
    , b <- elements
    , c <- elements
    ]

approxEq :: (Num a, Ord a, Fractional a) => a -> a -> Bool
approxEq a b = abs (a - b) < 0.00001

type Operator = Int -> Int -> Int

-- This whole function is necessary since the stupid dumb problem requires that
-- the operators follow normal precedence rules.
computeOperators :: [Int] -> Int
computeOperators [a, b, c] = let
    operators = [(+), (-), (*), div]
    
    isHighPrecedence = (2 <=)
    reduceHighPrecedence :: ([Int], [Int]) -> ([Int], [Int])
    reduceHighPrecedence (
        valueA : valueB : valuesTail,
        operator : operatorsTail)
        | isHighPrecedence operator = reduceHighPrecedence (
            (operators !! operator) valueA valueB : valuesTail,
            operatorsTail)
        | otherwise =
            let (valuesTail', operatorsTail') =
                    reduceHighPrecedence (valueB : valuesTail, operatorsTail)
            in (valueA : valuesTail', operator : operatorsTail')
    reduceHighPrecedence (values, operators) = (values, operators)
    
    reduceAll :: ([Int], [Int]) -> ([Int], [Int])
    reduceAll ([value], []) = ([value], [])
    reduceAll (valueA : valueB : valuesTail, operator : operatorsTail) =
        let value = (operators !! operator) valueA valueB
        in reduceAll (value : valuesTail, operatorsTail)
    
    ([result], []) = reduceAll (reduceHighPrecedence ([4, 4, 4, 4], [a, b, c]))
    in
        result

solveNumber :: Int -> IO ()
solveNumber number = let
    stringifyOperator :: Int -> String
    stringifyOperator 0 = "+"
    stringifyOperator 1 = "-"
    stringifyOperator 2 = "*"
    stringifyOperator 3 = "/"
    
    operators :: [Operator]
    operators = [(+), (-), (*), div]
    allPermutations = permutations3 [0, 1, 2, 3]
    
    solutionIndex = findIndex
            (\[a, b, c] -> computeOperators [a, b, c] == fromIntegral number)
            allPermutations
    
    line = case solutionIndex of
        Just index -> let
            [a, b, c] = map stringifyOperator (allPermutations !! index)
            in
                ("4 " ++ a ++ " 4 " ++ b ++ " 4 " ++ c ++ " 4 = "
                    ++ show number)
        Nothing -> "no solution"
    in do
        putStrLn line

solve :: [Int] -> IO ()
solve = mapM_ solveNumber

main :: IO ()
main = do
    numbers <- parseInput
    solve numbers

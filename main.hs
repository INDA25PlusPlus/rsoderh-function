module Main where
import Data.List (sort, findIndex)
import Language.Haskell.TH.Syntax (Quote, Q, Exp)
import Language.Haskell.TH (stringE)
import GHC.Prim.Panic (panicError)

fib :: Int -> Integer
fib n = fib_sequence !! n
    where
        fib_sequence = 0 : 1 : zipWith (+) fib_sequence (drop 1 fib_sequence)

listReverse :: [a] -> [a]
listReverse lst = reverse lst []
    where
        reverse :: [a] -> [a] -> [a]
        reverse [] acc = acc
        reverse lst acc = reverse (tail lst) (head lst : acc)

medianWordLength :: [String] -> Int
medianWordLength words = let
    wordLengths = sort (map length words)
    in
        wordLengths !! (length wordLengths `div` 2)

main :: IO ()
main = do
    putStrLn "First 10 fibonacci numbers"
    print (map fib [0..10])
    
    let
        lst = [0..10]
        in
        do
            putStrLn ""
            putStrLn "List:"
            print lst
            putStrLn "tsiL:"
            print (listReverse lst)
    
    let
        lst = ["Hi", "Hello", "Word", "Haskell", "What", "Other", "Words", "Should", "I", "Include"]
        in
        do
            putStrLn ""
            putStrLn "Median word length of"
            print lst
            putStrLn "is"
            print (medianWordLength lst)
    
    
    
    

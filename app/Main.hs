module Main (main) where

import Problems.Problem2
import Problems.Problem29

main :: IO ()
main = do
    putStrLn "Problem 2 - Even Fibonacci Numbers (limit 4,000,000)"
    let limit = 4000000
    putStrLn $ "Tail recursion: " ++ show (evenFibonacciSumTail limit)
    putStrLn $ "Recursive list: " ++ show (evenFibonacciSumRecursive limit)
    putStrLn $ "Modular style: " ++ show (evenFibonacciSumModular limit)
    putStrLn $ "With map: " ++ show (evenFibonacciSumWithMap limit)
    putStrLn $ "List comprehension: " ++ show (evenFibonacciSumListComp limit)
    putStrLn $ "Infinite list: " ++ show (evenFibonacciSumInfinite limit)

    putStrLn "\nProblem 29 - Distinct Powers (2..100, 2..100)"
    let aMin = 2; aMax = 100; bMin = 2; bMax = 100
    putStrLn $ "Tail recursion: " ++ show (distinctPowersTail aMin aMax bMin bMax)
    putStrLn $ "Recursive/list comp: " ++ show (distinctPowersRecursive aMin aMax bMin bMax)
    putStrLn $ "Modular style: " ++ show (distinctPowersModular aMin aMax bMin bMax)
    putStrLn $ "List comprehension alias: " ++ show (distinctPowersWithListComp aMin aMax bMin bMax)
    putStrLn $ "With map: " ++ show (distinctPowersWithMap aMin aMax bMin bMax)
    putStrLn $ "Infinite a-range: " ++ show (distinctPowersInfiniteA aMin aMax bMin bMax)

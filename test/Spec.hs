module Main (main) where

import Problems.Problem2
import Problems.Problem29
import Test.HUnit
import Test.QuickCheck

tests :: Test
tests = TestList
  [ "Problem2 example <= 100" ~:
      44 ~=? fromIntegral (evenFibonacciSumRecursive 100)
  , "Problem2 list comp <= 100" ~:
      44 ~=? fromIntegral (evenFibonacciSumListComp 100)
  , "Problem29 small example 2..5" ~:
      15 ~=? distinctPowersRecursive 2 5 2 5
  , "Problem29 with map 2..5" ~:
      15 ~=? distinctPowersWithMap 2 5 2 5
  , "Problem29 infinite a 2..5" ~:
      15 ~=? distinctPowersInfiniteA 2 5 2 5
  ]


prop_Problem2_nonnegative :: Positive Int -> Bool
prop_Problem2_nonnegative (Positive n) = evenFibonacciSumTail n >= 0

prop_Problem2_equivalence :: Positive Int -> Property
prop_Problem2_equivalence (Positive n) = n <= 1000000 ==>
  let a = evenFibonacciSumTail n
      b = evenFibonacciSumRecursive n
      c = evenFibonacciSumModular n
      d = evenFibonacciSumWithMap n
      e = evenFibonacciSumListComp n
      f = evenFibonacciSumInfinite n
   in a == b && b == c && c == d && d == e && e == f

prop_Problem29_equivalence :: Property
prop_Problem29_equivalence =
  forAll (choose (2, 20)) $ \aMax ->
    forAll (choose (2, 20)) $ \bMax ->
      let aMin = 2; bMin = 2
          x = distinctPowersTail aMin aMax bMin bMax
          y = distinctPowersRecursive aMin aMax bMin bMax
          z = distinctPowersModular aMin aMax bMin bMax
          u = distinctPowersWithListComp aMin aMax bMin bMax
          v = distinctPowersWithMap aMin aMax bMin bMax
          w = distinctPowersInfiniteA aMin aMax bMin bMax
       in x == y && y == z && z == u && u == v && v == w

main :: IO ()
main = do
  _ <- runTestTT tests
  quickCheck prop_Problem2_nonnegative
  quickCheck prop_Problem2_equivalence
  quickCheck prop_Problem29_equivalence


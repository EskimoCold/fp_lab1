module Problems.Problem29
  ( distinctPowersTail
  , distinctPowersRecursive
  , distinctPowersModular
  , distinctPowersWithListComp
  , distinctPowersWithMap
  , distinctPowersInfiniteA
  ) where

import qualified Data.Set as Set

-- tail recursion
distinctPowersTail :: Int -> Int -> Int -> Int -> Int
distinctPowersTail aMin aMax bMin bMax = Set.size (goA aMin Set.empty)
  where
    goA a acc
      | a > aMax = acc
      | otherwise = goA (a + 1) (goB a bMin acc)
    goB a b acc
      | b > bMax = acc
      | otherwise = goB a (b + 1) (Set.insert (pow (fromIntegral a) (fromIntegral b)) acc)

    pow :: Integer -> Integer -> Integer
    pow base expn = base ^ expn

-- regular recursion
distinctPowersRecursive :: Int -> Int -> Int -> Int -> Int
distinctPowersRecursive aMin aMax bMin bMax = Set.size . Set.fromList $ valuesA aMin
  where
    valuesA :: Int -> [Integer]
    valuesA a
      | a > aMax = []
      | otherwise = valuesB a bMin ++ valuesA (a + 1)

    valuesB :: Int -> Int -> [Integer]
    valuesB a b
      | b > bMax = []
      | otherwise = (fromIntegral a :: Integer) ^ (fromIntegral b :: Integer) : valuesB a (b + 1)

-- modular style
distinctPowersModular :: Int -> Int -> Int -> Int -> Int
distinctPowersModular aMin aMax bMin bMax = lengthUnique values
  where
    generate = [ (fromIntegral a :: Integer) ^ (fromIntegral b :: Integer)
               | a <- [aMin .. aMax], b <- [bMin .. bMax]
               ]
    values = generate
    lengthUnique = Set.size . Set.fromList

-- list comprehension
distinctPowersWithListComp :: Int -> Int -> Int -> Int -> Int
distinctPowersWithListComp aMin aMax bMin bMax =
  Set.size . Set.fromList $
    [ (fromIntegral a :: Integer) ^ (fromIntegral b :: Integer)
    | a <- [aMin .. aMax]
    , b <- [bMin .. bMax]
    ]

-- with map
distinctPowersWithMap :: Int -> Int -> Int -> Int -> Int
distinctPowersWithMap aMin aMax bMin bMax = Set.size . Set.fromList $ concat powersByA
  where
    as = [aMin .. aMax]
    bs = [bMin .. bMax]
    powersByA = map (\a -> map (\b -> (fromIntegral a :: Integer) ^ (fromIntegral b :: Integer)) bs) as

-- infinite list
distinctPowersInfiniteA :: Int -> Int -> Int -> Int -> Int
distinctPowersInfiniteA aMin aMax bMin bMax = Set.size . Set.fromList $ values
  where
    asInf = [aMin ..]
    as    = takeWhile (<= aMax) asInf
    bs    = [bMin .. bMax]
    values = [ (fromIntegral a :: Integer) ^ (fromIntegral b :: Integer)
             | a <- as, b <- bs
             ]

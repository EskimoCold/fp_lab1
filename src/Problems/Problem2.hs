module Problems.Problem2
  ( evenFibonacciSumTail
  , evenFibonacciSumRecursive
  , evenFibonacciSumModular
  , evenFibonacciSumWithMap
  , evenFibonacciSumListComp
  , evenFibonacciSumInfinite
  ) where

-- tail recursion
evenFibonacciSumTail :: Int -> Integer
evenFibonacciSumTail limit = go 1 2 0
  where
    lim = fromIntegral limit
    go :: Integer -> Integer -> Integer -> Integer
    go a b acc
      | a > lim = acc
      | even a = go b (a + b) (acc + a)
      | otherwise = go b (a + b) acc

-- regular recursion
evenFibonacciSumRecursive :: Int -> Integer
evenFibonacciSumRecursive limit = go 1 2
  where
    lim = fromIntegral limit
    go :: Integer -> Integer -> Integer
    go a b
      | a > lim = 0
      | even a = a + go b (a + b)
      | otherwise = go b (a + b)

-- list comprehension
evenFibonacciSumListComp :: Int -> Integer
evenFibonacciSumListComp limit = sum [ x | x <- takeWhile (<= lim') fibs, even x ]
  where
    lim' = fromIntegral limit
    fibs = 1 : 2 : zipWith (+) fibs (tail fibs)

-- modular style
evenFibonacciSumModular :: Int -> Integer
evenFibonacciSumModular limit = foldr (+) 0 (filter even (takeWhile (<= lim') fibs))
  where
    lim' = fromIntegral limit
    fibs = 1 : 2 : zipWith (+) fibs (tail fibs)

-- with map
evenFibonacciSumWithMap :: Int -> Integer
evenFibonacciSumWithMap limit = foldr (+) 0 (map onlyEven (takeWhile (<= lim') fibs))
  where
    lim' = fromIntegral limit
    fibs = 1 : 2 : zipWith (+) fibs (tail fibs)
    onlyEven x = if even x then x else 0

-- infinite list
evenFibonacciSumInfinite :: Int -> Integer
evenFibonacciSumInfinite limit = sum . filter even . takeWhile (<= lim') $ fibs
  where
    lim' = fromIntegral limit
    fibs :: [Integer]
    fibs = 1 : 2 : zipWith (+) fibs (tail fibs)


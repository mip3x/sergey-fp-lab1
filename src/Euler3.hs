module Euler3 where

upToRoot :: Integer -> [Integer] -> [Integer]
upToRoot x = takeWhile (\d -> d * d <= x)

isPrime :: Integer -> Bool
isPrime x = x > 1 && all ((/= 0) . mod x) (upToRoot x [2 ..])

tailRec :: Integer -> Integer
tailRec x = go x 2
  where
    go m d
      | d * d > m = m
      | m `mod` d == 0 = go (m `div` d) d
      | otherwise = go m (d + 1)

rec :: Integer -> Integer
rec x = go x 2
  where
    go m d
      | d * d > m = m
      | m `mod` d == 0 = max d (go (m `div` d) d)
      | otherwise = go m (d + 1)

smallDivisors :: Integer -> [Integer]
smallDivisors x = filter ((== 0) . mod x) (upToRoot x [1 ..])

divisors :: Integer -> [Integer]
divisors x = concatMap (\d -> [d, x `div` d]) (smallDivisors x)

modular :: Integer -> Integer
modular = foldr max 1 . filter isPrime . divisors

mapped :: Integer -> Integer
mapped x = maximum (filter isPrime (small ++ map (x `div`) small))
  where
    small = smallDivisors x

comprehension :: Integer -> Integer
comprehension x =
  maximum [p | d <- upToRoot x [1 ..], x `mod` d == 0, p <- [d, x `div` d], isPrime p]

primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

infinite :: Integer -> Integer
infinite x = go x primes
  where
    go m ps@(p : rest)
      | p * p > m = m
      | m `mod` p == 0 = go (m `div` p) ps
      | otherwise = go m rest
    go m [] = m

solutions :: [(String, Integer -> Integer)]
solutions =
  [ ("tail recursion", tailRec),
    ("recursion", rec),
    ("modular", modular),
    ("map", mapped),
    ("comprehension", comprehension),
    ("infinite list", infinite)
  ]

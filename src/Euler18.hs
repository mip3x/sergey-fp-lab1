module Euler18 where

triangle :: [[Int]]
triangle =
  map
    (map read . words)
    [ "75",
      "95 64",
      "17 47 82",
      "18 35 87 10",
      "20 04 82 47 65",
      "19 01 23 75 03 34",
      "88 02 77 73 07 63 67",
      "99 65 04 28 06 16 70 92",
      "41 41 26 56 83 40 80 70 33",
      "41 48 72 33 47 32 37 16 94 29",
      "53 71 44 65 25 43 91 52 97 51 14",
      "70 11 33 28 77 73 17 78 39 68 17 57",
      "91 71 52 38 17 14 91 43 58 50 27 29 48",
      "63 66 04 68 89 53 67 30 73 16 69 87 40 31",
      "04 62 98 27 23 09 70 98 73 93 38 53 60 04 23"
    ]

rec :: [[Int]] -> Int
rec = go 0
  where
    go _ [] = 0
    go c (row : rows) = row !! c + max (go c rows) (go (c + 1) rows)

merge :: [Int] -> [Int] -> [Int]
merge row [] = row
merge row below = zipWith3 (\x a b -> x + max a b) row below (drop 1 below)

tailRec :: [[Int]] -> Int
tailRec = go [] . reverse
  where
    go acc [] = maximum acc
    go acc (row : rows) = go (merge row acc) rows

mapped :: [[Int]] -> Int
mapped = maximum . foldr step []
  where
    step row [] = row
    step row below = map (\(x, a, b) -> x + max a b) (zip3 row below (drop 1 below))

value :: [[Int]] -> [Int] -> Int
value rows moves = sum (zipWith (!!) rows (scanl (+) 0 moves))

paths :: [[[Int]]]
paths = iterate (concatMap (\p -> [0 : p, 1 : p])) [[]]

modular :: [[Int]] -> Int
modular rows = foldr (max . value rows) 0 (filter complete candidates)
  where
    depth = length rows - 1
    candidates = concat (take (depth + 1) paths)
    complete = (== depth) . length

comprehension :: [[Int]] -> Int
comprehension rows = maximum [value rows p | p <- moves (length rows - 1)]
  where
    moves 0 = [[]]
    moves k = [m : p | m <- [0, 1], p <- moves (k - 1)]

infinite :: [[Int]] -> Int
infinite rows = maximum (map (value rows) (paths !! (length rows - 1)))

solutions :: [(String, [[Int]] -> Int)]
solutions =
  [ ("recursion", rec),
    ("tail recursion", tailRec),
    ("map", mapped),
    ("modular", modular),
    ("comprehension", comprehension),
    ("infinite list", infinite)
  ]

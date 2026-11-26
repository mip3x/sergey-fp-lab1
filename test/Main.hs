module Main (main) where

import qualified Euler18
import qualified Euler3
import Hedgehog (Gen, Property, forAll, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main = defaultMain (testGroup "lab1" [problem3, problem18])

problem3 :: TestTree
problem3 =
  testGroup
    "Problem 3"
    [ testGroup
        name
        [ testCase "Project Euler answer" (solve 600851475143 @?= 6857),
          testCase "example from the statement" (solve 13195 @?= 29),
          testProperty "largest prime divisor by definition" (matchesSpec solve)
        ]
      | (name, solve) <- Euler3.solutions
    ]

matchesSpec :: (Integer -> Integer) -> Property
matchesSpec solve = property $ do
  n <- forAll (Gen.integral (Range.linear 2 20000))
  solve n === last [d | d <- [2 .. n], n `mod` d == 0, all ((/= 0) . mod d) [2 .. d - 1]]

problem18 :: TestTree
problem18 =
  testGroup
    "Problem 18"
    [ testGroup
        name
        [ testCase "Project Euler answer" (solve Euler18.triangle @?= 1074),
          testCase "example from the statement" (solve [[3], [7, 4], [2, 4, 6], [8, 5, 9, 3]] @?= 23),
          testProperty "best of all paths" (bestPath solve)
        ]
      | (name, solve) <- Euler18.solutions
    ]

bestPath :: ([[Int]] -> Int) -> Property
bestPath solve = property $ do
  rows <- forAll genTriangle
  solve rows === maximum (map sum (allPaths 0 rows))
  where
    allPaths _ [] = [[]]
    allPaths c (row : rest) = [row !! c : p | c' <- [c, c + 1], p <- allPaths c' rest]

genTriangle :: Gen [[Int]]
genTriangle = do
  height <- Gen.int (Range.linear 1 10)
  traverse (\k -> Gen.list (Range.singleton k) (Gen.int (Range.linear 0 99))) [1 .. height]

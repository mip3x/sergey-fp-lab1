module Main (main) where

import qualified Euler18
import qualified Euler3

report :: (Show b) => String -> a -> [(String, a -> b)] -> IO ()
report title input solutions =
  putStr (unlines (title : ["  " ++ name ++ ": " ++ show (solve input) | (name, solve) <- solutions]))

main :: IO ()
main = do
  report "Problem 3" 600851475143 Euler3.solutions
  report "Problem 18" Euler18.triangle Euler18.solutions

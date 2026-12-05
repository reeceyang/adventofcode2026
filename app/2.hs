module Main where

import Data.List (sortBy)
import Data.List.Extra (trim)

main :: IO ()
main = part2

-- dist
-- obbvb
-- 14454
-- start: 0
-- 1-0=1, 1
-- 4-1+1=4, 4
-- (6+4-4)+4=10, 4
-- (5-4)+10=11, 5
-- (6+4-5)+11=16, 4

f :: (Int, Int) -> Int -> (Int, Int)
f (total, current) next = (total + (dist current next), next)

part1 :: IO ()
part1 = do
  fileContent <- readFile "inputs/2.txt"
  let program = map num $ trim fileContent
  let total = foldl f (0, 0) program
  print total

-- 14445
-- 4422
-- 415 -> 3 + 3 + 4
-- 541 -> 5 + 5 + 3
-- 54441

part2 :: IO ()
part2 = do
  fileContent <- readFile "inputs/2.txt"
  let program = sortBy (compareNum) $ map num $ trim fileContent
  let total = foldl f (0, 0) program
  print total

compareNum :: Int -> Int -> Ordering
compareNum 0 _ = LT
compareNum _ 0 = GT
compareNum a b = flip compare a b

num :: Char -> Int
num c | c == 'r' = 0
      | c == 'o' = 1
      | c == 'y' = 2
      | c == 'g' = 3
      | c == 'b' = 4
      | c == 'v' = 5
      | otherwise = error $ "invalid char: " ++ [c]

dist :: Int -> Int -> Int
dist current next | next > current = next - current
                  | otherwise      = 6 + next - current

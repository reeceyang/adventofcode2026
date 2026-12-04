module Main where

import Data.List (sortBy)

main :: IO ()
main = part2

part1 :: IO ()
part1 = do
  fileContent <- readFile "inputs/1.txt"
  let list = map num $ lines fileContent
  let freqs = unique $ reverse $ sortBy (\(a,_) (b,_) -> compare a b) $ map (\n -> (countFrequency list n, n)) list
  let (_, a) = head freqs
  let (_, b) = head $ tail freqs
  let (_, c) = head $ tail $ tail freqs
  print $ a * b * c


part2 :: IO ()
part2 = do
  fileContent <- readFile "inputs/1.txt"
  let list = map num $ lines fileContent
  let freqs = unique $ sortBy (\(a,_) (b,_) -> compare a b) $ map (\n -> (countFrequency list n, n)) list
  let (_, a) = head freqs
  let (_, b) = head $ tail freqs
  let (_, c) = head $ tail $ tail freqs
  print $ a * b * c

num :: [Char] -> Int
num = read

countFrequency :: [Int] -> Int -> Int
countFrequency list x = length $ filter (== x) list

unique :: Eq a => [a] -> [a]
unique [] = []
unique (x:xs) = x:unique (filter (/= x) xs)

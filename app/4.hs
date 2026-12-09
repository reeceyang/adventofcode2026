module Main where

import Data.List (find)
import Data.List.Extra (trim)
import Data.Maybe (fromJust)
import Data.Set (fromList)

fileName :: String
fileName = "inputs/4.txt"

main :: IO ()
main = part2

part1 :: IO ()
part1 = do
  fileContent <- readFile fileName
  let rows = lines $ trim fileContent
  let minRepeats = map minRepeat rows
  print $ sum minRepeats

instructionMatches :: String -> Int -> Int -> Bool
instructionMatches barcode n start = (length $ fromList $ filter (\c -> c /= '?') [barcode !! (start + i * n) | i <- [0 .. length barcode], start + i * n < length barcode]) <= 1

repeatWorks :: String -> Int -> Bool
repeatWorks barcode n = all (instructionMatches barcode n) [start | start <- [0 .. n - 1]]

minRepeat :: String -> Int
minRepeat barcode = fromJust $ find (repeatWorks barcode) [n | n <- [1 .. length barcode]]

part2 :: IO ()
part2 = do
  fileContent <- readFile fileName
  let barcode = filter (\c -> c /= '\n') $ trim fileContent
  print $ minRepeat barcode

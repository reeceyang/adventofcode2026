module Main where

import Data.List.Extra (trim)
import Data.Set (toList, fromList)

main :: IO ()
main = part2

part1 :: IO ()
part1 = do
  fileContent <- readFile "inputs/3.txt"
  let grid = lines $ trim fileContent
  let numRows = length grid
  let numCols = length $ grid!!0
  let possibleSquares = [((r, c), s) | r <- [0..numRows - 1],
                                       c <- [0..numCols - 1],
                                       s <- [1..min numRows numCols],
                                       r + s < numRows,
                                       c + s < numCols]
  print $ length $ filter (isSquare grid) possibleSquares

part2 :: IO ()
part2 = do
  fileContent <- readFile "inputs/3.txt"
  let grid = lines $ trim fileContent
  let numRows = length grid
  let numCols = length $ grid!!0
  let possibleSquares = toList $ fromList [((r, c), dr, dc) | r <- [0..numRows - 2],
                                       c <- [0..numCols - 2],
                                       dr <- [0..min numRows numCols],
                                       dc <- [0..min numRows numCols],
                                       r + dr + dc < numRows,
                                       c + dc < numCols,
                                       c - dr >= 0,
                                       dc /= 0]
  print $ length $ filter (isRotatedSquare grid) possibleSquares

isTree :: [[Char]] -> (Int, Int) -> Bool
isTree grid (row, col) = grid!!row!!col == '#'

isSquare :: [[Char]] -> ((Int, Int), Int) -> Bool
isSquare grid ((row, col), s) = all (isTree grid) [(row, col), (row + s, col), (row, col + s), (row + s, col + s)]

isRotatedSquare :: [[Char]] -> ((Int, Int), Int, Int) -> Bool
isRotatedSquare grid ((row, col), dr, dc) = all (isTree grid) [(row, col), (row + dr, col + dc), (row + dr + dc, col + dc - dr), (row + dc, col - dr)]

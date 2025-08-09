{-# LANGUAGE OverloadedStrings #-}

module Advent3 where

import Data.Attoparsec.Text as AT hiding (D)
import Data.Foldable (Foldable (foldl'))
import qualified Data.Map as M
import qualified Data.Text as T
import Data.Text.IO (readFile)
import Prelude hiding (readFile)
import Data.Either (fromRight)

type GridCoords = (Integer, Integer)

type HouseVisitCounter = M.Map GridCoords Integer

type GridState = (GridCoords, HouseVisitCounter)

data Direction
  = U
  | D
  | L
  | R
  deriving (Eq, Show)

data Instructions = Instructions
  { santa :: [Direction],
    roboSanta :: [Direction]
  }
  deriving (Show)

parseDirection :: AT.Parser Direction
parseDirection = AT.choice [up, down, left, right]
  where
    up = U <$ char '^'
    down = D <$ char 'v'
    left = L <$ char '<'
    right = R <$ char '>'

move :: GridCoords -> Direction -> GridCoords
move (x, y) d = case d of
  U -> (x, y + 1)
  D -> (x, y - 1)
  L -> (x - 1, y)
  R -> (x + 1, y)

foldCounter :: GridState -> Direction -> GridState
foldCounter (coords, oldMap) direction = (newCoords, newMap)
  where
    newCoords = move coords direction
    newMap = M.alter (Just . maybe 1 (+1)) newCoords oldMap

initialState :: GridState
initialState = (initialCoords, initialMap)
  where
    initialCoords = (0, 0)
    initialMap = M.singleton (0, 0) 1

getCounter :: [Direction] -> HouseVisitCounter
getCounter = snd . foldl' foldCounter initialState

getFileData :: IO T.Text
getFileData = readFile "data/input3.txt"

splitInstructions :: [Direction] -> Instructions
splitInstructions directions = Instructions evens odds where
  indexed :: [(Integer, Direction)]
  indexed = zip [0..] directions
  evens :: [Direction]
  evens = [d | (i, d) <- indexed, even i]
  odds :: [Direction]
  odds = [d | (i, d) <- indexed, odd i]

splitAtLeastOneHouses :: Instructions -> HouseVisitCounter
splitAtLeastOneHouses instructions = M.unionWith (+) santaHouses roboSantaHouses
  where
    santaHouses = getCounter . santa $ instructions
    roboSantaHouses = getCounter . roboSanta $ instructions

main :: IO ()
main = do
  textInput <- getFileData
  let directions = fromRight [] . parseOnly (AT.many1 parseDirection) $ textInput
  print . M.size . getCounter $ directions
  let instructions = splitInstructions directions
  print . M.size . splitAtLeastOneHouses $ instructions

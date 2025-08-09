{-# LANGUAGE OverloadedStrings #-}

module Advent1 where

import Data.List (findIndex)
import qualified Data.Text as T
import Data.Text.IO (readFile)
import Prelude hiding (readFile)
import qualified Data.Attoparsec.Text as AT
import Control.Applicative ((<|>))
import Data.Either (fromRight)
import Data.Foldable (foldl')

data Direction = Up | Down deriving (Eq, Show)

getFileData :: IO T.Text
getFileData = readFile "data/input1.txt"

parseText :: AT.Parser Direction
parseText = Up <$ AT.char '(' <|> Down <$ AT.char ')'

foldFloor :: Int -> Direction -> Int
foldFloor acc c =
  acc + case c of
    Up -> 1
    Down -> -1

getFloor :: [Direction] -> Int
getFloor = foldl' foldFloor 0

getBasementEntryIndex :: [Direction] -> Maybe Int
getBasementEntryIndex = findIndex (< 0) . scanl foldFloor 0

main :: IO ()
main = do
  textInput <- getFileData
  let directions = fromRight [] . AT.parseOnly (AT.many1 parseText) $ textInput
      endingFloor = getFloor directions
      basementIndex = getBasementEntryIndex directions
  print endingFloor
  print basementIndex

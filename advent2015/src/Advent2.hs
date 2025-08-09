{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NamedFieldPuns #-}

module Advent2 where

import Prelude hiding (readFile)
import qualified Data.Text as T
import Data.Text.IO (readFile)
import Data.Foldable (foldl')
import Data.Attoparsec.Text as AT
import Data.Either (fromRight)

data Box = Box {
  x :: !Int,
  y :: !Int,
  z :: !Int
} deriving (Eq, Show)

getSides :: Box -> [Int]
getSides Box{x,y,z} = [x * y, y * z, x * z]

getTotalArea :: Box -> Int
getTotalArea = (*2) . sum . getSides

getAreaSmallestSide :: Box -> Int
getAreaSmallestSide = minimum . getSides

getWrappingArea :: Box -> Int
getWrappingArea b = getTotalArea b + getAreaSmallestSide b

getFileData :: IO T.Text
getFileData = readFile "data/input2.txt"

parseBox :: AT.Parser Box
parseBox = Box <$> AT.decimal <* AT.char 'x' <*> AT.decimal <* AT.char 'x' <*> AT.decimal <* AT.endOfLine

getVolume :: Box -> Int
getVolume Box{x, y, z} = x * y * z

getSmallestPerimeter :: Box -> Int
getSmallestPerimeter Box{x,y,z} = perimeter x y `min` perimeter y z `min` perimeter x z where
  perimeter :: Int -> Int -> Int
  perimeter a b = 2 * (a + b)

getRibbonLength :: Box -> Int
getRibbonLength b = getVolume b + getSmallestPerimeter b

getPackingValues :: Box -> (Int, Int)
getPackingValues = (,) <$> getWrappingArea <*> getRibbonLength

getSums :: (Int, Int) -> (Int, Int) -> (Int, Int)
getSums (x, y) (x', y') = (x + x', y + y')

main :: IO ()
main = do
  textInput <- getFileData
  let boxes = fromRight [] . AT.parseOnly (AT.many1 parseBox) $ textInput
      packingValues = getPackingValues <$> boxes
      (areas, ribbonLengths) = foldl' getSums (0,0) packingValues
  print areas
  print ribbonLengths

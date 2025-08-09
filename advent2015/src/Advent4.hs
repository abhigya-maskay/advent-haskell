{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
module Advent4 where

import Crypto.Hash.MD5 as MD5
import Data.ByteString as Bs hiding (zip, pack, find)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (toLazyByteString, intDec)
import Data.List (find)
import Data.Maybe (fromMaybe)

initialKey :: Bs.ByteString
initialKey = "ckczppom"

data Prefix = FiveZero | SixZero

check4ZeroPrefix :: Bs.ByteString -> Bool
check4ZeroPrefix bs = Bs.index bs 0 == 0 && Bs.index bs 1 == 0

check5ZeroPrefix :: Bs.ByteString -> Bool
check5ZeroPrefix bs = Bs.index bs 2 < 16 && check4ZeroPrefix bs

check6ZeroPrefix :: Bs.ByteString -> Bool
check6ZeroPrefix bs = Bs.index bs 2 == 0 && check4ZeroPrefix bs

hasPrefix :: Prefix -> Int -> Bool
hasPrefix prefix = case prefix of
  FiveZero -> check5ZeroPrefix . getMD5
  SixZero -> check6ZeroPrefix . getMD5

getMD5 :: Int -> Bs.ByteString
getMD5 = hash . (initialKey <> ) . toStrict . toLazyByteString . intDec

findHashStartingWith :: Bs.ByteString -> [(Bs.ByteString, Bs.ByteString)] -> Maybe Bs.ByteString
findHashStartingWith prefix = fmap snd . find (BS.isPrefixOf prefix . fst)

main :: IO ()
main = do
  let firstVal = find (hasPrefix FiveZero) [0..]
  let secondVal = find (hasPrefix SixZero) [fromMaybe 1 firstVal..]
  print firstVal
  print secondVal

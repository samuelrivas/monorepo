{-# OPTIONS_GHC -Wall #-}

{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE DerivingVia         #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedLabels    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}

module Advent.Day5 where

import           Perlude

import           Control.Applicative  ((<|>))
import           Data.Advent          (Day (..))
import           Data.Coerce          (coerce)
import           Data.Functor         (($>))
import           Data.Hashable        (Hashable)
import           Data.HashSet         (HashSet)
import qualified Data.HashSet         as HashSet
import           Data.List            (permutations, subsequences)
import           Data.Maybe           (fromJust)
import           GHC.Generics         (Generic)
import           System.IO.Advent     (getInput, getParsedInput)
import           Text.Parsec          (anyChar, sepBy, skipMany, try)
import           Text.Parsec.Parselib (Parser, digitAsNum, literal,
                                       unsafeParseAll)

newtype Parsed = Buttons [Button]
  deriving Show via [Button]

data Button =
  NumberButton Int |
  TimesButton Int |
  DivButton Int |
  Arrow Int Int |
  Oct |
  Bksp
  deriving stock (Show, Generic, Eq)

instance Hashable Button

day :: Day
day = D5

rawInput :: IO Text
rawInput = getInput day

example :: Text
example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

parsedExample :: Parsed
parsedExample = fromJust $ unsafeParseAll parser example

parsedInput :: IO Parsed
parsedInput = getParsedInput day parser

parser :: Parser Parsed
parser = Buttons <$> parseButton `sepBy` literal " "

parseButton :: Parser Button
parseButton =
  literal "[" *> parseButtonContent <* literal "]"

parseButtonContent :: Parser Button
parseButtonContent =
  literal "bksp" $> Bksp <|>
  parseTimes <|>
  parseDiv <|>
  try parseArrow <|>
  literal "oct" $> Oct <|>
  NumberButton <$> digitAsNum

parseMod :: Num n => Text -> Parser n
parseMod prefix = literal prefix >> digitAsNum

parseTimes :: Parser Button
parseTimes = TimesButton <$> parseMod "*"

parseDiv :: Parser Button
parseDiv = DivButton <$> parseMod "/"

parseArrow ::Parser Button
parseArrow =
  Arrow <$>
  (digitAsNum <* literal "->") <*>
  digitAsNum

recombine :: [[a]] -> [a] -> [[a]]
recombine _ []    = []
recombine l (h:t) = ((h:) <$> l) ++ recombine l t

kPermutations :: (Ord n, Num n) => n -> [a] -> [[a]]
kPermutations n l =
  let
    f acc n' =
      if n' <= 0 then acc
      else
        f (acc ++ recombine acc l) (n' - 1)

  in
    f [[]] n

-- TODO Find a better name for this
perms :: [a] -> [[a]] -> [[a]]
perms l acc =
  let
    prepend x = (x:) <$> acc
  in
    concatMap prepend l

-- TODO Rework this, but it does what we want. Each element of the outer list is
-- a all the k-permutations with repetition of l, for a given k. We can probably
-- make this nicer zipping over k
allPerms :: [a] -> [[[a]]]
allPerms l =
  let
    f prev =
      prev : f (perms l prev)
  in
    f [[]]

allButtonSequences :: Parsed -> [[Button]]
allButtonSequences = concat . take 4 . allPerms . coerce

operate :: Button -> Int -> Int
operate (NumberButton n) disp = disp * 10 + n
operate (TimesButton n) disp  = disp * n
operate (DivButton n) disp    = disp `div` n
operate Bksp disp             = disp `div` 10
operate (Arrow a b) disp      = arrow (a, b) disp
operate Oct disp              = oct disp

process :: [Button] -> Int -> Int
process bs d =
  foldl' (flip operate) d bs

arrow :: (Int, Int) -> Int -> Int
arrow (a, b) n =
  let
    r = n `rem` 10
    r' = if r == a then b else r
  in
    if n < 10
    then r'
    else r' + 10 * arrow (a, b) (n `div` 10)

oct :: Int -> Int
oct n =
  if n < 8
  then n
  else n `rem` 8 + 10 * oct (n `div` 8)

solve1 :: Parsed -> ()
solve1 = const ()

solve2 :: Parsed -> ()
solve2 = const ()

main :: IO ()
main = do
  input <- getParsedInput day parser

  putStr "Solution 1: "
  print $ solve1 input

  putStr "Solution 2: "
  print $ solve2 input

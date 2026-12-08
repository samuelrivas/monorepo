-- TODO: Reimplement this as a tree solution. The current implementation works,
-- but is inefficient, we keep calculating steps that we know lead to visited
-- nodes (display values). If we treat this as a graph problem, where displays
-- are nodes and buttons are edges, we can solve the first part as a BSF scan,
-- and the second one as a full tree search

{-# OPTIONS_GHC -Wall #-}

{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE DerivingVia         #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedLabels    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}

module Advent.Day5 (
  main,
  example,
  parsedExample,
  rawInput,
  parsedInput,
  ) where

import           Perlude

import           Control.Applicative  ((<|>))
import           Data.Advent          (Day (..))
import           Data.Coerce          (coerce)
import           Data.Functor         (($>))
import           Data.Hashable        (Hashable)
import           Data.HashMap.Strict  (HashMap, foldlWithKey', unionWith)
import qualified Data.HashMap.Strict  as HashMap
import           Data.Maybe           (fromJust)
import           GHC.Generics         (Generic)
import           System.IO.Advent     (getInput, getParsedInput)
import           Text.Parsec          (sepBy, try)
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

operate :: Button -> Int -> Int
operate (NumberButton n) disp = disp * 10 + n
operate (TimesButton n) disp  = disp * n
operate (DivButton n) disp    = disp `div` n
operate Bksp disp             = disp `div` 10
operate (Arrow a b) disp      = arrow (a, b) disp
operate Oct disp              = oct disp

-- This is operate, but with the restriction that the result has 4 digits. When
-- overflowing the previous result is kept
operate4 :: Button -> Int -> Int
operate4 b x =
  let
    r = operate b x
  in
    if r > 9999 then x else r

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

shortest :: Foldable t => t a -> t a -> t a
shortest a b = if length a > length b then b else a

-- We want to preserve shorter sequences, just for aesthetics
mergeMemories ::
  HashMap Int [Button] -> HashMap Int [Button] -> HashMap Int [Button]
mergeMemories = unionWith shortest

-- Add button to all the sequences in memory
addPress :: HashMap Int [Button] -> Button -> HashMap Int [Button]
addPress memory button =
  let
    f mem disp bSeq =
      HashMap.insert (operate4 button disp) (button:bSeq) mem
  in
    foldlWithKey' f HashMap.empty memory

-- For each button in bs, add it to each of the sequences in memory.
--
-- If memory is [a, b] and [c, d], addPresses of [x, y] results in [x, a, b],
-- [x, c, d], [y, a, b] and [y, c, d]
addPresses :: [Button] -> HashMap Int [Button] -> HashMap Int [Button]
addPresses bs memory =
  let
    newMems = addPress memory <$> bs
  in
    foldl' mergeMemories memory newMems

-- All sequences of maximum n presses of any button in bs
seqsOfMaxPresses :: Int -> [Button] -> HashMap Int [Button]
seqsOfMaxPresses 0 _  = HashMap.singleton 0 []
seqsOfMaxPresses n bs = addPresses bs $ seqsOfMaxPresses (n - 1) bs

-- All possible sequences of presses of buttons in bs
allSeqs :: [Button] -> HashMap Int [Button]
allSeqs bs =
  let
    f mem =
      let
        mem' = addPresses bs mem
      in
        if mem == mem' then mem
        else f mem'
  in
    f $ HashMap.singleton 0 []

solve1 :: Parsed -> Int
solve1 = sum . HashMap.keys . seqsOfMaxPresses 3 . coerce

solve2 :: Parsed -> Int
solve2 = sum . HashMap.keys . allSeqs . coerce

main :: IO ()
main = do
  input <- getParsedInput day parser

  putStr "Solution 1: "
  print $ solve1 input

  putStr "Solution 2: "
  print $ solve2 input

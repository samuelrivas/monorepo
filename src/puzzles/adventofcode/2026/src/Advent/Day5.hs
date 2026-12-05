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
import           Data.Functor         (($>))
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
  deriving stock (Show, Generic)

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

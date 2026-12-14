{-# OPTIONS_GHC -Wall #-}

{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NoFieldSelectors    #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedLabels    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}

module Advent.Day7 (
  main,
  example,
  parsedExample,
  rawInput,
  parsedInput,
  ) where

import           Perlude

import           Control.Applicative       ((<|>))
import           Control.Lens              (_1, assign, at, modifying, over,
                                            set, use, view)
import           Control.Monad.Reader      (MonadReader, ReaderT, runReaderT)
import           Control.Monad.State       (StateT, runStateT)
import           Control.Monad.State.Class (MonadState)
import           Control.Monad.Trans.Class (lift)
import           Control.Monad.Trans.Maybe (MaybeT (..))
import           Data.Advent               (Day (..))
import           Data.Bidim                (Coord, plus)
import           Data.Hashable             (Hashable)
import           Data.HashMap.Strict       (HashMap)
import qualified Data.HashMap.Strict       as HashMap
import           Data.Maybe                (fromJust)
import           Data.Text                 (intercalate)
import           GHC.Generics              (Generic)
import           System.IO.Advent          (getInput, getParsedInput)
import           Text.Parsec               (anyChar, skipMany, upper)
import           Text.Parsec.Parselib      (Parser, digitsAsNum, linesOf,
                                            literal, num, text, text1,
                                            unsafeParseAll)

data Instruction = Instruction {
  location  :: Location,
  reference :: Reference
} deriving stock (Show, Generic)

newtype Location = Location Text
  deriving newtype (Show, Eq, Hashable)

data Reference = At Coord |
  From Coord Location |
  Between Location Location
  deriving stock (Show)

type Parsed = [Instruction]

type Memory = HashMap Location Coord
type Locations = HashMap Location Reference

class MonadMemory k v m where
  remember :: k -> v -> m ()
  recall :: k -> m (Maybe v)

class MonadParsed m where
  reference :: Location -> m (Maybe Reference)

-- In a real world scenario we would define our app state independently of the
-- app monad to support running it in IO for real and pure for testing, but
-- since we are dealing with elves, we can just believe that the world is pure
-- and live with only one app monad that dodges IO entirely
newtype AppT m a = AppT {
  unAppT :: ReaderT Locations (StateT Memory m) a
  }
  deriving stock (Generic)
  deriving newtype (Functor, Applicative, Monad, MonadReader Locations, MonadState Memory)

runAppT :: Monad m => AppT m a -> Locations -> Memory -> m (a, Memory)
runAppT app ls mem =
  let
    r = view #unAppT app
    s = runReaderT r ls
  in runStateT s mem

instance Monad m => MonadMemory Location Coord (AppT m) where
  remember l = assign (at l) . Just
  recall l = use (at l)

instance Monad m => MonadParsed (AppT m) where
  reference l = view (at l)

day :: Day
day = D7

rawInput :: IO Text
rawInput = getInput day

example :: Text
example = intercalate "\n" [
  "A is at 10606,13707",
  "B is +17,-161 from A",
  "C is -91,+60 from D",
  "E is at 10379,13888",
  "G is +0,-0 from H",
  "SHOVEL is between F and C",
  "F is at 9960,13817",
  "D is between E and B"
  ]

parsedExample :: Parsed
parsedExample = fromJust $ unsafeParseAll parser example

parsedInput :: IO Parsed
parsedInput = getParsedInput day parser

parser :: Parser Parsed
parser = linesOf parseInstruction

parseInstruction :: Parser Instruction
parseInstruction =
  Instruction <$>
  (parseLocation <* literal " is ") <*>
  parseReference

parseReference :: Parser Reference
parseReference = parseAt <|> parseBetween <|> parseFrom

parseAt :: Parser Reference
parseAt = literal "at " >> At <$> parseCoord

parseFrom :: Parser Reference
parseFrom =
  From <$>
  parseCoord <*>
  (literal " from " *> parseLocation)

parseBetween :: Parser Reference
parseBetween =
  Between <$>
  (literal "between " *> parseLocation) <*>
  (literal " and " *> parseLocation)

parseLocation :: Parser Location
parseLocation = Location <$> text1 upper

parseCoord :: Parser Coord
parseCoord =
  (,) <$>
  num <* literal "," <*>
  num

storeLocation :: Location -> Reference -> Locations -> Locations
storeLocation l r = set (at l) $ Just r

makeLocations :: [Instruction] -> Locations
makeLocations is =
  let
    toTuple = (,) <$> view #location <*> view #reference
  in
    HashMap.fromList $ toTuple <$> is

getCoord ::
  (Monad m, MonadMemory Location Coord m, MonadParsed m) => Location -> m (Maybe Coord)
getCoord l =
  runMaybeT $ recallLocation l

recallLocation :: MonadMemory Location a m => Location -> MaybeT m a
recallLocation = MaybeT . recall

findLocation :: (Monad m, MonadParsed m) => Location -> MaybeT m Coord
findLocation l =
  MaybeT $ do
  reference l >>= \case
    Just (At c) -> pure (Just c)
    _ -> pure Nothing

solveReference ::
  (Monad m, MonadMemory Location Coord m, MonadParsed m) =>
  Reference -> m (Maybe Coord)
solveReference (At c) = pure (Just c)
solveReference (From c l) =
  do
    c' <- solveLocation l
    pure (plus c <$> c')
solveReference (Between c1 c2) = undefined

solveLocation ::
  (Monad m, MonadMemory Location Coord m, MonadParsed m) =>
  Location -> m (Maybe Coord)
solveLocation = undefined

runWithInstructions :: Monad m => AppT m a -> Parsed -> m (a, Memory)
runWithInstructions x p = runAppT x (makeLocations p) (HashMap.empty)

evalWithInstructions :: Monad m => AppT m a -> Parsed -> m a
evalWithInstructions x p = view _1 <$> runWithInstructions x p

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

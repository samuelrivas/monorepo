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

import           Control.Applicative       (Alternative, empty, (<|>))
import           Control.Lens              (_1, assign, at, both, modifying,
                                            over, set, use, view)
import           Control.Monad.Reader      (MonadReader, ReaderT, runReaderT)
import           Control.Monad.State       (StateT, runStateT)
import           Control.Monad.State.Class (MonadState)
import           Control.Monad.Trans.Class (MonadTrans, lift)
import           Control.Monad.Trans.Maybe (MaybeT (..))
import           Data.Advent               (Day (..))
import           Data.Bidim                (Coord, plus)
import           Data.Functor.Identity     (runIdentity)
import           Data.Hashable             (Hashable)
import           Data.HashMap.Strict       (HashMap)
import qualified Data.HashMap.Strict       as HashMap
import           Data.HashSet              (HashSet)
import qualified Data.HashSet              as HashSet
import           Data.Maybe                (fromJust)
import           Data.Text                 (intercalate)
import           Fmt                       ((+|), (+||), (|+), (||+))
import           GHC.Generics              (Generic)
import           System.IO.Advent          (getInput, getParsedInput)
import           Text.Parsec               (anyChar, skipMany, upper)
import           Text.Parsec.Parselib      (Parser, digitsAsNum, linesOf,
                                            literal, num, text, text1,
                                            unsafeParseAll)

data Instruction = Instruction {
  location  :: Location,
  reference :: Reference
} deriving stock (Show, Generic, Eq)

instance Hashable Instruction

newtype Location = Location Text
  deriving newtype (Show, Eq, Hashable)

data Reference = At Coord |
  From Coord Location |
  Between Location Location
  deriving stock (Show, Eq, Generic)

instance Hashable Reference

type Parsed = [Instruction]

type Memory = HashMap Location Coord
type Locations = HashMap Location (HashSet Reference)

class MonadMemory k v m where
  remember :: k -> v -> m ()
  recall :: k -> m (Maybe v)

class MonadParsed m where
  reference :: Location -> m (Maybe (HashSet Reference))

instance (Monad m, MonadMemory k v m) => MonadMemory k v (MaybeT m) where
  remember k v = lift $ remember k v
  recall k = lift $ recall k

instance (Monad m, MonadParsed m) => MonadParsed (MaybeT m) where
  reference l = lift $ reference l

-- In a real world scenario we would define our app state independently of the
-- app monad to support running it in IO for real and pure for testing, but
-- since we are dealing with elves, we can just believe that the world is pure
-- and live with only one app monad that dodges IO entirely
newtype AppT m a = AppT {
  unAppT :: ReaderT Locations (StateT Memory m) a
  }
  deriving stock (Generic)
  deriving newtype (Functor, Applicative, Monad, MonadReader Locations, MonadState Memory, Alternative)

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
storeLocation l = HashMap.insertWith (HashSet.union) l . HashSet.singleton

makeLocations :: [Instruction] -> Locations
makeLocations is =
  let
    toTuple i = (view #location i, HashSet.singleton $ view #reference i)
  in
    HashMap.fromListWith HashSet.union $ toTuple <$> is

-- recallLocation :: (Monad m, Alternative m, MonadMemory Location a m) => Location -> m a
-- recallLocation l = recall l >>= maybe empty pure

-- solveReference ::
--   (Monad m, MonadMemory Location Coord m, MonadParsed m, Alternative m) =>
--   Location -> Reference -> m Coord
-- solveReference _ (At c)          = pure c
-- solveReference _ (From c1 l)      =
--   do
--     c2 <- solveLocation l
--     pure $ plus c1 c2
-- solveReference _ (Between l1 l2) =
--   do
--     c1 <- solveLocation l1
--     c2 <- solveLocation l2
--     pure $ over both (`div` 2) (plus c1 c2)

-- solveLocation ::
--   (Monad m,
--    MonadParsed m,
--    MonadMemory Location Coord m,
--    Alternative m) =>
--   Location -> m Coord
-- solveLocation l =
--   do
--     r <- reference l >>= maybe empty pure
--     c <- solveReference l r
--     remember l c
--     pure c

-- findLocation ::
--   (Monad m, Alternative m, MonadParsed m, MonadMemory Location Coord m) =>
--   Location -> m Coord
-- findLocation l =
--   recallLocation l <|> solveLocation l

-- runWithInstructions :: Monad m => AppT m a -> Parsed -> m (a, Memory)
-- runWithInstructions x p = runAppT x (makeLocations p) (HashMap.empty)

-- evalWithInstructions :: Monad m => AppT m a -> Parsed -> m a
-- evalWithInstructions x p = view _1 <$> runWithInstructions x p

-- showCoord :: Coord -> Text
-- showCoord (x, y) = "" +|| x ||+ "," +|| y ||+ ""

-- shovel :: Location
-- shovel = Location "SHOVEL"

-- giantX :: Location
-- giantX = Location "X"

-- solve1 :: Parsed -> Text
-- solve1 parsed =
--   let
--     maybeC = runIdentity $ evalWithInstructions (runMaybeT . solveLocation $ shovel) parsed
--   in
--     showCoord . fromJust $ maybeC

-- solve2 :: Parsed -> Text
-- solve2 parsed =
--   let
--     maybeC = runIdentity $ evalWithInstructions (runMaybeT . solveLocation $ giantX) parsed
--   in
--     showCoord . fromJust $ maybeC

solve1 :: Parsed -> Text
solve1 = const "no solution"

solve2 :: Parsed -> Text
solve2 = const "no solution"

main :: IO ()
main = do
  input <- getParsedInput day parser

  putStr "Solution 1: "
  putStrLn $ solve1 input

  -- We are resetting the memory here, but is fast enough
  putStr "Solution 2: "
  putStrLn $ solve2 input

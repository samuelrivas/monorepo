{-# OPTIONS_GHC -Wall #-}

{-# LANGUAGE DerivingStrategies    #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedLabels      #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TupleSections         #-}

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
                                            over, set, use, uses, view)
import           Control.Monad.MonadSearch (MonadSearch (..))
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
import           Data.List                 (uncons)
import           Data.List.NonEmpty        (NonEmpty)
import           Data.Maybe                (catMaybes, fromJust)
import           Data.String               (IsString)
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
  deriving newtype (Show, Eq, Hashable, IsString)

data Reference = At Coord |
  From Coord Location |
  Between Location Location
  deriving stock (Show, Eq, Generic)

instance Hashable Reference

type Parsed = [Instruction]

type Locations = HashMap Location (HashSet Reference)

data AppState = AppState {
  solved :: HashMap Location Coord,
  target :: Location,
  stack  :: [Location]
  }
  deriving stock (Show, Generic)

-- In a real world scenario we would define our app state independently of the
-- app monad to support running it in IO for real and pure for testing, but
-- since we are dealing with elves, we can just believe that the world is pure
-- and live with only one app monad that dodges IO entirely
newtype AppT m a = AppT {
  unAppT :: ReaderT Locations (StateT AppState m) a
  }
  deriving stock (Generic)
  deriving newtype (Functor, Applicative, Monad, MonadReader Locations, MonadState AppState, Alternative)

runAppT :: Monad m => AppT m a -> Locations -> AppState -> m (a, AppState)
runAppT app ls mem =
  let
    r = view #unAppT app
    s = runReaderT r ls
  in runStateT s mem

initialState :: Location -> AppState
initialState target = AppState HashMap.empty target []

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

inferred :: Instruction -> [Instruction]
inferred i =
  case view #reference i of
    From c l ->
      [Instruction l (From (over both negate c) (view #location i))]
    _ -> []

addInferred :: [Instruction] -> [Instruction]
addInferred = concatMap (\i -> i : inferred i)

instructionToTuple :: Instruction -> (Location, HashSet Reference)
instructionToTuple i = (view #location i, HashSet.singleton $ view #reference i)

makeLocations :: Parsed -> Locations
makeLocations =
  HashMap.fromListWith HashSet.union . fmap instructionToTuple . addInferred

canSolve :: MonadState AppState m => Reference ->
  m (Either  [Location] Coord)
canSolve (At c) = pure $ Right c
canSolve (From c l) =
  do
    c' <- use (#solved . at l)
    pure $ maybe (Left [l]) Right (plus c <$> c')
canSolve (Between l1 l2) =
  do
    c1 <- use (#solved . at l1)
    c2 <- use (#solved . at l2)
    let pending = catMaybes . fmap unJust $ [(c1, l1), (c2, l2)]
    pure $ maybe (Left pending) Right (midPoint <$> c1 <*> c2)

-- TODO: What's the right way of doing this?
unJust :: (Maybe b, a) -> Maybe a
unJust (Just a, _)  = Nothing
unJust (Nothing, a) = Just a

midPoint :: Coord -> Coord -> Coord
midPoint c1 c2 = over both (`div` 2) $ plus c1 c2

isAt :: Reference -> Bool
isAt (At _) = True
isAt _      = False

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

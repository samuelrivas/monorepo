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

import           Control.Applicative             (Alternative, empty, (<|>))
import           Control.Lens                    (_1, _2, _Just, assign, at,
                                                  both, modifying, over, set,
                                                  use, uses, view)
import           Control.Monad                   (unless, when)
import           Control.Monad.MonadEmit         (runEmitIdentity,
                                                  runEmitIdentityT)
import           Control.Monad.MonadSearch       (MonadSearch)
import           Control.Monad.MonadSearch.Astar (AstarConfig, mkConfig,
                                                  searchAstarT)
import           Control.Monad.Reader            (MonadReader, Reader, ReaderT,
                                                  runReaderT)
import           Control.Monad.State             (StateT, runStateT)
import           Control.Monad.State.Class       (MonadState)
import           Control.Monad.Trans.Class       (MonadTrans, lift)
import           Control.Monad.Trans.Maybe       (MaybeT (..))
import           Control.Monad.Trans.Reader      (runReader)
import           Data.Advent                     (Day (..))
import           Data.Bidim                      (Coord, plus)
import           Data.Foldable                   (fold, traverse_)
import           Data.Functor                    (void)
import           Data.Functor.Identity           (runIdentity)
import           Data.Hashable                   (Hashable)
import           Data.HashMap.Strict             (HashMap)
import qualified Data.HashMap.Strict             as HashMap
import           Data.HashSet                    (HashSet)
import qualified Data.HashSet                    as HashSet
import           Data.List                       (uncons)
import           Data.List.NonEmpty              (NonEmpty)
import           Data.Maybe                      (catMaybes, fromJust)
import           Data.Metrics                    (Metrics)
import           Data.String                     (IsString)
import           Data.Text                       (intercalate)
import           Fmt                             ((+|), (+||), (|+), (||+))
import           GHC.Generics                    (Generic)
import           GHC.Stack                       (HasCallStack)
import           System.IO.Advent                (getInput, getParsedInput)
import           Text.Parsec                     (anyChar, skipMany, upper)
import           Text.Parsec.Parselib            (Parser, digitsAsNum, linesOf,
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
  Between Location Location |
  RevBetween Location Location -- Inverse of between, this is a virtual
                               -- reference inferred from Betweens. A having
                               -- RevBetween B C as reference means that B is
                               -- Between C A. That is you extend a line
                               -- starting from B and passing through C
  deriving stock (Show, Eq, Generic)

instance Hashable Reference

-- Either is solved with s, or remains unsolved requiring r. The order of the
-- arguments follows that of Either, but the <> operation short-circuits success
data IsSolved r s =
  Solved s |
  Unsolved r
  deriving stock (Generic, Show)

instance Semigroup r => Semigroup (IsSolved r s) where
  Solved x <> _              = Solved x
  _ <> Solved x              = Solved x
  Unsolved y1 <> Unsolved y2 = Unsolved $ y1 <> y2

instance Monoid r => Monoid (IsSolved r s) where
  mempty = Unsolved mempty

type Parsed = [Instruction]

type Locations = HashMap Location (HashSet Reference)

data AppState = AppState {
  solved :: HashMap Location Coord,
  stack  :: [Location]
  }
  deriving stock (Show, Generic)

data Node = Node {
  path   :: [Location],
  solved :: HashMap Location Coord,
  cost   :: Int
  }
  deriving stock (Generic, Show, Eq)

instance Hashable Node

-- In a real world scenario we would define our app state independently of the
-- app monad to support running it in IO for real and pure for testing, but
-- since we are dealing with elves, we can just believe that the world is pure
-- and live with only one app monad that dodges IO entirely
newtype AppT m a = AppT {
  unAppT :: ReaderT Locations (StateT AppState m) a
  }
  deriving stock (Generic)
  deriving newtype (Functor, Applicative, Monad, MonadReader Locations, MonadState AppState, Alternative)

data SearchNode = SearchNode {
  stack  :: [Instruction],
  solved :: Locations
  }
  deriving stock (Generic, Eq, Show)

runAppT :: Monad m => AppT m a -> Locations -> AppState -> m (a, AppState)
runAppT app ls mem =
  let
    r = view #unAppT app
    s = runReaderT r ls
  in runStateT s mem

evalAppT  :: Monad m => AppT m a -> Locations -> AppState -> m a
evalAppT app ls mem = (view _1) <$> runAppT app ls mem

initialState :: AppState
initialState = AppState HashMap.empty []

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
  let
    l = view #location i
  in
  case view #reference i of
    From c l' ->
      [Instruction l' (From (negateCoord c) l)]
    Between l1 l2 ->
      [Instruction l2 (RevBetween l1 l),
       Instruction l1 (RevBetween l2 l)]
    _ -> []

addInferred :: [Instruction] -> [Instruction]
addInferred = concatMap (\i -> i : inferred i)

instructionToTuple :: Instruction -> (Location, HashSet Reference)
instructionToTuple i = (view #location i, HashSet.singleton $ view #reference i)

makeLocations :: Parsed -> Locations
makeLocations =
  HashMap.fromListWith HashSet.union . fmap instructionToTuple . addInferred

canSolve ::
  MonadState AppState m => Reference -> m (IsSolved [Location] Coord)
canSolve (At c) = pure $ Solved c
canSolve (From c l) =
  do
    c' <- use (#solved . at l)
    pure $ maybe (Unsolved [l]) Solved (plus c <$> c')
canSolve (Between l1 l2) =
  do
    c1 <- use (#solved . at l1)
    c2 <- use (#solved . at l2)
    let pending = catMaybes . fmap unJust $ [(c1, l1), (c2, l2)]
    pure $ maybe (Unsolved pending) Solved (midPoint <$> c1 <*> c2)
canSolve (RevBetween l1 l2) =
  do
    c1 <- use (#solved . at l1)
    c2 <- use (#solved . at l2)
    let pending = catMaybes . fmap unJust $ [(c1, l1), (c2, l2)]
    pure $ maybe (Unsolved pending) Solved (extendRight <$> c1 <*> c2)

canSolve' ::
  Reference -> Reader (HashMap Location Coord) (IsSolved [Location] Coord)
canSolve' (At c) = pure $ Solved c
canSolve' (From c l) =
  do
    c' <- view (at l)
    pure $ maybe (Unsolved [l]) Solved (plus c <$> c')
canSolve' (Between l1 l2) =
  do
    c1 <- view (at l1)
    c2 <- view (at l2)
    let pending = catMaybes . fmap unJust $ [(c1, l1), (c2, l2)]
    pure $ maybe (Unsolved pending) Solved (midPoint <$> c1 <*> c2)
canSolve' (RevBetween l1 l2) =
  do
    c1 <- view (at l1)
    c2 <- view (at l2)
    let pending = catMaybes . fmap unJust $ [(c1, l1), (c2, l2)]
    pure $ maybe (Unsolved pending) Solved (extendRight <$> c1 <*> c2)

trySolve :: HashMap Location Coord -> Reference -> Maybe Coord
trySolve _ (At c)      = pure c
trySolve ls (From c l) = plus c <$> view (at l) ls
trySolve ls (Between l1 l2) = midPoint <$>  view (at l1) ls <*> view (at l2) ls
trySolve ls (RevBetween l1 l2) = extendRight <$> view (at l1) ls <*> view (at l2) ls

canSolves ::
  MonadState AppState m => [Reference] -> m (IsSolved [Location] Coord)
canSolves = fmap fold . traverse canSolve

mergeCanSolve ::
  Either [Locations] Coord ->
  Either [Locations] Coord ->
  Either [Locations] Coord
mergeCanSolve (Right c) _           = Right c
mergeCanSolve _ (Right c)           = Right c
mergeCanSolve (Left ls1) (Left ls2) = Left $ ls1 ++ ls2

unconsThrow :: HasCallStack => [a] -> (a, [a])
unconsThrow = maybe (error "Can't uncons non empty list") id . uncons

popNext :: MonadState AppState m => m Location
popNext =
  do
    (h, t) <- uses #stack unconsThrow
    assign #stack t
    pure h

isStackEmpty :: MonadState AppState m => m Bool
isStackEmpty = uses #stack null

getReferences :: MonadReader Locations m => Location -> m (HashSet Reference)
getReferences l =
  view (at l) >>= \case
  Just rs -> pure rs
  Nothing -> error $ "Cannot locate references for " +|| l ||+ ""

getLocation :: MonadState AppState m => Location -> m (Maybe Coord)
getLocation l = use (#solved . at l)

-- This is obviously inefficient, but we don't really need a "seen" set to avoid
-- traversing the stack for this problem
pushStack :: MonadState AppState m => Location -> m ()
pushStack l =
  do
    st <- use #stack
    unless (elem l st) $ modifying #stack (l:)

-- Either solves and memoizes the head or substitutes it by its dependencies
processHead :: (MonadState AppState m, MonadReader Locations m) => m ()
processHead =
  do
    st <- use #stack
    l <- popNext
    rs <- getReferences l
    canSolves (HashSet.toList rs) >>= \case
      Solved x -> modifying #solved $ HashMap.insert l x
      Unsolved r ->
        do
          traverse_ pushStack (l:r)

          -- This is a hack, but there are traps in the input and we are not
          -- controlling for loops, so if we hit a trap, we just backtrack
          stuck <- uses #stack (== st)
          when stuck (void popNext)

-- Keeps processing until the stack is empty
--
-- We are assuming no loops here. As the instructions don't specify how to solve
-- them, we assume that the solution doesn't have infinite loops.
--
-- a more generic implementation needs to remember which locations we have
-- already visited
runStack :: (MonadState AppState m, MonadReader Locations m) => m ()
runStack =
  isStackEmpty >>= \case
  True -> pure ()
  False -> processHead >> runStack

-- TODO: What's the right way of doing this?
unJust :: (Maybe b, a) -> Maybe a
unJust (Just a, _)  = Nothing
unJust (Nothing, a) = Just a

midPoint :: Coord -> Coord -> Coord
midPoint c1 c2 = over both (`div` 2) $ plus c1 c2

negateCoord :: Coord -> Coord
negateCoord = over both negate

extendRight :: Coord -> Coord -> Coord
extendRight c1 c2 = c2 `plus` c2 `plus` (negateCoord c1)

shovel :: Location
shovel = "SHOVEL"

giantX :: Location
giantX = "X"

stateWithTarget :: Location -> AppState
stateWithTarget l = set #stack [l] initialState

showCoord :: Coord -> Text
showCoord (x, y) = "" +|| x ||+ "," +|| y ||+ ""

astarConfig :: Locations -> AstarConfig Int Node (HashSet Node) Locations
astarConfig = mkConfig heuristic cost explode isGoal rememberNode seenNode

heuristic :: Node -> Reader Locations Int
heuristic = pure . length . view #path

cost :: Node -> Reader Locations Int
cost = pure . view #cost

isGoal :: Node -> Reader Locations Bool
isGoal = pure . null . view #path

rememberNode :: HashSet Node -> Node -> Reader Locations (HashSet Node)
rememberNode n =  pure <$> flip HashSet.insert n

explode :: Node -> Reader Locations [Node]
explode n =
  let
    l = headThrow $ view #path n
  in do
    rs <- getReferences l
    pure $ explodeReferences n rs

explodeReferences :: Node -> HashSet Reference -> [Node]
explodeReferences n = catMaybes . fmap (explodeMaybe n) . HashSet.toList


-- TODO: Tidy this up
explodeMaybe :: Node -> Reference -> Maybe Node
explodeMaybe n r =
  case flip runReader (view #solved n) (canSolve' r) of
    Solved c ->
      -- Pop the node and add the solved location
      let
        (h, t) = unconsThrow $ view #path n
      in
        Just $
        set #path t $
        over #solved (HashMap.insert h c) $
        over #cost (+1) $
        n
    Unsolved ls ->
      -- Push the pending nodes
      let
        ls' = filter (not . (`elem` (view #path n))) ls
      in
        if null ls' then Nothing
        else
          Just $
          over #path (ls' ++) $
          over #cost (+1) $
          n

seenNode :: (HashSet Node) -> Node -> Reader Locations Bool
seenNode nodes node = pure $ HashSet.member node nodes

initialNode :: Location -> Node
initialNode target = Node [target] HashMap.empty 0

headThrow :: HasCallStack => [a] -> a
headThrow = view _1 . unconsThrow

tailThrow :: HasCallStack => [a] -> [a]
tailThrow = view _2 . unconsThrow

-- solve :: Location -> Parsed -> Text
-- solve target p =
--   let
--     sol = runIdentity $
--       evalAppT
--       (runStack >> getLocation target)
--       (makeLocations p) (stateWithTarget target)
--   in
--     case sol of
--       Just c  -> showCoord c
--       Nothing -> "no solution"

solve :: Location -> Parsed -> Text
solve target p =
  let
    (result, ()) =
      runEmitIdentity @(Metrics Int Int) $
      searchAstarT (astarConfig $ makeLocations p)
      (initialNode target)
      HashSet.empty
  in
    case result >>= view (#solved . at target) of
      Just c  -> showCoord c
      Nothing -> "No solution"

solve1 :: Parsed -> Text
solve1 = solve shovel

solve2 :: Parsed -> Text
solve2 = solve giantX


main :: IO ()
main = do
  input <- getParsedInput day parser

  putStr "Solution 1: "
  putStrLn $ solve1 input

  putStr "Solution 2: "
  putStrLn $ solve2 input

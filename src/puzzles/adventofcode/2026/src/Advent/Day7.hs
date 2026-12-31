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

-- Part 1 can be solved recursively solving each reference. Part 2 is way more
-- involved: I tried adding different direct inferences from the existing
-- references, but it always gets stuck. A search based implementation grew
-- quite complicated and still gets stuck. I suspect that this needs a generic
-- equation solver, check Gaussian elimination if you want to re-take this one
--
-- The original part 1 solution was much faster, the time on the new one is
-- dominated by the search of equivalent location comparing Between
-- references. It has no effect on either part, part 1 were solvable without it
-- and part 2 is still unsolvable with it.
module Advent.Day7 (
  main,
  example,
  parsedExample,
  rawInput,
  parsedInput,
  ) where

import           Perlude
import qualified Prelude

import           Control.Applicative             (Alternative, empty, (<|>))
import           Control.Lens                    (_1, _2, _Just, asIndex,
                                                  assign, at, both, filtered,
                                                  itraverse, itraversed, ix,
                                                  modifying, over, preview, set,
                                                  toListOf, use, uses, view)
import           Control.Monad                   (unless, when)
import           Control.Monad.MonadEmit         (MonadEmit, runEmitIdentity,
                                                  runEmitIdentityT)
import           Control.Monad.MonadSearch       (MonadSearch, step)
import           Control.Monad.MonadSearch.Astar (AstarConfig, AstarT, mkConfig,
                                                  peekBest, runInAstarT,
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
import           Data.Coerce                     (coerce)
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
} deriving stock (Generic, Eq)

instance Hashable Instruction

instance Show Instruction where
  show i = "" +|| (view #location i) ||+ ":" +|| (view #reference i) ||+ ""

newtype Location = Location Text
  deriving newtype (Eq, Ord, Hashable, IsString)

instance Show Location where
  show = unpack . coerce

data Reference = At Coord |
  From Coord Location |
  Between Location Location |
  RevBetween Location Location -- Inverse of between, this is a virtual
                               -- reference inferred from Betweens. A having
                               -- RevBetween B C as reference means that B is
                               -- Between C A. That is you extend a line
                               -- starting from B and passing through C
  deriving stock (Eq, Generic)

instance Show Reference where
  show (At c)             = Prelude.show c
  show (Between l1 l2)    = "(" +|| l2 ||+ ",," +|| l1 ||+ ")"
  show (RevBetween l1 l2) = "(" +|| l1 ||+ "," +|| l2 ||+ ",)"
  show (From c l)         = "(" +|| c ||+ "-" +|| l ||+ ")"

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
  open   :: HashMap Location [Instruction], -- (Location, dependencies)
  path   :: [Instruction], -- Not strictly needed, but useful for debugging
  solved :: HashMap Location Coord,
  cost   :: Int,
  goal   :: Location
  }
  deriving stock (Generic, Show, Eq)

instance Hashable Node

data NodeMemory = NodeMemory {
  open   :: HashMap Location [Instruction],
  solved :: HashMap Location Coord
  }
  deriving stock (Generic, Show, Eq)

instance Hashable NodeMemory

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

inferEquality :: Instruction -> Instruction -> [(Location, Location)]
inferEquality i1 i2 | i1 == i2 = []
inferEquality i1 i2 =
  let
    r1 = view #reference i1
    r2 = view #reference i2
  in
    case (r1, r2) of
      (Between l1 l2, Between l3 l4) ->
        equalities (view #location i1, l1, l2) (view #location i2, l3, l4)
      _ -> []

-- TODO: there must be a better way of doing this
equalities ::
  (Location, Location, Location) ->
  (Location, Location, Location) ->
  [(Location, Location)]
equalities (l1, l2, l3) (l1', l2', l3') =
  if l1 == l1' && l2 == l2' then [(l3, l3')]
  else if l1 == l1' && l2 == l3' then [(l3, l2')]
  else if l1 == l1' && l2' == l3 then [(l3', l2)]

  else if l2 == l2' && l3 == l3' then [(l1, l1')]
  else if l2 == l3' && l3 == l2' then [(l1, l1')]

  else []

findEqualities :: [Instruction] -> Instruction -> [(Location, Location)]
findEqualities is i = concatMap (inferEquality i) is

allEqualities :: [Instruction] -> HashMap Location Location
allEqualities is =
  HashMap.fromList $ cannonicalize <$> concatMap (findEqualities is) is

cannonicalize :: (Location, Location) -> (Location, Location)
cannonicalize (a, b) = if a > b then (b, a) else (a, b)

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
addInferred is = concatMap (\i -> i : inferred i) is

instructionToTuple :: Instruction -> (Location, HashSet Reference)
instructionToTuple i = (view #location i, HashSet.singleton $ view #reference i)

makeLocations :: Parsed -> Locations
makeLocations p =
  let
    p' = rewriteEqual p
  in
    HashMap.fromListWith HashSet.union . fmap instructionToTuple . addInferred $ p'

rewriteEqual :: [Instruction] -> [Instruction]
rewriteEqual is =
  let
    eqs = allEqualities is
    rewrite l = maybe l id (view (at l) eqs)
    f (From c l)         = From c (rewrite l)
    f (Between l1 l2)    = Between (rewrite l1) (rewrite l2)
    f (RevBetween l1 l2) = RevBetween (rewrite l1) (rewrite l2)
    f r                  = r
  in
    over #location rewrite .
    over #reference f
    <$> is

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

getInstructions :: MonadReader Locations m => Location -> m (HashSet Instruction)
getInstructions l = HashSet.map (Instruction l) <$> getReferences l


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

astarConfig :: Locations -> AstarConfig Int Node (HashSet NodeMemory) Locations
astarConfig = mkConfig heuristic cost explode isGoal rememberNode seenNode

heuristic :: Node -> Reader Locations Int
heuristic = pure . HashMap.size . view #open

cost :: Node -> Reader Locations Int
cost = pure . view #cost

isGoal :: Node -> Reader Locations Bool
isGoal n = pure $ HashMap.member (view #goal n) (view #solved n)

rememberNode :: HashSet NodeMemory -> Node -> Reader Locations (HashSet NodeMemory)
rememberNode ns n =  pure $ HashSet.insert (nodeToMemory n) ns

explode :: Node -> Reader Locations [Node]
explode n = maybe (pure []) (explodeLocation n) (takeElement . view #open $ n)

takeElement :: HashMap k v -> Maybe (k, v)
takeElement = headMaybe . HashMap.toList

headMaybe :: [a] -> Maybe a
headMaybe (h:_) = Just h
headMaybe []    = Nothing

explodeLocation :: Node -> (Location, [Instruction]) -> Reader Locations [Node]
explodeLocation n (l, deps) =
  let
    baseNode =
      over #open (HashMap.delete l) .
      over #cost (+1) $
      n
  in
    view (at l) >>= \case
    Nothing -> pure [] -- we got to a location without references
    Just refs -> pure $ explodeRef l deps baseNode <$> HashSet.toList refs

explodeRef :: Location -> [Instruction] -> Node -> Reference -> Node
explodeRef l deps n r =
  let
    i = Instruction l r
    newDeps = i:deps
    baseNode = over #path (i:) $ n
  in
    case runReader (canSolve' r) (view #solved n) of
      Solved c ->
        let
          n' =
            over #solved (HashMap.insert l c) $
            baseNode
        in
          updateSolved n' deps

      Unsolved ls -> insertOpen baseNode ls newDeps

updateSolved :: Node -> [Instruction] -> Node
updateSolved n is =
  let
    f solved i =
      case runReader (canSolve' $ view #reference i) solved of
        Solved c   -> HashMap.insert (view #location i) c solved
        Unsolved _ -> solved
    solved' = foldl' f (view #solved n) is
  in
    set #solved solved' n

insertOpen :: Node -> [Location] -> [Instruction] -> Node
insertOpen n ls deps =
  if all (viable n deps) ls
  then over #open (HashMap.union $ HashMap.fromList ((,deps) <$> ls)) n
  else set #open HashMap.empty n

viable :: Node -> [Instruction] -> Location -> Bool
viable n deps l =
  let
    solved = view #solved n
  in
    HashMap.member l solved || (not . elem l . toListOf (traverse . #location) $ deps)

seenNode :: (HashSet NodeMemory) -> Node -> Reader Locations Bool
seenNode nodes node = pure $ HashSet.member (nodeToMemory node) nodes

nodeToMemory :: Node -> NodeMemory
nodeToMemory n = NodeMemory (view #open n) (view #solved n)

initialNode :: Location -> Node
initialNode l =
  Node
  (HashMap.singleton l [])
  []
  HashMap.empty
  0
  l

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

-- TODO solve how to unwrap MonadEmit
solve :: Location -> Parsed -> Text
solve target p =
  let
    locations = makeLocations p
    (result, ()) =
      runEmitIdentity @(Metrics Int Int) $
      searchAstarT (astarConfig locations)
      (initialNode target)
      HashSet.empty
  in
    case preview (_Just . #solved . ix target) result of
      Just c  -> showCoord c
      Nothing -> "No solution"

debugSolve :: Location -> Parsed -> IO ()
debugSolve target = debugSolveFrom (initialNode target)

debugSolveFrom :: Node -> Parsed -> IO ()
debugSolveFrom node p =
  let
    locations = makeLocations p
  in
      void . runEmitIdentityT @(Metrics Int Int) $
      runInAstarT (debugSteps locations)
      (astarConfig locations)
      node
      HashSet.empty

debugSteps ::
  (MonadIO m, MonadEmit (Metrics Int Int) m) =>
  Locations -> AstarT Int Node (HashSet NodeMemory) Locations () m ()
debugSteps locations =
 let
    getHeuristic = flip runReader locations . heuristic
    getExploded =  flip runReader locations . explode
  in do
    peekBest >>= \case
      Nothing -> putStrLn "No more nodes"
      Just node ->
        do
          let
            exploded = getExploded node
          status <- step
          print status
          putStrLn "=========================================="
          putStrLn $ showDebugNode node
          putStrLn $ "h:" +|| getHeuristic node ||+ ""
          putStrLn $ "c:" +|| view #cost node ||+ ""
          putStrLn ""
          putStrLn "Explodes in:"
          putStrLn   "---------"
          traverse_ putStr . fmap (showExploded node) $ exploded
          putStrLn "Press enter"
          void getLine
          debugSteps locations

showDebugNode :: Node -> Text
showDebugNode n =
  unlines [
  "open:" +|| toListOf (#open . itraversed . asIndex) n ||+ "",
  "path:" +|| view #path n ||+ "",
  "solved:" +|| view #solved n ||+ ""
  ]

showExploded :: Node -> Node -> Text
showExploded parent n =
  unlines [
  "new open:" +|| HashMap.difference (view #open n) (view #open parent) ||+ "",
  "path head:" +|| (headThrow $ view #path n) ||+ "",
  "---------"
  ]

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

{-# OPTIONS_GHC -Wall #-}

{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE LambdaCase             #-}
{-# LANGUAGE NoImplicitPrelude      #-}

module Control.Monad.MonadSearch (
  MonadSearch (..),
  SearchStatus (..),
  search,
  step
  ) where

import           Perlude

import           Control.Monad (filterM, unless)

-- | The current state of the search process.
data SearchStatus node =
  -- | A goal node hasn't been found and there aren't more nodes to search.
  Failed |
  -- | A goal node hasn't been found, but there are more nodes to search.
  Exploring |
  -- | 'node' is a target node.
  Found node
  deriving Show

-- | Monad to support stepping through a search space defined by search nodes.
class Monad m => MonadSearch node m | m -> node where
  -- | Return the next search node.
  popNode :: m (Maybe node)
  -- | Push a search node to be popped later. The order of popping is not
  -- specified.
  pushNode :: node -> m ()
  -- | Whether a node has already been seen (and processed).
  -- processed again.
  seenNode :: node -> m Bool
  -- | Test whether a node is a goal (target node).
  goalNode :: node -> m Bool
  -- | Mark node as seen. Seen nodes will not be processed again.
  markSeen :: node -> m ()
  -- | Generate a list of nodes to visit as a result of processing 'node'.
  explode :: node -> m [node]

-- | Use 'popNode' to get a new node. If it succeeds, test it with
-- 'goalNode'. If it is not a goal, and 'seenNode' is false, run 'explode' and
-- 'pushNode' on all unseen nodes.
step :: MonadSearch node m => m (SearchStatus node)
step =
  popNode >>= \case
    Just node -> checkNode node
    Nothing   -> pure Failed

checkNode :: MonadSearch node m => node -> m (SearchStatus node)
checkNode node =
  goalNode node >>= \case
    True -> pure $ Found node
    False -> do
      seen <- seenNode node
      unless seen $ explode node >>= pushNodes
      markSeen node
      pure Exploring

pushNodes :: MonadSearch node m => [node] -> m ()
pushNodes nodes = filterSeen nodes >>= mapM_ pushNode

-- Not necessary, but can save quite some memory
--
-- TODO evaluate the trade off between CPU and saved memory here
filterSeen :: MonadSearch node m => [node] -> m [node]
filterSeen = filterM (fmap not . seenNode)

-- | Run 'step' until reaching a goal node or running out of search nodes.
search :: MonadSearch node m => m (Maybe node)
search = step >>= \case
  Found node -> pure $ Just node
  Failed     -> pure Nothing
  Exploring  -> search

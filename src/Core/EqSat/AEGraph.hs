{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- | Cranelift-style acyclic e-graph (aegraph) engine.

Follows Chris Fallin's aegraph design for Cranelift (PLDI 2023 / Cranelift
e-graph RFC):

1. Strictly acyclic append-only DAG: every t'ValId' references only strictly
   smaller t'ValId's, guaranteeing topological order by construction.
2. Persistent union nodes ('AEUnion'): equivalence classes are represented as
   immutable DAG nodes pointing backward to earlier t'ValId's, with no global
   destructive union-find or rebuilding phase.
3. Scoped GVN (value numbering): a lexical scope map shares identical pure
   operations in dominating scopes without violating control-flow dominance.
4. Eager directional rewriting: rewrite rules fire at node-construction time
   as smart constructors, creating 'AEUnion' nodes when multiple equivalent
   representations compete on cost.
5. Single-pass bottom-up extraction: because the graph is strictly acyclic,
   minimum-cost extraction runs in one linear pass @0 .. n-1@ with no fixpoint
   iteration.
-}
module Core.EqSat.AEGraph (
    ValId (..),
    AENode (..),
    AEStats (..),
    AEGraph,
    emptyAEGraph,
    aeStats,
    aeNodeCount,
    aeLookupNode,
    aePushScope,
    aePopScope,
    addLeaf,
    addLeafKeyed,
    addOp,
    addUnion,
    addOpWithRules,
    extractAll,
    extractBest,
) where

import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.IntMap.Strict qualified as IntMap
import Data.List (minimumBy)
import Data.Ord (comparing)
import GHC.Generics (Generic)

{- Note [Strictly acyclic topological invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every node inserted into 'AEGraph' receives the next strictly increasing
'ValId'. Every child of 'AEOp' and both operands of 'AEUnion' must already
exist in the arena, so every edge points strictly backward (@child < parent@).

Because no cycles can form:
  * 'extractAll' computes optimal costs in one ascending sweep over 'IntMap'
    keys without fixed-point iteration.
  * Scoped GVN can be saved and restored in O(1) across lexical or case
    branches simply by pushing/popping the persistent 'HashMap' scope stack.
-}

-- | Topological identifier of a value node in an t'AEGraph'.
newtype ValId = ValId {unValId :: Int}
    deriving (Eq, Ord, Show, Generic)

instance Hashable ValId

-- | Node stored in the append-only acyclic arena.
data AENode op leaf
    = AELeaf !leaf
    | AEOp !op ![ValId]
    | AEUnion !ValId !ValId
    deriving (Eq, Ord, Show)

-- | Counters collected during elaboration for diagnostics and benchmarking.
data AEStats = AEStats
    { aesLeaves :: !Int
    , aesOps :: !Int
    , aesGvnHits :: !Int
    , aesRewrites :: !Int
    , aesUnions :: !Int
    }
    deriving (Eq, Show)

emptyAEStats :: AEStats
emptyAEStats = AEStats 0 0 0 0 0

-- | Key for scoped GVN lookup of pure operations and keyed leaves.
data GvnKey op
    = GvnOp !op ![ValId]
    | GvnLeaf !Int
    deriving (Eq, Generic)

instance (Hashable op) => Hashable (GvnKey op)

-- | Acyclic e-graph arena with a persistent scoped GVN stack.
data AEGraph op leaf = AEGraph
    { aeNodes :: !(IntMap.IntMap (AENode op leaf))
    , aeNextId :: !Int
    , aeScopes :: ![HashMap.HashMap (GvnKey op) ValId]
    , aeStatsField :: !AEStats
    }

-- | Empty acyclic e-graph with one root GVN scope.
emptyAEGraph :: AEGraph op leaf
emptyAEGraph =
    AEGraph
        { aeNodes = IntMap.empty
        , aeNextId = 0
        , aeScopes = [HashMap.empty]
        , aeStatsField = emptyAEStats
        }

-- | Statistics collected by the acyclic e-graph.
aeStats :: AEGraph op leaf -> AEStats
aeStats = aeStatsField

-- | Total number of nodes (leaves, ops, and persistent unions) in the arena.
aeNodeCount :: AEGraph op leaf -> Int
aeNodeCount = aeNextId

-- | Look up the node stored at a t'ValId'.
aeLookupNode :: ValId -> AEGraph op leaf -> Maybe (AENode op leaf)
aeLookupNode (ValId i) g = IntMap.lookup i (aeNodes g)

-- | Push a child GVN scope (inheriting dominating entries) when entering a branch or lambda.
aePushScope :: AEGraph op leaf -> AEGraph op leaf
aePushScope g = case aeScopes g of
    cur : rest -> g{aeScopes = cur : cur : rest}
    [] -> g{aeScopes = [HashMap.empty]}

-- | Pop the current GVN scope when leaving a branch or lambda.
aePopScope :: AEGraph op leaf -> AEGraph op leaf
aePopScope g = case aeScopes g of
    _ : rest@(_ : _) -> g{aeScopes = rest}
    _ -> g

allocNode :: AENode op leaf -> AEGraph op leaf -> (ValId, AEGraph op leaf)
allocNode node g =
    let i = aeNextId g
        vid = ValId i
     in (vid, g{aeNodes = IntMap.insert i node (aeNodes g), aeNextId = i + 1})

-- | Insert a leaf value into the arena.
addLeaf :: leaf -> AEGraph op leaf -> (ValId, AEGraph op leaf)
addLeaf lf g0 =
    let (vid, g1) = allocNode (AELeaf lf) g0
        st = aeStatsField g1
     in (vid, g1{aeStatsField = st{aesLeaves = aesLeaves st + 1}})

-- | Insert a leaf with a GVN key so identical variables or literals share one t'ValId' in scope.
addLeafKeyed :: (Hashable op) => Int -> leaf -> AEGraph op leaf -> (ValId, AEGraph op leaf)
addLeafKeyed leafKey lf g0 =
    let key = GvnLeaf leafKey
        curScope = case aeScopes g0 of
            s : _ -> s
            [] -> HashMap.empty
     in case HashMap.lookup key curScope of
            Just existing -> (existing, g0)
            Nothing ->
                let (vid, g1) = addLeaf lf g0
                    scopes' = case aeScopes g1 of
                        s : rest -> HashMap.insert key vid s : rest
                        [] -> [HashMap.singleton key vid]
                 in (vid, g1{aeScopes = scopes'})

-- | Insert a pure operation with scoped GVN deduplication.
addOp :: (Hashable op) => op -> [ValId] -> AEGraph op leaf -> (ValId, AEGraph op leaf)
addOp op args g0 =
    let key = GvnOp op args
        curScope = case aeScopes g0 of
            s : _ -> s
            [] -> HashMap.empty
     in case HashMap.lookup key curScope of
            Just existing ->
                let st = aeStatsField g0
                 in (existing, g0{aeStatsField = st{aesGvnHits = aesGvnHits st + 1}})
            Nothing ->
                let (vid, g1) = allocNode (AEOp op args) g0
                    scopes' = case aeScopes g1 of
                        s : rest -> HashMap.insert key vid s : rest
                        [] -> [HashMap.singleton key vid]
                    st = aeStatsField g1
                 in ( vid
                    , g1
                        { aeScopes = scopes'
                        , aeStatsField = st{aesOps = aesOps st + 1}
                        }
                    )

-- | Create a persistent union node joining two already-constructed t'ValId's.
addUnion :: ValId -> ValId -> AEGraph op leaf -> (ValId, AEGraph op leaf)
addUnion a b g0
    | a == b = (a, g0)
    | otherwise =
        let (vid, g1) = allocNode (AEUnion a b) g0
            st = aeStatsField g1
         in (vid, g1{aeStatsField = st{aesUnions = aesUnions st + 1}})

{- | Smart constructor: insert @op args@ with scoped GVN, then eagerly apply
directional rewrite rules. Each rule inspects @(op, args, g)@ and returns
@Just (altValId, g')@ to attach an equivalent alternative via 'AEUnion'.
-}
addOpWithRules ::
    (Hashable op) =>
    [op -> [ValId] -> AEGraph op leaf -> Maybe (ValId, AEGraph op leaf)] ->
    op ->
    [ValId] ->
    AEGraph op leaf ->
    (ValId, AEGraph op leaf)
addOpWithRules rules op args g0 =
    let (baseId, g1) = addOp op args g0
     in foldl' applyRule (baseId, g1) rules
  where
    applyRule (curId, g) ruleFn =
        case ruleFn op args g of
            Nothing -> (curId, g)
            Just (altId, g')
                | altId == curId -> (curId, g')
                | otherwise ->
                    let (uId, g'') = addUnion curId altId g'
                        st = aeStatsField g''
                     in (uId, g''{aeStatsField = st{aesRewrites = aesRewrites st + 1}})

{- | Single-pass bottom-up extraction in strict topological order (@0 .. n-1@).
Returns a map from every t'ValId' to @(minCost, bestRebuiltValue)@.
-}
extractAll ::
    (Ord cost) =>
    (leaf -> (cost, out)) ->
    (op -> [(cost, out)] -> (cost, out)) ->
    AEGraph op leaf ->
    IntMap.IntMap (cost, out)
extractAll onLeaf onOp g =
    IntMap.foldlWithKey' step IntMap.empty (aeNodes g)
  where
    step acc i = \case
        AELeaf lf -> IntMap.insert i (onLeaf lf) acc
        AEOp op args ->
            case traverse (\(ValId c) -> IntMap.lookup c acc) args of
                Nothing -> acc
                Just childVals -> IntMap.insert i (onOp op childVals) acc
        AEUnion (ValId a) (ValId b) ->
            case (IntMap.lookup a acc, IntMap.lookup b acc) of
                (Just va, Just vb) ->
                    IntMap.insert i (minimumBy (comparing fst) [va, vb]) acc
                (Just va, Nothing) -> IntMap.insert i va acc
                (Nothing, Just vb) -> IntMap.insert i vb acc
                (Nothing, Nothing) -> acc

-- | Extract the minimum-cost representation of a single root t'ValId'.
extractBest ::
    (Ord cost) =>
    (leaf -> (cost, out)) ->
    (op -> [(cost, out)] -> (cost, out)) ->
    AEGraph op leaf ->
    ValId ->
    Maybe (cost, out)
extractBest onLeaf onOp g (ValId i) = IntMap.lookup i (extractAll onLeaf onOp g)

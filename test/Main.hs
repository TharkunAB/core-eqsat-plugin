{-# LANGUAGE DeriveGeneric #-}

module Main (main) where

import Data.Hashable (Hashable)
import GHC.Generics (Generic)

import AEGraphTarget (
    aeAddZero,
    aeBoxedInt,
    aeBoxedWord,
    aeCancelSelf,
    aeConstFold,
    aeDoubleNot,
    aeListAlgebra,
    aeListFusionLen,
    aeListFusionMap,
    aeScopedGvn,
    aeStrengthMul2,
    aeWordArith,
 )
import Core.EqSat.AEGraph (
    AEStats (..),
    ValId (..),
    addLeaf,
    addLeafKeyed,
    addOp,
    addOpWithRules,
    addUnion,
    aeNodeCount,
    aePopScope,
    aePushScope,
    aeStats,
    emptyAEGraph,
    extractBest,
 )

data ToyOp = Add | Mul
    deriving (Eq, Ord, Show, Generic)

instance Hashable ToyOp

assert :: String -> Bool -> IO ()
assert label ok
    | ok = pure ()
    | otherwise = error ("Assertion failed: " ++ label)

testEngine :: IO ()
testEngine = do
    -- 1. Scoped GVN deduplicates inside a scope and isolates sibling scopes.
    let (xId, g1) = addLeafKeyed 1 "x" emptyAEGraph
        (xId2, g2) = addLeafKeyed 1 "x" g1
        (sum1, g3) = addOp Add [xId, xId] g2
        (sum2, g4) = addOp Add [xId, xId] g3
    assert "keyed leaf deduplicates" (xId == xId2)
    assert "pure op deduplicates in same scope" (sum1 == sum2)
    assert "GVN hit recorded" (aesGvnHits (aeStats g4) == 1)

    let gChild = aePushScope g4
        (yId, gChild1) = addLeaf "y" gChild
        (childOp, gChild2) = addOp Mul [xId, yId] gChild1
        gPopped = aePopScope gChild2
        (parentOp, gPopped1) = addOp Mul [xId, yId] gPopped
    assert "child scope GVN does not leak to parent" (childOp /= parentOp)
    assert "topological ValIds increase strictly" (unValId parentOp > unValId childOp)

    -- 2. Persistent union + cost-guided single-pass extraction.
    let (twoId, g5) = addLeaf "2" gPopped1
        mulRule op [a, b] g
            | op == Mul, b == twoId = Just (addOp Add [a, a] g)
            | otherwise = Nothing
        mulRule _ _ _ = Nothing
        (rootId, g6) = addOpWithRules [mulRule] Mul [xId, twoId] g5
        (sameUnion, g7) = addUnion rootId rootId g6
        onLeaf s = (1 :: Int, s)
        onOp Add [(_, a), (_, b)] = (2 + 1 + 1, "(" ++ a ++ " + " ++ b ++ ")")
        onOp Mul [(_, a), (_, b)] = (5 + 1 + 1, "(" ++ a ++ " * " ++ b ++ ")")
        onOp _ _ = (99, "?")
    assert "self-union is a no-op" (sameUnion == rootId && aeNodeCount g7 == aeNodeCount g6)
    assert "rewrite created union" (aesRewrites (aeStats g7) == 1 && aesUnions (aeStats g7) == 1)
    assert
        "extractBest chooses lower-cost strength-reduced form"
        (extractBest onLeaf onOp g7 rootId == Just (4, "(x + x)"))

main :: IO ()
main = do
    -- 1. Pure AEGraph engine invariants
    testEngine

    -- 2. CorePlugin -dcore-lint verified runtime equivalence checks
    assert "aeAddZero" (aeAddZero 7 == 14)
    assert "aeCancelSelf" (aeCancelSelf 99 == 0)
    assert "aeStrengthMul2" (aeStrengthMul2 11 == 44)
    assert "aeConstFold" (aeConstFold == 42)
    assert "aeWordArith" (aeWordArith 9 == 18)
    assert "aeBoxedInt" (aeBoxedInt 10 == 22)
    assert "aeBoxedWord" (aeBoxedWord 10 == 17)
    assert "aeDoubleNot True" (aeDoubleNot True)
    assert "aeDoubleNot False" (not (aeDoubleNot False))
    assert "aeScopedGvn True" (aeScopedGvn 5 True == 24)
    assert "aeScopedGvn False" (aeScopedGvn 5 False == 0)
    assert "aeListFusionMap" (aeListFusionMap [1, 2, 3] == [3, 5, 7])
    assert "aeListFusionLen" (aeListFusionLen [1, 2, 3, 4] == 4)
    assert "aeListAlgebra" (aeListAlgebra [10, 20, 30] == [10, 20, 30])

    putStrLn "core-eqsat-plugin-test: ALL PASSED"

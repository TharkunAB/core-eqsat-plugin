{-# LANGUAGE MagicHash #-}
{-# OPTIONS_GHC -dcore-lint -fplugin=Core.EqSat.Plugin -fplugin-opt=Core.EqSat.Plugin:stats #-}

{- | Target module compiled with the extended Cranelift-style acyclic e-graph
CorePlugin and @-dcore-lint@ to verify Core type safety, AST size reduction,
and runtime equivalence across unboxed Int#/Word#, boxed Int/Word, Bool,
scoped GVN, and list fusion.
-}
module AEGraphTarget (
    aeAddZero,
    aeCancelSelf,
    aeStrengthMul2,
    aeConstFold,
    aeWordArith,
    aeBoxedInt,
    aeBoxedWord,
    aeDoubleNot,
    aeScopedGvn,
    aeListFusionMap,
    aeListFusionLen,
    aeListAlgebra,
) where

import GHC.Exts (Int (I#), Word (W#), minusWord#, plusWord#, timesWord#, (*#), (+#), (-#))

aeAddZero :: Int -> Int
aeAddZero (I# x) = I# ((x +# 0#) +# (0# +# (x *# 1#)))

aeCancelSelf :: Int -> Int
aeCancelSelf (I# x) = I# (((x +# 0#) -# (x *# 1#)) +# (x *# 0#))

aeStrengthMul2 :: Int -> Int
aeStrengthMul2 (I# x) = I# ((x *# 2#) +# (2# *# x))

aeConstFold :: Int
aeConstFold = I# ((3# +# 4#) *# (10# -# 4#))

aeWordArith :: Word -> Word
aeWordArith (W# w) = W# (((w `plusWord#` 0##) `timesWord#` 2##) `minusWord#` (w `minusWord#` w))

aeBoxedInt :: Int -> Int
aeBoxedInt x = ((x + 0) * 1) + ((x - x) + (3 * 4))

aeBoxedWord :: Word -> Word
aeBoxedWord w = ((w + 0) * 1) + (w * 0) + (2 + 5)

aeDoubleNot :: Bool -> Bool
aeDoubleNot b = not (not (not (not b)))

aeScopedGvn :: Int -> Bool -> Int
aeScopedGvn (I# x) flag =
    let a = (x +# 1#) *# 2#
     in case flag of
            True -> I# (a +# ((x +# 1#) *# 2#))
            False -> I# ((x +# 1#) -# (x +# 1#))

aeListFusionMap :: [Int] -> [Int]
aeListFusionMap xs = map id (map (+ 1) (map (* 2) xs))

aeListFusionLen :: [Int] -> Int
aeListFusionLen xs = length (map (+ 1) (map (* 2) xs))

aeListAlgebra :: [Int] -> [Int]
aeListAlgebra xs = reverse (reverse ([] ++ (xs ++ [])))

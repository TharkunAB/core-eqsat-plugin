{-# LANGUAGE MagicHash #-}

{- | Synthetic benchmark workload for measuring compile-time and Core AST
size impact of "Core.EqSat.Plugin" under -O0 and -O1.
-}
module AEGraphBench (
    unboxedChain1,
    unboxedChain2,
    unboxedChain3,
    unboxedChain4,
    unboxedChain5,
    wordChain1,
    wordChain2,
    wordChain3,
    boxedIntChain1,
    boxedIntChain2,
    boxedIntChain3,
    boxedIntChain4,
    boxedWordChain1,
    boxedWordChain2,
    boolLogic1,
    boolLogic2,
    scopedGvn1,
    scopedGvn2,
    scopedGvn3,
    listPipeline1,
    listPipeline2,
    listPipeline3,
    listPipeline4,
    listPipeline5,
) where

import GHC.Exts (Int (I#), Word (W#), minusWord#, plusWord#, timesWord#, (*#), (+#), (-#))

unboxedChain1 :: Int -> Int
unboxedChain1 (I# x) = I# ((((x +# 0#) *# 1#) +# ((0# +# x) *# 2#)) -# (x -# x))

unboxedChain2 :: Int -> Int -> Int
unboxedChain2 (I# x) (I# y) =
    I# (((x +# 0#) *# 2#) +# ((y *# 1#) +# 0#) +# ((x *# 0#) +# (y -# y)))

unboxedChain3 :: Int -> Int
unboxedChain3 (I# x) =
    I# ((((x +# 1#) *# 2#) +# ((x +# 1#) *# 2#)) +# ((3# +# 4#) *# (10# -# 4#)))

unboxedChain4 :: Int -> Int -> Int
unboxedChain4 (I# x) (I# y) =
    I# ((((x +# y) +# 0#) *# 1#) -# ((x +# y) *# 0#) +# ((2# *# x) +# (y *# 2#)))

unboxedChain5 :: Int -> Int
unboxedChain5 (I# x) =
    I# (((x *# 2#) *# 2#) +# ((x -# 0#) +# (0# +# x)) -# (x -# x))

wordChain1 :: Word -> Word
wordChain1 (W# w) = W# (((w `plusWord#` 0##) `timesWord#` 2##) `minusWord#` (w `minusWord#` w))

wordChain2 :: Word -> Word -> Word
wordChain2 (W# a) (W# b) =
    W# (((a `timesWord#` 1##) `plusWord#` (b `timesWord#` 0##)) `plusWord#` (2## `timesWord#` b))

wordChain3 :: Word -> Word
wordChain3 (W# w) =
    W# ((((w `plusWord#` 1##) `timesWord#` 2##) `plusWord#` (3## `timesWord#` 4##)) `minusWord#` 0##)

boxedIntChain1 :: Int -> Int
boxedIntChain1 x = ((x + 0) * 1) + ((x - x) + (3 * 4)) + (0 + (x * 0))

boxedIntChain2 :: Int -> Int -> Int
boxedIntChain2 x y = ((x + 0) + (y * 1)) + ((x - 0) - (x - 0)) + (10 * 5)

boxedIntChain3 :: Int -> Int
boxedIntChain3 x = (((x + 0) * 1) - 0) + (((2 + 3) * (4 + 5)) + (x * 0))

boxedIntChain4 :: Int -> Int -> Int -> Int
boxedIntChain4 x y z = ((x + 0) * 1) + ((y * 1) + 0) + ((z - 0) + (z - z))

boxedWordChain1 :: Word -> Word
boxedWordChain1 w = ((w + 0) * 1) + (w * 0) + (2 + 5)

boxedWordChain2 :: Word -> Word -> Word
boxedWordChain2 a b = ((a * 1) + (0 + b)) + ((a * 0) + (3 * 7))

boolLogic1 :: Bool -> Bool
boolLogic1 b = not (not (not (not (not (not b)))))

boolLogic2 :: Bool -> Bool -> Bool
boolLogic2 a b = if not (not a) then not (not (not (not b))) else not (not b)

scopedGvn1 :: Int -> Bool -> Int
scopedGvn1 (I# x) flag =
    let a = (x +# 1#) *# 2#
     in case flag of
            True -> I# (a +# ((x +# 1#) *# 2#))
            False -> I# ((x +# 1#) -# (x +# 1#))

scopedGvn2 :: Int -> Int -> Bool -> Int
scopedGvn2 (I# x) (I# y) flag =
    let s = (x +# y) +# 0#
     in case flag of
            True -> I# ((s *# 2#) +# (((x +# y) +# 0#) *# 2#))
            False -> I# (s -# ((x +# y) +# 0#))

scopedGvn3 :: Int -> Int -> Int
scopedGvn3 (I# x) (I# y) =
    let p = (x *# 1#) +# (y *# 1#)
     in I# (p +# ((x *# 1#) +# (y *# 1#)) +# (p -# p))

listPipeline1 :: [Int] -> [Int]
listPipeline1 xs = map id (map (+ 1) (map (* 2) (map id xs)))

listPipeline2 :: [Int] -> Int
listPipeline2 xs = length (map (+ 10) (map (* 3) (map id xs)))

listPipeline3 :: [Int] -> [Int]
listPipeline3 xs = reverse (reverse ([] ++ (xs ++ [])))

listPipeline4 :: [Int] -> [Int]
listPipeline4 xs = map (* 2) (map (+ 1) (reverse (reverse (xs ++ []))))

listPipeline5 :: [Int] -> Int
listPipeline5 xs = length (map (+ 1) (reverse (reverse ([] ++ xs))))

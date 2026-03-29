{-# LANGUAGE DerivingStrategies #-}

module Exec.SimpleJit.Ast
  ( ShiftSpec (..),
    BFOptCommand (..),
    BFOptProgram,
    optimizeProgram
  )
where

import Parse (BFProgram, BFCommand(..))

data BFOptCommand
  = OptLoop ![BFOptCommand]
  | OptShift !ShiftSpec
  | OptFusedPlusTillZeroLoop !Int
  | OptPlus !Int
  | OptReadInput
  | OptWriteOutput
  deriving stock (Eq, Show)

type BFOptProgram = [BFOptCommand]

optimizeProgram :: BFProgram -> BFOptProgram
optimizeProgram = go []
  where
    go :: BFOptProgram -> BFProgram -> BFOptProgram
    go acc [] = reverse acc
    go acc (Loop p : ps) = go (optimizeLoopProgram (optimizeProgram p) : acc) ps
    go acc (ShiftRight : ps) = mergeShift (specShift 1 (ShiftSpec 0 0 0)) acc ps
    go acc (ShiftLeft : ps) = mergeShift (specShift (-1) (ShiftSpec 0 0 0)) acc ps
    go acc (Increment : ps) = mergePlus 1 acc ps
    go acc (Decrement : ps) = mergePlus (-1) acc ps
    go acc (ReadInput : ps) = go (OptReadInput : acc) ps
    go acc (WriteOutput : ps) = go (OptWriteOutput : acc) ps

    mergeShift :: ShiftSpec -> BFOptProgram -> BFProgram -> BFOptProgram
    mergeShift spec acc (ShiftRight : ps) = mergeShift (specShift 1 spec) acc ps
    mergeShift spec acc (ShiftLeft : ps) = mergeShift (specShift (-1) spec) acc ps
    mergeShift spec acc ps = go (OptShift spec : acc) ps

    mergePlus :: Int -> BFOptProgram -> BFProgram -> BFOptProgram
    mergePlus n acc (Increment : ps) = mergePlus (n + 1) acc ps
    mergePlus n acc (Decrement : ps) = mergePlus (n - 1) acc ps
    mergePlus n acc ps = go (OptPlus n : acc) ps

    optimizeLoopProgram :: BFOptProgram -> BFOptCommand
    optimizeLoopProgram [OptPlus n] = OptFusedPlusTillZeroLoop n
    optimizeLoopProgram ps = OptLoop ps

data ShiftSpec = ShiftSpec
  { offset :: !Int,
    leftEdge :: !Int,
    rightEdge :: !Int
  }
  deriving stock (Eq, Show)

specShift :: Int -> ShiftSpec -> ShiftSpec
specShift n (ShiftSpec o1 l r) = let o2 = o1 + n in ShiftSpec o2 (min o2 l) (max o2 r)

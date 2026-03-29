{-# LANGUAGE ConstraintKinds #-}

module Exec.SimpleJit.Common
  ( ptrAlign,
    cellAlign,
    i32Lit,
    i64Lit,
    MonadLLVM,
  )
where

import Data.Int (Int32)
import Data.Word (Word32)
import Foreign (Ptr, Storable (alignment), nullPtr)
import LLVM.AST.Operand (Operand)
import LLVM.IRBuilder.Constant (int32, int64)
import LLVM.IRBuilder.Module (MonadModuleBuilder)
import LLVM.IRBuilder.Monad (MonadIRBuilder)

type MonadLLVM m =
  ( MonadIRBuilder m,
    MonadModuleBuilder m
  )

ptrAlign :: Word32
ptrAlign = fromIntegral (alignment (nullPtr :: Ptr Int32))

cellAlign :: Word32
cellAlign = 4

i32Lit :: Int -> Operand
i32Lit n = int32 (fromIntegral (fromIntegral n :: Int32))

i64Lit :: Int -> Operand
i64Lit n = int64 (fromIntegral n)

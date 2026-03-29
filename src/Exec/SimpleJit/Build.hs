{-# LANGUAGE OverloadedStrings #-}

module Exec.SimpleJit.Build (emitProgram) where

import Exec.SimpleJit.Ast (BFOptCommand (..), BFOptProgram, ShiftSpec (..))
import Exec.SimpleJit.Common (MonadLLVM, cellAlign, i32Lit, i64Lit)
import Exec.SimpleJit.Runtime (loadCurPtr, loadTapeBegin, loadTapeEnd, storeCurPtr, loadPanicFn, loadWriteFn, loadReadFn)
import LLVM.AST (Operand, Name)
import qualified LLVM.AST.IntegerPredicate as IP
import LLVM.IRBuilder.Instruction as I
import LLVM.IRBuilder.Monad (emitBlockStart, freshName)
import LLVM.AST.Operand (Operand(ConstantOperand))
import qualified LLVM.AST.Type as T

-- import Exec.SimpleJit.

emitProgram :: MonadLLVM m => Operand -> BFOptProgram -> m ()
emitProgram rt = mapM_ (emitCommand rt)

emitCommand :: MonadLLVM m => Operand -> BFOptCommand -> m ()
--
emitCommand rt (OptPlus n) = do
  p <- loadCurPtr rt
  old <- load p cellAlign
  new <- add old (i32Lit n)
  _ <- store p cellAlign new
  pure ()
--
emitCommand rt (OptShift ss@(ShiftSpec o _ _)) = do
  emitShiftSpecBoundsCheck rt ss
  cur <- loadCurPtr rt
  newCur <- gep cur [i64Lit o]
  storeCurPtr rt newCur
--
emitCommand rt OptReadInput = do
  p <- loadCurPtr rt
  fRead <- loadReadFn rt
  rt' <- bitcast rt (T.ptr T.i8)
  x <- call fRead [(rt', [])]
  _ <- store p cellAlign x
  pure ()
--
emitCommand rt OptWriteOutput = do
  p <- loadCurPtr rt
  x <- load p cellAlign
  fWrite <- loadWriteFn rt
  rt' <- bitcast rt (T.ptr T.i8)
  _ <- call fWrite [(rt', []), (x, [])]
  pure ()
--
emitCommand rt (OptLoop body) = do
  condBB <- freshName "bf.loop.cond"
  bodyBB <- freshName "bf.loop.body"
  exitBB <- freshName "bf.loop.exit"

  br condBB

  emitBlockStart condBB
  p <- loadCurPtr rt
  v <- load p cellAlign
  z <- icmp IP.EQ v (i32Lit 0)
  condBr z exitBB bodyBB

  emitBlockStart bodyBB
  emitProgram rt body
  br condBB

  emitBlockStart exitBB
--
emitCommand rt (OptFusedPlusTillZeroLoop delta) = do
  condBB <- freshName "bf.fused_plus.cond"
  panicBB <- freshName "bf.fused_plus.panic"
  exitBB <- freshName "bf.fused_plus.exit"

  br condBB

  emitBlockStart condBB
  p <- loadCurPtr rt
  v <- load p cellAlign
  r <- srem v (i32Lit delta)
  z <- icmp IP.EQ r (i32Lit 0)
  condBr z exitBB panicBB

  emitBlockStart panicBB
  emitPanicAndReturn rt "Infinite loop in fused plus detected"
  unreachable

  emitBlockStart exitBB
  store p cellAlign (i32Lit 0)

emitShiftSpecBoundsCheck :: MonadLLVM m => Operand -> ShiftSpec -> m ()
emitShiftSpecBoundsCheck rt (ShiftSpec _ l r) = do
  condBB <- freshName "bf.fused_plus.cond"
  panicBB <- freshName "bf.out_of_bound.panic"
  okBB <- freshName "bf.out_of_bound.ok"

  br condBB

  emitBlockStart condBB
  begin <- loadTapeBegin rt
  endEx <- loadTapeEnd rt
  cur <- loadCurPtr rt

  loPtr <- gep cur [i64Lit l]
  hiPtr <- gep cur [i64Lit r]

  loOk <- icmp IP.UGE loPtr begin
  hiOk <- icmp IP.ULT hiPtr endEx
  ok <- I.and loOk hiOk

  condBr ok okBB panicBB

  emitBlockStart panicBB
  emitPanicAndReturn rt "Out of bounds check failed"
  unreachable

  emitBlockStart okBB

emitPanicAndReturn :: MonadLLVM m => Operand -> String -> m ()
emitPanicAndReturn rt msgText = do
  name <- freshName "bf_panic_msg"
  msg <- globalStringPtr msgText name
  fPanic <- loadPanicFn rt
  rt' <- bitcast rt (T.ptr T.i8)
  _ <- call fPanic [(rt', []), (ConstantOperand msg, [])]
  ret (i32Lit 1)

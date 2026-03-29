{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE InstanceSigs #-}

module Exec.SimpleJit.Runtime
  ( createJitRuntime,
    JitRuntime,
    CRuntimeState,
    cRuntimeState,
    runtimeTy,
    runtimePtrTy,
    loadTapeBegin,
    loadTapeEnd,
    loadCurPtr,
    storeCurPtr,
    cellPtrAt,
    loadReadFn,
    loadWriteFn,
    loadPanicFn,
    ReadCb,
    WriteCb,
    PanicCb,
  )
where

import Control.Monad (forM_)
import Data.Int (Int32)
import Exec.SimpleJit.Common (MonadLLVM, ptrAlign)
import Foreign.C (CString)
import Foreign.Concurrent (newForeignPtr)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr)
import Foreign.Ptr
  ( FunPtr,
    Ptr,
    castFunPtrToPtr,
    freeHaskellFunPtr,
    nullFunPtr,
    nullPtr,
  )
import Foreign.Storable
  ( Storable
      ( alignment,
        peek,
        peekByteOff,
        poke,
        pokeByteOff,
        pokeElemOff,
        sizeOf
      ),
  )
import LLVM.AST (Operand)
import qualified LLVM.AST.Type as T
import LLVM.IRBuilder.Constant (int32)
import LLVM.IRBuilder.Instruction (gep, load, store)

data CRuntimeState = CRuntimeState
  { rtTapeBegin :: !(Ptr Int32),
    rtTapeEnd :: !(Ptr Int32),
    rtCur :: !(Ptr Int32),
    rtReadFn :: !(FunPtr ReadCb),
    rtWriteFn :: !(FunPtr WriteCb),
    rtPanicFn :: !(FunPtr PanicCb)
  }
  deriving stock (Eq, Show)

ptrSize :: Int
ptrSize = sizeOf (nullPtr :: Ptr Int32)

fnPtrSize :: Int
fnPtrSize = sizeOf (nullFunPtr :: FunPtr ReadCb)

instance Storable CRuntimeState where
  sizeOf :: CRuntimeState -> Int
  sizeOf _ = 3 * ptrSize + 3 * fnPtrSize

  alignment :: CRuntimeState -> Int
  alignment _ = alignment (nullPtr :: Ptr Int32)

  peek :: Ptr CRuntimeState -> IO CRuntimeState
  peek p =
    CRuntimeState
      <$> peekByteOff p 0
      <*> peekByteOff p ptrSize
      <*> peekByteOff p (2 * ptrSize)
      <*> peekByteOff p (3 * ptrSize)
      <*> peekByteOff p (3 * ptrSize + fnPtrSize)
      <*> peekByteOff p (3 * ptrSize + 2 * fnPtrSize)

  poke :: Ptr CRuntimeState -> CRuntimeState -> IO ()
  poke p (CRuntimeState tb te cur rf wf pf) = do
    pokeByteOff p 0 tb
    pokeByteOff p ptrSize te
    pokeByteOff p (2 * ptrSize) cur
    pokeByteOff p (3 * ptrSize) rf
    pokeByteOff p (3 * ptrSize + fnPtrSize) wf
    pokeByteOff p (3 * ptrSize + 2 * fnPtrSize) pf

runtimeTy :: T.Type
runtimeTy =
  T.StructureType
    False
    [ T.ptr T.i32, -- rtTapeBegin
      T.ptr T.i32, -- rtTapeEnd
      T.ptr T.i32, -- rtCur
      T.ptr (T.FunctionType T.i32 [T.ptr T.i8] False), -- readFn
      T.ptr (T.FunctionType T.void [T.ptr T.i8, T.i32] False), -- writeFn
      T.ptr (T.FunctionType T.void [T.ptr T.i8, T.ptr T.i8] False) -- panicFn
    ]

runtimePtrTy :: T.Type
runtimePtrTy = T.ptr runtimeTy

fieldPtr :: MonadLLVM m => Operand -> Integer -> m Operand
fieldPtr rt ix = gep rt [int32 0, int32 ix]

loadTapeBegin :: MonadLLVM m => Operand -> m Operand
loadTapeBegin rt = do
  p <- fieldPtr rt 0
  load p ptrAlign

loadTapeEnd :: MonadLLVM m => Operand -> m Operand
loadTapeEnd rt = do
  p <- fieldPtr rt 1
  load p ptrAlign

loadCurPtr :: MonadLLVM m => Operand -> m Operand
loadCurPtr rt = do
  p <- fieldPtr rt 2
  load p ptrAlign

storeCurPtr :: MonadLLVM m => Operand -> Operand -> m ()
storeCurPtr rt newCur = do
  p <- fieldPtr rt 2
  _ <- store p ptrAlign newCur
  pure ()

cellPtrAt :: MonadLLVM m => Operand -> Operand -> m Operand
cellPtrAt rt off = do
  cur <- loadCurPtr rt
  gep cur [off]

loadReadFn :: MonadLLVM m => Operand -> m Operand
loadReadFn rt = do
  p <- fieldPtr rt 3
  load p ptrAlign

loadWriteFn :: MonadLLVM m => Operand -> m Operand
loadWriteFn rt = do
  p <- fieldPtr rt 4
  load p ptrAlign

loadPanicFn :: MonadLLVM m => Operand -> m Operand
loadPanicFn rt = do
  p <- fieldPtr rt 5
  load p ptrAlign

data JitRuntime = JitRuntime
  { cRuntimeState :: !(ForeignPtr CRuntimeState),
    ownedTape :: !(ForeignPtr Int32),
    ownedReadCb :: !(ManagedFunPtr ReadCb),
    ownedWriteCb :: !(ManagedFunPtr WriteCb),
    ownedPanicCb :: !(ManagedFunPtr PanicCb)
  }

createJitRuntime :: Int -> ReadCb -> WriteCb -> PanicCb -> IO JitRuntime
createJitRuntime n readCb writeCb panicCb = do
  runtime <- mallocForeignPtr
  tape <- mallocForeignPtrArray n

  readCbPtr <- createManagedFunPtr createReadCb readCb
  writeCbPtr <- createManagedFunPtr createWriteCb writeCb
  panicCbPtr <- createManagedFunPtr createPanicCb panicCb

  withForeignPtr tape $ \tp -> do
    forM_ [0 .. n - 1] $ \i ->
      pokeElemOff tp i 0

    withForeignPtr runtime $ \rp ->
      poke
        rp
        CRuntimeState
          { rtTapeBegin = tp,
            rtTapeEnd = advancePtr tp n,
            rtCur = advancePtr tp (n `div` 2),
            rtReadFn = fpRaw readCbPtr,
            rtWriteFn = fpRaw writeCbPtr,
            rtPanicFn = fpRaw panicCbPtr
          }

  pure
    JitRuntime
      { cRuntimeState = runtime,
        ownedTape = tape,
        ownedReadCb = readCbPtr,
        ownedWriteCb = writeCbPtr,
        ownedPanicCb = panicCbPtr
      }

data ManagedFunPtr a = ManagedFunPtr
  { fpRaw :: FunPtr a,
    fpKeeper :: ForeignPtr ()
  }

createManagedFunPtr :: (f -> IO (FunPtr a)) -> f -> IO (ManagedFunPtr a)
createManagedFunPtr mk f = do
  raw <- mk f
  keeper <-
    newForeignPtr
      (castFunPtrToPtr raw)
      (freeHaskellFunPtr raw)
  pure
    ManagedFunPtr
      { fpRaw = raw,
        fpKeeper = keeper
      }

type ReadCb = Ptr CRuntimeState -> IO Int32

type WriteCb = Ptr CRuntimeState -> Int32 -> IO ()

type PanicCb = Ptr CRuntimeState -> CString -> IO ()

foreign import ccall "wrapper"
  createReadCb :: ReadCb -> IO (FunPtr ReadCb)

foreign import ccall "wrapper"
  createWriteCb :: WriteCb -> IO (FunPtr WriteCb)

foreign import ccall "wrapper"
  createPanicCb :: PanicCb -> IO (FunPtr PanicCb)

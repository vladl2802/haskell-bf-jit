{-# LANGUAGE OverloadedStrings #-}

module Exec.SimpleJit.Run (executeBFProgram) where

import qualified Data.ByteString.Char8 as BS
import Data.Word (Word64)
import Exec.SimpleJit.Ast (optimizeProgram)
import Exec.SimpleJit.Build (emitProgram)
import Exec.SimpleJit.Common (i32Lit)
import Exec.SimpleJit.Runtime (CRuntimeState, JitRuntime (cRuntimeState), runtimePtrTy)
import Foreign (Ptr)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr
  ( FunPtr,
    WordPtr,
    castPtrToFunPtr,
    wordPtrToPtr,
  )
import qualified LLVM.AST as AST
import qualified LLVM.AST.Type as T
import LLVM.Analysis
  ( verify,
  )
import qualified LLVM.CodeGenOpt as CodeGenOpt
import qualified LLVM.CodeModel as CodeModel
import LLVM.Context (withContext)
import LLVM.IRBuilder.Instruction (ret)
import LLVM.IRBuilder.Module
  ( ParameterName (ParameterName),
    buildModule,
    function,
  )
import LLVM.Module
  ( Module,
    moduleLLVMAssembly,
    withModuleFromAST,
  )
import LLVM.OrcJIT
  ( addDynamicLibrarySearchGeneratorForCurrentProcess,
    addModule,
    createIRCompileLayer,
    createJITDylib,
    createRTDyldObjectLinkingLayer,
    jitSymbolAddress,
    lookupSymbol,
    withClonedThreadSafeModule,
    withExecutionSession,
  )
import qualified LLVM.PassManager as PassManager
import qualified LLVM.Relocation as Reloc
import LLVM.Target
  ( withHostTargetMachine,
  )
import Parse (BFProgram)

type EntryFn = Ptr CRuntimeState -> IO Word64

executeBFProgram :: JitRuntime -> BFProgram -> IO Word64
executeBFProgram initRt program =
  withContext $ \ctx -> do
    withModuleFromAST ctx (buildBFModule program) $ \mExpr -> do
      verifyModuleOrFail "expr (before opt)" mExpr

      dumpModuleToFile "expr.before.ll" mExpr

      optimizeModuleO2 mExpr

      verifyModuleOrFail "expr (after opt)" mExpr

      dumpModuleToFile "expr.after.ll" mExpr

      withExecutionSession $ \es ->
        withHostTargetMachine Reloc.PIC CodeModel.JITDefault CodeGenOpt.Default $ \tm -> do
          jd <- createJITDylib es "main"
          objLayer <- createRTDyldObjectLinkingLayer es
          irLayer <- createIRCompileLayer es objLayer tm

          addDynamicLibrarySearchGeneratorForCurrentProcess irLayer jd

          withClonedThreadSafeModule mExpr $ \tsmExpr -> do
            putStrLn "[orc] add expr module"
            addModule tsmExpr jd irLayer

          putStrLn "[orc] lookup symbol: entry"
          symResult <- lookupSymbol es irLayer jd "entry"

          case symResult of
            Left err -> do
              putStrLn $ "[orc] lookup failed: " ++ show err
              pure 2
            Right sym -> do
              let addr = jitSymbolAddress sym
              putStrLn $ "[orc] entry address = " ++ show addr

              let entryFun = jitSymbolToEntryFun addr

              withForeignPtr (cRuntimeState initRt) $ \rtPtr -> do
                entryFun rtPtr

verifyModuleOrFail :: String -> Module -> IO ()
verifyModuleOrFail label m = do
  putStrLn $ "[verify] " ++ label
  verify m

dumpModuleToFile :: FilePath -> Module -> IO ()
dumpModuleToFile path m = do
  ir <- moduleLLVMAssembly m
  BS.writeFile path ir
  putStrLn $ "[dump] wrote " ++ path

optimizeModuleO2 :: Module -> IO ()
optimizeModuleO2 m = do
  putStrLn "[opt] running O2 pipeline"
  let passes =
        PassManager.defaultCuratedPassSetSpec
          { PassManager.optLevel = Just 2
          }
  PassManager.withPassManager passes $ \pm -> do
    _changed <- PassManager.runPassManager pm m
    pure ()

buildBFModule :: BFProgram -> AST.Module
buildBFModule program =
  buildModule "bf" $ do
    function "entry" [(runtimePtrTy, ParameterName "rt")] T.i32 $ \[rt] -> do
      emitProgram rt (optimizeProgram program)
      ret (i32Lit 0)

jitSymbolToEntryFun :: WordPtr -> EntryFn
jitSymbolToEntryFun addr =
  let fp :: FunPtr EntryFn
      fp = castPtrToFunPtr (wordPtrToPtr addr)
   in createEntryFun fp

foreign import ccall "dynamic"
  createEntryFun :: FunPtr EntryFn -> EntryFn

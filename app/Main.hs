module Main where

import Data.Bits ((.&.))
import qualified Data.ByteString.Char8 as BS
import Data.Char (ord)
import Exec.SimpleJit.Run (executeBFProgram)
import Exec.SimpleJit.Runtime (CRuntimeState, JitRuntime (cRuntimeState), PanicCb, ReadCb, WriteCb, createJitRuntime, runtimePtrTy)
import Foreign.C (peekCString)
import GHC.Char (chr)
import GHC.IO.Handle (hFlush)
import GHC.IO.Handle.FD (stderr, stdin, stdout)
import Parse (parseBFProgram)

stdinRead :: ReadCb
stdinRead _rt = do
  bs <- BS.hGet stdin 1
  pure $
    if BS.null bs
      then 0
      else fromIntegral (ord (BS.head bs))

stdoutWrite :: WriteCb
stdoutWrite _rt x = do
  BS.hPut stdout (BS.singleton (chr $ fromIntegral (x .&. 0xFF)))
  hFlush stdout

stderrPanic :: PanicCb
stderrPanic _rt cmsg = do
  msg <- peekCString cmsg
  BS.hPutStrLn stderr (BS.pack ("BF runtime error: " ++ msg))
  hFlush stderr

execute :: IO ()
execute = do
  let src = helloWorldBF
  program <- maybe (error "failed to parse") pure (parseBFProgram src)
  initRt <- createJitRuntime 10000 stdinRead stdoutWrite stderrPanic
  code <- executeBFProgram initRt program
  putStrLn $ "exit code " ++ show code

main :: IO ()
main = execute

helloWorldBF :: String
helloWorldBF = "++++++++++[>+++++++>++++++++++>+++>+<<<<-]>++.>+.+++++++..+++.>++.<<+++++++++++++++.>.+++.------.--------.>+.>."

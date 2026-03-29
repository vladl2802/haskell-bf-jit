{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (when)
import Data.Bits ((.&.))
import Data.Char (chr, ord)
import Data.IORef
import Data.Word (Word64)
import Exec.SimpleJit.Run (executeBFProgram)
import Exec.SimpleJit.Runtime (createJitRuntime)
import Foreign.C (peekCString)
import Parse (parseBFProgram)
import Test.Hspec
import Data.Char (chr)
import Data.List (sort)
import Test.QuickCheck hiding ((.&.))

main :: IO ()
main = hspec $ do
  describe "BF JIT e2e" $ do
    it "increments" $ do
      let src = replicate 65 '+' ++ "."
      (code, out, panicMsg) <- runSource src ""
      code `shouldBe` 0
      out `shouldBe` "A"
      panicMsg `shouldBe` Nothing

    it "input to output" $ do
      (code, out, panicMsg) <- runSource ",." "A"
      code `shouldBe` 0
      out `shouldBe` "A"
      panicMsg `shouldBe` Nothing

    it "loop" $ do
      let src = "++++++++[>++++++++<-]>+."
      (code, out, panicMsg) <- runSource src ""
      code `shouldBe` 0
      out `shouldBe` "A"
      panicMsg `shouldBe` Nothing

    it "out of bounds" $ do
      let src = replicate 6000 '<'
      (code, out, panicMsg) <- runSource src ""
      code `shouldBe` 1
      out `shouldBe` ""
      panicMsg `shouldBe` Just "Out of bounds check failed"

    it "Bubble Sort" $ do
      let bubbleSortSrc =
            ">>>>>,[>>>,]<<<[<<<[>>>[-<<<-<+>[>]>>]<<<[<]>>[>>>+<<<-]<[>+>>>+<<<<-]<<]>>>[.[-]]>>>[>>>]<<<]"

      property . withMaxSuccess 10 $
        forAll genByteStringNoNul $ \l ->
          ioProperty $ do
            executeProgram bubbleSortSrc (l <> "\NUL")
              >>= \r -> pure (r === Just (sort l))

    it "wc" $ do
      let wcSrc =
            ">>>+>>>>>+>>+>>+[<<],[-[-[-[-[-[-[-[-[<+>-[>+<-[>-<-[-[-[<++[<++++++>-]<[>>[-<]<[>]<-]>>[<+>-[<->[-]]]]]]]]]]]]]]]]<[-<<[-]+>]<<[>>>>>>+<<<<<<-]>[>]>>>>>>>+>[<+[>+++++++++<-[>-<-]++>[<+++++++>-[<->-]+[+>>>>>>]]<[>+<-]>[>>>>>++>[-]]+<]>[-<<<<<<]>>>>],]+<++>>>[[+++++>>>>>>]<+>+[[<++++++++>-]<.<<<<<]>>>>>>>>]"

      executeProgram wcSrc "Hello.\nThis is a thing.\nYay!\NUL"
        `shouldReturn` Just "\t2\t6\t28\n"

      executeProgram wcSrc "Hello.\n This is text\nThis is a thing.\nYay!\NUL"
        `shouldReturn` Just "\t3\t9\t42\n"

      executeProgram wcSrc "Hello.\n This is \n djnjd \n text\nThis is a thing.\nYay!\NUL"
        `shouldReturn` Just "\t5\t10\t52\n"

    it "Insertion Sort" $ do
      let insertionSortSrc =
            ">>+>,[<[[>>+<<-]>[<<+<[->>+[<]]>>>[>]<<-]<<<]>>[<<+>>-]<[>+<-]>[>>]<,]<<<[<+<]>[>.>]"

      property . withMaxSuccess 10 $
        forAll genByteStringNoNul $ \l ->
          ioProperty $ do
            executeProgram insertionSortSrc (l <> "\NUL")
              >>= \r -> pure (r === Just (sort l))

executeProgram :: String -> String -> IO (Maybe String)
executeProgram src input = do
  (code, out, panicMsg) <- runSource src input
  pure $
    if code == 0 && panicMsg == Nothing
      then Just out
      else Nothing

genByteStringNoNul :: Gen String
genByteStringNoNul =
  resize 500 (listOf genByteCharNoNul)

genByteCharNoNul :: Gen Char
genByteCharNoNul =
  chr <$> chooseInt (1, 255)

runSource :: String -> String -> IO (Word64, String, Maybe String)
runSource src input = do
  program <-
    case parseBFProgram src of
      Nothing -> error ("parse failed: " ++ show src)
      Just p -> pure p

  inRef <- newIORef input
  outRef <- newIORef []
  panicRef <- newIORef Nothing

  let readCb _rt = do
        s <- readIORef inRef
        case s of
          [] -> pure 0
          (c : cs) -> do
            writeIORef inRef cs
            pure (fromIntegral (ord c))

      writeCb _rt x =
        modifyIORef' outRef (chr (fromIntegral (x .&. 0xFF)) :)

      panicCb _rt cmsg = do
        msg <- peekCString cmsg
        writeIORef panicRef (Just msg)

  initRt <- createJitRuntime 10000 readCb writeCb panicCb
  code <- executeBFProgram initRt program
  out <- reverse <$> readIORef outRef
  panicMsg <- readIORef panicRef
  pure (code, out, panicMsg)

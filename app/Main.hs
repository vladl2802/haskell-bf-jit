module Main where

import Parse (parseBFProgram)
import Exec.SimpleJit.Run (executeBFProgram)

execute :: IO ()
execute = do
    let src = helloWorldBF
    program <- maybe (error "failed to parse") pure (parseBFProgram src)
    executeBFProgram program

main :: IO ()
main = execute

helloWorldBF :: String
helloWorldBF = "++++++++++[>+++++++>++++++++++>+++>+<<<<-]>++.>+.+++++++..+++.>++.<<+++++++++++++++.>.+++.------.--------.>+.>."

module Main where

import System.Environment (getArgs)
import TRCAU.Core
import TRCAU.Input
import TRCAU.Print

main :: IO ()
main = do
  args <- getArgs
  traces <-
    case args of
      [path] -> readTraceFile defaultParseOptions path
      _ -> error "./trcau -- [trace-file]"

  let analysis = runAnalysis defaultConfig traces
  printAnalysis analysis

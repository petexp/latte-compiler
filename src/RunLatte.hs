module Main where

import Prelude
  ( ($), (.)
  , Either(..)
  , Int, (>)
  , String, (++), concat, unlines
  , Show, show
  , IO, (>>), (>>=), mapM_, putStrLn
  , FilePath
  , getContents, readFile, writeFile
  , dropWhile, reverse, drop, takeWhile, (/=)
  , null, Bool (False, True)
  )
import System.Environment ( getArgs )
import System.Exit        ( exitFailure, exitSuccess )
import Control.Monad      ( when )
import System.IO          ( hPutStrLn, stderr )
import System.Directory   ( removeFile, renameFile )

import AbsLatte
import LexLatte     ( Token, mkPosToken )
import ParLatte     ( pProgram, myLexer )
import PrintLatte   ( Print )
import FrontedLatte ( runTypeCheckProgram )
import GenerateEspresso (transProgram)
import GenerateLLVM (generateLLVM)
import System.FilePath (replaceExtension, takeBaseName)
import System.Process (callProcess, readProcess)
import SimplifyLatte (simplifyProgram)
import GenerateDot (generateDot)
import EspressoToSSA (transEspressoToSSA)

type Err        = Either String
type ParseFun a = [Token] -> Err a
type Verbosity  = Int

putStrV :: Verbosity -> String -> IO ()
putStrV v s = when (v > 1) $ putStrLn s

runFile :: Verbosity -> Bool -> ParseFun Program -> FilePath -> IO ()
runFile v generateGraph p f = do
  putStrLn f
  content <- readFile f
  run v generateGraph p content f

run :: Verbosity -> Bool -> ParseFun Program -> String -> FilePath -> IO ()
run v generateGraph p s f =
  case p ts of
    Left err -> do
      hPutStrLn stderr "ERROR"
      putStrLn "\nParse              Failed...\n"
      hPutStrLn stderr err
      exitFailure
    Right tree -> do
      putStrLn "\nParse Successful!"
      let frontedResult = runTypeCheckProgram tree
      case frontedResult of
        Left err -> do
          hPutStrLn stderr "ERROR"
          putStrLn "\nTypeCheck          Failed...\n"
          hPutStrLn stderr err
          exitFailure
        Right _ -> do
          hPutStrLn stderr "OK"
          putStrLn "\nTypeCheck Successful!"
          --putStrV v $ "\n[Abstract Syntax]\n\n" ++ show tree
          let (result, finalState) = transProgram $ simplifyProgram tree
          case result of
            Left err -> do
              putStrLn "\nCode Generation    Failed...\n"
              hPutStrLn stderr err
              exitFailure
            Right _ -> do
              putStrLn "\nCode Generation Successful!"
              let llFilePath = replaceExtension f ".ll"
              let bcFilePath = replaceExtension f ".bc"
              when generateGraph $ do
                let dotFilePath = replaceExtension llFilePath ".dot"
                let pngFilePath = replaceExtension llFilePath ".png"
                generateDot (transEspressoToSSA finalState) dotFilePath
                callProcess "dot" ["-Tpng", dotFilePath, "-o", pngFilePath]
                putStrLn $ "Graph generated to " ++ pngFilePath
              let llvmCode = generateLLVM $ transEspressoToSSA finalState
              writeFile llFilePath llvmCode
              putStrLn $ "LLVM code written to " ++ llFilePath
              callProcess "llvm-as" [llFilePath, "-o", bcFilePath]
              putStrLn $ "Bitcode written to " ++ bcFilePath
              linkBitcode bcFilePath
              exitSuccess
  where
  ts = myLexer s

linkBitcode :: FilePath -> IO ()
linkBitcode bcFilePath = do
  let linkedFilePath = replaceExtension bcFilePath ".linked.bc"
  callProcess "llvm-link" [bcFilePath, "lib/runtime.bc", "-o", linkedFilePath]
  putStrLn $ "Bitcode linked to " ++ linkedFilePath
  removeFile bcFilePath
  renameFile linkedFilePath bcFilePath
  putStrLn "Original bitcode file replaced with linked bitcode file"

showPosToken ((l,c),t) = concat [ show l, ":", show c, "\t", show t ]

usage :: IO ()
usage = do
  putStrLn $ unlines
    [ "usage: Call with one of the following argument combinations:"
    , "  --help          Display this help message."
    , "  (no arguments)  Parse stdin verbosely."
    , "  (files)         Parse content of files verbosely."
    , "  -s (files)      Silent mode. Parse content of files silently."
    , "  --graph (files) Generate graph for the files."
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"] -> usage
    []         -> getContents >>= \s -> run 2 False pProgram s "stdin"
    "-s":fs    -> mapM_ (runFile 0 False pProgram) fs
    "--graph":fs -> mapM_ (runFile 2 True pProgram) fs
    fs         -> mapM_ (runFile 2 False pProgram) fs

module Main (main) where

import Backend.Jasmin (generateJasmin)
import Control.Monad (forM, unless)
import Data.Char (toUpper)
import Frontend.Lexer (alexScanTokens)
import Frontend.Parser (parse)
import Intermediate.FreeVariables (annotateCaptures)
import Intermediate.MatchChecker (checkExhaustiveness)
import Intermediate.TypeAnnotator (lowerAndInfer)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (takeBaseName, (<.>), (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (rawSystem)

-- predefined functions that compiled programs call
-- as well as base classes that our functions/types extend
runtimeSources :: [FilePath]
runtimeSources = ["runtime" </> "OCamlRuntime.java", "runtime" </> "OCamlObject.java"]

-- where the .j and .class files go
outputDirectory :: FilePath
outputDirectory = "out"

failWith :: String -> IO a
failWith msg = do
  putStrLn msg
  exitFailure

orExit :: Either String a -> IO a
orExit (Left msg) = failWith msg
orExit (Right x) = return x

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inputFile] -> compileFile inputFile
    _ -> do
      prog <- getProgName
      hPutStrLn stderr $ "Usage: " ++ prog ++ " <input-file>"
      exitFailure

compileFile :: FilePath -> IO ()
compileFile inputFile = do
  let outputName = case takeBaseName inputFile of
        [] -> error "impossible"
        fstChar : rest -> toUpper fstChar : rest
  source <- readFile inputFile
  tokens <- orExit $ alexScanTokens source
  -- print tokens
  ast <- orExit $ parse tokens
  -- print ast
  typedAst <- orExit $ lowerAndInfer ast
  -- print typedAst
  matchCheckedAst <- orExit $ checkExhaustiveness typedAst
  classes <- orExit $ generateJasmin outputName (annotateCaptures matchCheckedAst)
  createDirectoryIfMissing True outputDirectory
  jasminFiles <- forM classes $ \(className, jasminCode) -> do
    let path = outputDirectory </> className <.> "j"
    writeFile path jasminCode
    return path
  -- TODO: make sure we document that jasmin.jar and a JDK need to be installed
  runtimeCode <- rawSystem "javac" $ ["-d", outputDirectory] ++ runtimeSources
  unless (runtimeCode == ExitSuccess) $ exitWith runtimeCode
  code <- rawSystem "java" (["-jar", "jasmin.jar", "-d", outputDirectory] ++ jasminFiles)
  exitWith code

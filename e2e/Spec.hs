-- End to end tests: each program in e2e/programs is compiled with rc-ocaml, run
-- with java, and its output compared with what it should print. This needs a JDK.
--
-- For a program name.ml:
--   name.expected  what it prints to stdout. Generate this with real OCaml
--                  (`ocaml name.ml > name.expected`) so that it's the reference.
--   name.stdin     optional input
--   name.error     if present, running it must fail, with these lines in stderr
--   name.compile-error
--                  if present, compiling it must fail, with these lines in the
--                  output. It isn't run, so it doesn't need a name.expected.
--   name.pending   for programs that don't work yet, saying why. The test is
--                  reported as pending, and fails once the program does work, as
--                  a reminder to delete this file.
module Main (main) where

import Control.Exception (try)
import Control.Monad (forM_, unless)
import Data.Char (toUpper)
import Data.List (isInfixOf, isSuffixOf, sort)
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath ((<.>), (</>), dropExtension)
import System.Process
import Test.HUnit.Lang (HUnitFailure)
import Test.Hspec

programDirectory :: FilePath
programDirectory = "e2e" </> "programs"

main :: IO ()
main = do
  files <- listDirectory programDirectory
  let names = sort [dropExtension file | file <- files, ".ml" `isSuffixOf` file]
  hspec $ describe "compiled programs" $ do
    -- so that a wrong directory doesn't pass by testing nothing
    it "are found" $ names `shouldNotBe` []
    forM_ names $ \name -> it name (testUnlessPending name)

testUnlessPending :: String -> Expectation
testUnlessPending name = do
  pendingReason <- readIfExists (programDirectory </> name <.> "pending")
  case pendingReason of
    Nothing -> testProgram name
    Just reason -> do
      -- only failed expectations count, so that e.g. a missing file is reported
      result <- try (testProgram name)
      case result :: Either HUnitFailure () of
        Left _ -> pendingWith (unwords (words reason))
        Right () -> expectationFailure ("this works now, so delete " ++ name ++ ".pending")

testProgram :: String -> Expectation
testProgram name = do
  let source = programDirectory </> name
  expectedCompileError <- readIfExists (source <.> "compile-error")
  directory <- prepareDirectory name

  (compileExit, compileOutput, compileErrors) <-
    readCreateProcessWithExitCode ((proc "rc-ocaml" [name <.> "ml"]) {cwd = Just directory}) ""
  let compileMessages = compileOutput ++ compileErrors
  case expectedCompileError of
    Just message -> do
      compileExit `shouldNotBe` ExitSuccess
      compileMessages `shouldContainLines` message
      doesDirectoryExist (directory </> "out") `shouldReturn` False
    Nothing -> do
      unless (compileExit == ExitSuccess) $
        expectationFailure ("compiling failed:\n" ++ compileMessages)
      runProgram name directory
  removePathForcibly directory

runProgram :: String -> FilePath -> Expectation
runProgram name directory = do
  let source = programDirectory </> name
  expected <- readFile (source <.> "expected")
  input <- readIfExists (source <.> "stdin")
  expectedError <- readIfExists (source <.> "error")
  -- -Xverify:all makes the JVM check all of the bytecode
  let java = proc "java" ["-Xverify:all", "-cp", "out", className name]
  (exit, output, errors) <- readCreateProcessWithExitCode java {cwd = Just directory} (maybe "" id input)
  case expectedError of
    Nothing -> unless (exit == ExitSuccess) $ expectationFailure ("running failed:\n" ++ errors)
    Just message -> do
      exit `shouldNotBe` ExitSuccess
      errors `shouldContainLines` message
  output `shouldBe` expected

-- every line of the second string appears somewhere in the first
shouldContainLines :: String -> String -> Expectation
shouldContainLines text expected =
  forM_ (lines expected) $ \line -> text `shouldSatisfy` (line `isInfixOf`)

-- A fresh directory holding the program and the files that rc-ocaml looks for in
-- the current directory, so that tests don't write into the repository. It's
-- left behind when a test fails, to help with debugging.
prepareDirectory :: String -> IO FilePath
prepareDirectory name = do
  temporary <- getTemporaryDirectory
  let directory = temporary </> "rc-ocaml-e2e" </> name
  removePathForcibly directory
  createDirectoryIfMissing True (directory </> "runtime")
  copyFile "jasmin.jar" (directory </> "jasmin.jar")
  forM_ ["OCamlRuntime.java", "OCamlObject.java"] $ \file ->
    copyFile ("runtime" </> file) (directory </> "runtime" </> file)
  copyFile (programDirectory </> name <.> "ml") (directory </> name <.> "ml")
  pure directory

-- the class that rc-ocaml names after the file
className :: String -> String
className name = case name of
  first : rest -> toUpper first : rest
  [] -> []

readIfExists :: FilePath -> IO (Maybe String)
readIfExists path = do
  exists <- doesFileExist path
  if exists then Just <$> readFile path else pure Nothing

module Main where

import Control.Exception (bracket, bracket_, finally)
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit
import System.IO
import Test.QuickCheck
import qualified ShellCheck.Analytics
import qualified ShellCheck.AnalyzerLib
import qualified ShellCheck.ASTLib
import qualified ShellCheck.CFG
import qualified ShellCheck.CFGAnalysis
import qualified ShellCheck.Checker
import qualified ShellCheck.Checks.Commands
import qualified ShellCheck.Checks.ControlFlow
import qualified ShellCheck.Checks.Custom
import qualified ShellCheck.Checks.ShellSupport
import qualified ShellCheck.EditorConfig
import qualified ShellCheck.Fixer
import qualified ShellCheck.Formatter.Diff
import ShellCheck.Formatter.Format (header, onResult)
import ShellCheck.Interface
import qualified ShellCheck.Parser

main = do
    putStrLn "Running ShellCheck tests..."
    failures <- filter (not . snd) <$> mapM sequenceA tests
    if null failures then exitSuccess else do
      putStrLn "Tests failed for the following module(s):"
      mapM (putStrLn . ("- ShellCheck." ++) . fst) failures
      exitFailure
  where
    tests =
      [ ("Analytics"          , ShellCheck.Analytics.runTests)
      , ("AnalyzerLib"        , ShellCheck.AnalyzerLib.runTests)
      , ("ASTLib"             , ShellCheck.ASTLib.runTests)
      , ("CFG"                , ShellCheck.CFG.runTests)
      , ("CFGAnalysis"        , ShellCheck.CFGAnalysis.runTests)
      , ("Checker"            , ShellCheck.Checker.runTests)
      , ("Checks.Commands"    , ShellCheck.Checks.Commands.runTests)
      , ("Checks.ControlFlow" , ShellCheck.Checks.ControlFlow.runTests)
      , ("Checks.Custom"      , ShellCheck.Checks.Custom.runTests)
      , ("Checks.ShellSupport", ShellCheck.Checks.ShellSupport.runTests)
      , ("EditorConfig"       , ShellCheck.EditorConfig.runTests)
      , ("Fixer"              , ShellCheck.Fixer.runTests)
      , ("Formatter.Diff"     , liftM2 (&&) ShellCheck.Formatter.Diff.runTests testDiffNewlines)
      , ("Parser"             , ShellCheck.Parser.runTests)
      ]

testDiffNewlines :: IO Bool
testDiffNewlines =
    isSuccess <$> quickCheckResult (once $ conjoin $ map (ioProperty . checkNewlines) ["", "\r"])
  where
    checkNewlines cr = do
        dir <- getTemporaryDirectory
        let script = unlines $ map (++ cr) ["#!/bin/bash", "echo $1"]
        let sys = newSystemInterface { siReadFile = \_ _ -> return $ Right script }
        result <- ShellCheck.Checker.checkScript sys emptyCheckSpec {
            csFilename = "t.sh",
            csScript = script,
            csIncludedWarnings = Just [2086]
        }
        formatter <- ShellCheck.Formatter.Diff.format newFormatterOptions { foColorOption = ColorNever }
        bracket (openBinaryTempFile dir "shellcheck-diff") cleanup $ \(_, output) -> do
            encoding <- bracket (hDuplicate stdout) hClose $ \saved ->
                bracket_ (hDuplicateTo output stdout) (hDuplicateTo saved stdout) $ do
                    hSetEncoding stdout utf8
                    hSetNewlineMode stdout (NewlineMode LF CRLF)
                    header formatter
                    onResult formatter result sys
                    hGetEncoding stdout
            hSeek output AbsoluteSeek 0
            actual <- BS.hGetContents output
            let expected = unlines $
                    ["--- a/t.sh", "+++ b/t.sh", "@@ -1,2 +1,2 @@"] ++
                    map (++ cr) [" #!/bin/bash", "-echo $1", "+echo \"$1\""] ++ [""]
            return $ conjoin [actual === BS.pack expected, fmap show encoding === Just (show utf8)]
    cleanup (file, output) = hClose output `finally` removeFile file

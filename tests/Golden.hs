{-# LANGUAGE Haskell2010 #-}
-- | Golden tests for the pure part of the pipeline (lex -> parse -> toTeX).
--
-- Every @tests/golden/NAME.simplex@ is translated and compared against
-- @tests/golden/NAME.tex@.  To (re)create the expected files after an
-- intended change, run the suite with @UPDATE_GOLDEN=1@ and review the diff.
module Main (main) where

import Prelude hiding (lex)

import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.List (isInfixOf, sort)
import System.Directory (doesFileExist, getDirectoryContents)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (replaceExtension, takeExtension, (</>))
import System.IO

import Simplex.ConfigData (defaultConfig)
import Simplex.EscapeTeX (escapeTeX)
import Simplex.Parser (lex, parse)
import Simplex.ToTeX (toTeX, warnings)

goldenDir :: FilePath
goldenDir = "tests" </> "golden"

translate :: String -> String
translate = toTeX defaultConfig . parse . lex

readUtf8 :: FilePath -> IO String
readUtf8 path = do
    h <- openFile path ReadMode
    hSetEncoding h utf8
    s <- hGetContents h
    _ <- evaluate (length s)
    hClose h
    return s

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path s = withFile path WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h s

golden :: Bool -> FilePath -> IO Bool
golden update src = do
    let expectedPath = replaceExtension src ".tex"
    actual   <- translate <$> readUtf8 src
    _        <- evaluate (length actual)
    exists   <- doesFileExist expectedPath
    if update || not exists
        then writeUtf8 expectedPath actual >> report True "written"
        else do
            expected <- readUtf8 expectedPath
            if expected == actual
                then report True "ok"
                else do
                    writeUtf8 (expectedPath ++ ".actual") actual
                    report False ("MISMATCH (see " ++ expectedPath ++ ".actual)")
  where
    report ok msg = putStrLn ((if ok then "  PASS " else "  FAIL ") ++ src ++ ": " ++ msg)
                    >> return ok

-- | Small direct checks that do not need a fixture file.
survives :: String -> Bool
survives s = length (translate s) > 0
unitTests :: [(String, Bool)]
unitTests =
    [ ("escapeTeX escapes literal underscore", "\\_" `isInfixOf` escapeTeX "" "a_ b")
    , ("escapeTeX escapes percent",    "\\%" `isInfixOf` escapeTeX "" "50%")
    , ("escapeTeX escapes ampersand",  "\\&" `isInfixOf` escapeTeX "" "a & b")
    , ("empty document translates",    "\\documentclass" `isInfixOf` translate "")
    , ("section becomes \\section",    "\\section" `isInfixOf` translate "= Title\n\nbody\n")
    , ("dash starts a numbered list",  "\\begin{enumerate}" `isInfixOf` translate "-   a\n-   b\n")
    , ("lone control token survives",  survives "=\n")
    , ("lone table marker survives",   survives ">\n")
    , ("lone verbatim marker survives", survives ".\n")
    , ("unknown command is reported",  warnings (parse (lex "frobnicate 1\n")) == ["unknown command: frobnicate"])
    , ("known command is not reported", null (warnings (parse (lex "lipsum 1\n"))))
    ]

main :: IO ()
main = do
    hSetEncoding stdout utf8
    update <- maybe False (not . null) <$> lookupEnv "UPDATE_GOLDEN"
    files  <- sort . filter ((== ".simplex") . takeExtension) <$> getDirectoryContents goldenDir
    putStrLn "Golden tests:"
    gs <- forM files (golden update . (goldenDir </>))
    putStrLn "Unit tests:"
    us <- forM unitTests $ \(name, ok) ->
        putStrLn ((if ok then "  PASS " else "  FAIL ") ++ name) >> return ok
    unless (and gs && and us) exitFailure

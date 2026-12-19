{-# LANGUAGE Haskell2010 #-}

-- | The pure description of what a build runs: which external commands, in
-- which order, and which files are cleaned up.  Doing the actual work is
-- left to @simplex.hs@, so this part can be tested without any LaTeX.
module Simplex.Build (
        Step (..),
        siblingTool, latexSteps, cropStep, convertStep,
        cleanFiles, errorLines
    ) where

import Simplex.CmdLineOpts

import Data.Char (isDigit)
import Data.List (isPrefixOf)
import System.FilePath (replaceFileName, takeFileName)

-- | An external command to run.
data Step = Step {
        stepCmd   :: FilePath
    ,   stepArgs  :: [String]
    ,   stepFatal :: Bool
        -- ^ whether a failure aborts the build of this file
    }
    deriving (Eq, Show)

-- | The path of a tool that lives next to @pdflatex@ (for example
-- @xelatex@ or @latexmk@).  Only the file name is rewritten, never the
-- directories in front of it.
siblingTool :: String -> FilePath -> FilePath
siblingTool name pdflatex = replaceFileName pdflatex (replaceAll "pdflatex" name (takeFileName pdflatex))

pdfOpts :: [String]
pdfOpts = ["-interaction=nonstopmode", "-file-line-error"]

-- | The commands that turn @base.tex@ into the requested output.  @cjk@ is
-- whether the document asked for CJK support, which requires XeLaTeX.
latexSteps :: Opts -> Bool -> FilePath -> [Step]
latexSteps opts cjk base = case optType opts of
    TeX  -> []
    HTML5 -> []
    HTML -> [ Step (siblingTool "latexmk" pdflatex) ["-pdf", mkOpt, tex] True
            , Step (siblingTool "lwarpmk" pdflatex) ["html1"] True ]
    _    -> Step latex (pdfOpts ++ [tex]) True
          : Step latex (pdfOpts ++ [tex]) False
          : [ Step latex (pdfOpts ++ [tex]) False | optThreeTimes opts ]
    where
        pdflatex = optPdflatex opts
        latex    = if cjk then siblingTool "xelatex" pdflatex else pdflatex
        mkOpt    = if cjk then "-xelatex" else "-latex"
        tex      = base ++ ".tex"

-- | Crops @base.pdf@ into @base-crop.pdf@ (the caller renames it back).
cropStep :: Opts -> FilePath -> Step
cropStep opts base = Step (optPdfcrop opts) [base ++ ".pdf", base ++ "-crop.pdf"] True

-- | Converts the PDF into an image, for the image output types.
convertStep :: Opts -> FilePath -> Maybe Step
convertStep opts base
    | isImageType t = Just $ Step (optConvert opts)
        [ "-density", show (optDensity opts), base ++ ".pdf"
        , "-quality", show (optQuality opts), base ++ "." ++ outExt t ] True
    | otherwise = Nothing
    where t = optType opts

-- | The intermediate files LaTeX leaves behind.  The @.tex@ file is the
-- result when TeX output was requested, so it is kept in that case.
cleanFiles :: Opts -> FilePath -> [FilePath]
cleanFiles opts base =
    [ base ++ e | e <- dirtyExts, not (optType opts == TeX && e == ".tex") ]
    where dirtyExts = [".toc", ".aux", ".log", ".tex", ".out", ".lof", ".ent"]

-- | The lines of a LaTeX run worth showing.  A short log is shown whole;
-- a long one is reduced to the @file:line:@ error lines.
errorLines :: String -> [String]
errorLines e
    | length lns <= 2 = lns
    | otherwise       = filter isErrorLine lns
    where
        lns = lines e

-- | Whether a line looks like @file:123: message@.
isErrorLine :: String -> Bool
isErrorLine line = case break (== ' ') line of
    (w@(_:_), ' ':_) -> case reverse w of
        (':':r) -> case span isDigit r of
            (_:_, ':':_:_) -> True
            _ -> False
        _ -> False
    _ -> False

-- | Replaces every occurrence of a non-empty substring.
replaceAll :: String -> String -> String -> String
replaceAll old new = go
    where
        go [] = []
        go s@(c:cs)
            | old `isPrefixOf` s = new ++ go (drop (length old) s)
            | otherwise          = c : go cs

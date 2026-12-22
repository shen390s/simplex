{-# LANGUAGE Haskell2010 #-}

-- | The pure description of what a build runs: which external commands, in
-- which order, and which files are cleaned up.  Doing the actual work is
-- left to @simplex.hs@, so this part can be tested without any LaTeX.
module Simplex.Build (
        Step (..),
        siblingTool, latexSteps, engineStep, bibtexStep, usesBibtex, usesPasses, passLimits, needsRerun, texPasses,
        cropStep, convertStep, typstStep, retexStep, cleanFiles, errorLines
    ) where

import Simplex.CmdLineOpts

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Char (isDigit)
import Data.List (isInfixOf, isPrefixOf)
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

-- | The commands that turn @base.tex@ into the requested output, apart from
-- the runs of the TeX engine for PDF and the image types, which 'texPasses'
-- decides on while it goes.  @cjk@ is whether the document asked for CJK
-- support, which requires XeLaTeX.
latexSteps :: Opts -> Bool -> FilePath -> [Step]
latexSteps opts cjk base = case optType opts of
    Lwarp -> [ Step (siblingTool "latexmk" pdflatex) ["-pdf", mkOpt, tex] True
             , Step (siblingTool "lwarpmk" pdflatex) ["html1"] True ]
    _     -> []
    where
        pdflatex = optPdflatex opts
        mkOpt    = if cjk then "-xelatex" else "-latex"
        tex      = base ++ ".tex"

-- | One run of the TeX engine on @base.tex@.  Only the first run is fatal: a
-- later run that fails still leaves the PDF of the one before.
engineStep :: Opts -> Bool -> FilePath -> Bool -> Step
engineStep opts cjk base fatal = Step latex (pdfOpts ++ [base ++ ".tex"]) fatal
    where
        pdflatex = optPdflatex opts
        latex    = if cjk then siblingTool "xelatex" pdflatex else pdflatex

-- | BibTeX on @base.aux@: it makes @base.bbl@, the list of references that
-- the next run of the engine puts into the document.  It is not fatal, as the
-- document can be read without the list (the engine tells what is missing).
bibtexStep :: Opts -> FilePath -> Step
bibtexStep opts base = Step (siblingTool "bibtex" (optPdflatex opts)) [base] False

-- | Whether a run of the engine asked for BibTeX: the auxiliary file names
-- a bibliography.
usesBibtex :: B.ByteString -> Bool
usesBibtex = B.isInfixOf (BC.pack "\\bibdata{")

-- | Whether the output type is made by running the TeX engine, as often as
-- the document needs ('texPasses').
usesPasses :: OutType -> Bool
usesPasses t = t `elem` [PDF, PNG, JPG, GIF]

-- | The fewest and the most runs of the engine.  A run can ask for another,
-- and that one for yet another, as when the table of contents grows by a page.
passLimits :: Opts -> (Int, Int)
passLimits opts = (if optThreeTimes opts then 3 else 1, 4)

-- | Whether the log of a run, and the auxiliary file changing during it, ask
-- for another run: references or the contents were not known yet, or a
-- package says so.  An undefined reference alone is not enough, since one
-- that is misspelt stays undefined: the file has to have changed, so that
-- another run could find it.
needsRerun :: FilePath -> Bool -> String -> Bool
needsRerun base auxChanged logText =
       any (`isInfixOf` logText) asks
    || (auxChanged && "There were undefined references" `isInfixOf` logText)
    where
        asks = [ "Rerun to get", "Rerun LaTeX", "Label(s) may have changed" ]
               ++ [ "No file " ++ base ++ e ++ "." | e <- [".toc", ".lof", ".lot"] ]

-- | Runs the TeX engine (with the given function) until the document has
-- settled: once, and again while the log asks for it, but at least and at
-- most as 'passLimits' says.  When the first run shows that the document has
-- a bibliography, BibTeX runs after it, and the engine at least two more
-- times (to put the list in, then to find the numbers).  Tells whether it
-- settled.  The first run can throw, as a failing step does.
texPasses :: Opts -> Bool -> FilePath -> (Step -> IO ()) -> IO Bool
texPasses opts cjk base run
    | not (null (optRetex opts)) = run (retexStep opts base) >> return True
    | otherwise = do
    before <- aux
    run (engineStep opts cjk base True)
    afterFirst <- aux
    let bib = maybe False usesBibtex afterFirst
    when bib $ run (bibtexStep opts base)
    loop (if bib then max minPasses 3 else minPasses) 1 before
    where
        (minPasses, maxPasses) = passLimits opts
        aux = readIfThere (base ++ ".aux")
        loop minP n before = do
            after   <- aux
            logText <- fmap (maybe "" BC.unpack) (readIfThere (base ++ ".log"))
            let again = needsRerun base (after /= before) logText
            if n < minP || again
                then if n >= maxPasses
                        then return (not again)
                        else run (engineStep opts cjk base False) >> loop minP (n + 1) after
                else return True

-- | The contents of a file, or nothing when it cannot be read.
readIfThere :: FilePath -> IO (Maybe B.ByteString)
readIfThere f = do
    r <- try (B.readFile f) :: IO (Either IOException B.ByteString)
    return (either (const Nothing) Just r)

-- | retex on @base.tex@: it runs as many passes as the document needs (and
-- BibTeX or biber when it uses them), and makes @base.pdf@.
retexStep :: Opts -> FilePath -> Step
retexStep opts base = Step (optRetex opts) [base ++ ".tex"] True

-- | Typst on @base.typ@: it makes @base.pdf@.
typstStep :: Opts -> FilePath -> Step
typstStep opts base = Step (optTypst opts) ["compile", base ++ ".typ", base ++ ".pdf"] True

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
    | otherwise       = [ l | (prev, l) <- zip ("" : lns) lns, isErrorLine l || retexError prev l ]
    where
        lns = lines e

-- | The lines of retex's diagnostics that say what and where: @error: ...@
-- and the @--> file:line:column@ line right under it (the hints and warnings
-- have such lines too, but they are not errors).
retexError :: String -> String -> Bool
retexError prev l = "error:" `isPrefixOf` l
    || ("error:" `isPrefixOf` prev && "--> " `isPrefixOf` dropWhile (== ' ') l)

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

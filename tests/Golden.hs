{-# LANGUAGE Haskell2010 #-}
-- | Golden tests for the pure part of the pipeline (lex -> parse -> toTeX).
--
-- Every @tests/golden/NAME.simplex@ is translated and compared against
-- @tests/golden/NAME.tex@; so is the manual (@doc/Simplex.simplex@, against
-- @tests/golden/manual.tex@).  To (re)create the expected files after an
-- intended change, run the suite with @UPDATE_GOLDEN=1@ and review the diff.
module Main (main) where

import Prelude hiding (lex)

import Control.Exception (bracket, evaluate, finally)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Time (addUTCTime, diffUTCTime, getCurrentTime)
import Control.Monad (forM, unless)
import qualified Data.ByteString.Char8 as BC
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (isJust, isNothing)
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory, getDirectoryContents,
                         getModificationTime, getPermissions, getTemporaryDirectory, removeDirectoryRecursive,
                         setCurrentDirectory, setModificationTime, setOwnerExecutable, setPermissions)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath (replaceExtension, takeExtension, takeFileName, (</>))
import System.Info (os)
import System.IO
import System.Random (getStdRandom, randomR)
import System.Timeout (timeout)

import Simplex.Bib (BibEntry (..), BibPiece (..), entryPieces, entryPiecesIn, findEntry, parseBib, plainValue)
import Simplex.Build
import Simplex.Inline (Inline (..), inlineProblems, parseInline)
import Simplex.CmdLineOpts (OutType (..), Opts (..), defOpts, outExt, parseFlags, parseOutType)
import Simplex.Config (isReserved, knownSymbols, knownCommands, knownLengths, specialCommands, specialSymbols)
import Simplex.UserCommands (UserCommand (..), UserOutput (..), loadUserCommands, parseUserCommands)
import Simplex.Styles (Style (..), applyStyles, listStyles, styles, userStyles)
import Simplex.ConfigData (Config (..), defaultConfig)
import Simplex.EscapeTeX (escapeTeX, plainTeX, renderInline)
import Simplex.Backend (Backend (..), renderDocument, renderPages)
import Simplex.Backend.LaTeX (latexBackend)
import Simplex.Backend.HTML (htmlBackend, mathmlPages, safeImage, safeUrl)
import Simplex.MathML (mathmlPage, texToMathML)
import Simplex.Backend.Typst (typstBackend, typstMath)
import Simplex.Embed (base64, dataUri, embedImages)
import Simplex.Parser (Block (..), Document (..), Pos (..), Token (..), directivesOf, collectMacros, expandMacros, expandMacrosWith, MacroEnv (..), lex, lexLocated, loadIncludesFrom, parse, parseLocated, showPos)
import Simplex.Specials (Plan (..), newSpec, plan, processSpecials, processTextCommands, processTextCommandsWith, pruneCache, rendererFor, stemFor)
import Simplex.ToTeX (citationProblems, directiveProblems, toTeX, verbatimNames, warnings, warningsAt)
import Simplex.Templates (Template (..), initFile, templateFor, templateNames, templates)
import Data.Either (isLeft)
import Control.Concurrent (forkIO, threadDelay)
import Simplex.Watch (awaitChange, closeWatcher, hasEvents, openWatcher)
import Data.List (nub)
import Simplex.Util (exec, isValidLength, readNat)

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

golden :: Bool -> FilePath -> FilePath -> IO Bool
golden update src expectedPath = do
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
-- | The pages of the HTML for a document, in files called @doc@, @doc-1@, ...
htmlPages :: String -> [String]
htmlPages = renderPages htmlBackend defaultConfig { oBase = "doc" } . parse . lex

-- | The HTML for a document.
html :: String -> String
html = renderDocument htmlBackend defaultConfig . parse . lex

hasAll :: String -> [String] -> Bool
hasAll s = all (`isInfixOf` s)

-- | The text split at the first place where the given text starts.
breakOn :: String -> String -> (String, String)
breakOn pat s = go "" s
    where
        go acc r@(c : cs)
            | pat `isPrefixOf` r = (reverse acc, r)
            | otherwise          = go (c : acc) cs
        go acc [] = (reverse acc, [])

-- | Whether the texts occur in the text, in this order.
inOrder :: String -> [String] -> Bool
inOrder _ [] = True
inOrder s (p : ps) = case snd (breakOn p s) of
    [] -> False
    r  -> inOrder (drop (length p) r) ps

notInfixOf :: String -> String -> Bool
notInfixOf a b = not (a `isInfixOf` b)

-- | The warnings of a document with the line inside their block.
warnLines :: String -> [(Int, String)]
warnLines src = [ (l, m) | (_, l, m) <- warningsAt (parse (lex src)) ]

-- | The messages about the directives of a document.
directiveWarns :: String -> [String]
directiveWarns = map snd . directiveProblems . directivesOf . lexLocated "f"

-- | The texts of the warnings for a document.
warns :: String -> [String]
warns = map snd . warnings . parse . lex

-- | The tokens of a document after the macros in it are replaced.
expanded :: String -> [Token]
expanded = map snd . expandMacros (MacroEnv isReserved "latex") . lexLocated "f"

survives :: String -> Bool
survives s = length (translate s) > 0

planFor :: Opts -> String -> String -> String -> Maybe Plan
planFor opts block base text = fmap (\r -> plan opts r base text) (rendererFor block)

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
    , ("all diagram blocks have a renderer",
            all (isJust . rendererFor)
                ["digraph", "graph", "neato", "dot", "gnuplot", "mermaid", "ditaa", "plantuml"])
    , ("other blocks have no renderer", isNothing (rendererFor "python"))
    , ("digraph plan",
            planFor defOpts "digraph" "abc" "a->b"
            == Just Plan {
                  planSource  = ("abc.dot", "digraph G {\na->b\n}\n")
                , planCommand = ("dot", ["-Tjpeg", "-Kdot", "abc.dot", "-oabc.jpeg"])
                , planOutput  = "abc.jpeg" })
    , ("graph plan uses neato",
            fmap planCommand (planFor defOpts "graph" "abc" "a--b")
            == Just ("dot", ["-Tjpeg", "-Kneato", "abc.dot", "-oabc.jpeg"])
            && fmap planSource (planFor defOpts "graph" "abc" "a--b")
            == Just ("abc.dot", "graph G {\na--b\n}\n"))
    , ("neato and dot blocks are not wrapped",
            fmap (snd . planSource) (planFor defOpts "neato" "x" "a--b") == Just "a--b"
            && fmap (snd . planSource) (planFor defOpts "dot" "x" "a->b") == Just "a->b")
    , ("gnuplot plan",
            planFor defOpts "gnuplot" "abc" "plot x"
            == Just Plan {
                  planSource  = ("abc.gp", "set terminal jpeg\nset output \"abc.jpeg\"\nplot x\n")
                , planCommand = ("gnuplot", ["abc.gp"])
                , planOutput  = "abc.jpeg" })
    , ("mermaid plan",
            fmap planCommand (planFor defOpts "mermaid" "abc" "graph TD")
            == Just ("mmdc", ["-i", "abc.mmd", "-o", "abc.png"]))
    , ("ditaa plan",
            fmap planCommand (planFor defOpts "ditaa" "abc" "+--+")
            == Just ("java", ["-jar", "ditaa.jar", "abc.ditaa", "abc.png"]))
    , ("plantuml plan",
            planFor defOpts "plantuml" "abc" "A -> B"
            == Just Plan {
                  planSource  = ("abc.plantuml", "@startuml\nA -> B\n@enduml\n")
                , planCommand = ("java", ["-jar", "plantuml.jar", "abc.plantuml"])
                , planOutput  = "abc.png" })
    , ("tool paths come from the options",
            fmap planCommand (planFor defOpts { optGraphviz = "/opt/dot" } "dot" "a" "x")
            == Just ("/opt/dot", ["-Tjpeg", "-Kdot", "a.dot", "-oa.jpeg"]))
    , ("output types round-trip",
            map (fmap outExt . parseOutType) ["tex", "pdf", "png", "jpg", "gif", "html", "html5", "lwarp"]
            == map Just ["tex", "pdf", "png", "jpg", "gif", "html", "html", "html"]
            && isNothing (parseOutType "docx"))
    , ("html is the native backend, lwarp the old one",
            parseOutType "html" == Just HTML && parseOutType "html5" == Just HTML
            && parseOutType "lwarp" == Just Lwarp)
    , ("sibling tool replaces only the file name",
            siblingTool "xelatex" "/opt/pdflatex-2024/bin/pdflatex" == "/opt/pdflatex-2024/bin/xelatex"
            && siblingTool "xelatex" "pdflatex" == "xelatex"
            && siblingTool "xelatex" "/usr/bin/mytex" == "/usr/bin/mytex")
    , ("a run of the engine: the first is fatal, the later ones are not",
            engineStep defOpts False "doc" True
            == Step "pdflatex" ["-interaction=nonstopmode", "-file-line-error", "doc.tex"] True
            && stepFatal (engineStep defOpts False "doc" False) == False
            && null (latexSteps defOpts False "doc")
            && usesPasses PDF && usesPasses PNG && not (usesPasses HTML) && not (usesPasses TeX)
               && not (usesPasses Lwarp))
    , ("--strict is an option of its own, and -s is still --symbols",
            let flags a = either Just (const Nothing) (parseFlags a)
            in  fmap (optStrict . fst) (flags ["--strict", "a.simplex"]) == Just True
                && fmap (optStrict . fst) (flags ["a.simplex"]) == Just False
                && fmap (optStrict . fst) (flags ["-s", "a.simplex"]) == Just False
                && fmap (isJust . optListSymbols . fst) (flags ["-s"]) == Just True
                && fmap snd (flags ["--strict", "a.simplex"]) == Just ["a.simplex"])
    , ("the engine runs once, as often as the document asks, up to four times",
            passLimits defOpts == (1, 4))
    , ("--three-times makes it at least three runs",
            passLimits defOpts { optThreeTimes = True } == (3, 4))
    , ("cjk documents use xelatex",
            map stepCmd [engineStep defOpts { optPdflatex = "/x/pdflatex" } True "doc" True]
            == ["/x/xelatex"])
    , ("the log says when another run of the engine is needed",
            needsRerun "d" False "LaTeX Warning: Label(s) may have changed. Rerun to get cross-references right.\n"
            && needsRerun "d" False "Package rerunfilecheck Warning: File `d.out' has changed.\n(rerunfilecheck)                Rerun to get outlines right\n"
            && needsRerun "d" False "Package lastpage Warning: Rerun to get the references right on input line 58.\n"
            && needsRerun "d" False "Package longtable Warning: Table widths have changed. Rerun LaTeX.\n"
            && needsRerun "d" False "No file d.toc.\n" && needsRerun "d" False "No file d.lof.\n"
            && needsRerun "d" False "No file d.lot.\n")
    , ("a log that asks for nothing does not make another run",
            not (needsRerun "d" False "No file other.toc.\n")
            && not (needsRerun "d" False "Package: rerunfilecheck 2025-06-21 v1.11 Rerun checks for auxiliary files (HO)\nOutput written on d.pdf (1 page).\n")
            && not (needsRerun "d" False "Overfull \\hbox (3.0pt too wide) in paragraph at lines 5--6\n[]\\OT1/cmr/m/n/10 Rerun the build\n")
            && not (needsRerun "d" True "Output written on d.pdf (1 page).\n"))
    , ("an undefined reference asks for a run only while the aux file changes",
            needsRerun "d" True "LaTeX Warning: There were undefined references.\n"
            && not (needsRerun "d" False "LaTeX Warning: There were undefined references.\n"))
    , ("html runs no TeX",
            null (latexSteps defOpts { optType = HTML } False "doc")
            && null (latexSteps defOpts { optType = HTML } True "doc"))
    , ("lwarp runs latexmk then lwarpmk",
            latexSteps defOpts { optType = Lwarp } False "doc"
            == [ Step "latexmk" ["-pdf", "-latex", "doc.tex"] True
               , Step "lwarpmk" ["html1"] True ]
            && map stepArgs (take 1 (latexSteps defOpts { optType = Lwarp } True "doc"))
            == [["-pdf", "-xelatex", "doc.tex"]])
    , ("tex output runs nothing", null (latexSteps defOpts { optType = TeX } False "doc"))
    , ("tex output is not cleaned away",
            ".tex" `notElem` map (dropWhile (/= '.')) (cleanFiles defOpts { optType = TeX } "doc")
            && "doc.tex" `elem` cleanFiles defOpts "doc"
            && "doc.aux" `elem` cleanFiles defOpts { optType = TeX } "doc")
    , ("png output converts the pdf",
            convertStep defOpts { optType = PNG } "doc"
            == Just (Step "convert" ["-density", "150", "doc.pdf", "-quality", "90", "doc.png"] True)
            && isNothing (convertStep defOpts "doc"))
    , ("valid TeX lengths are accepted",
            all isValidLength ["1pt", "1.5em", ".5cm", "10mm", "1pt plus 2pt minus 3pt",
                               "1em  plus  .5em  minus  .25em", "2cm "])
    , ("invalid TeX lengths are rejected",
            not (any isValidLength ["", "1", "pt", "1.pt", "1 pt", "1pt plus 2pt",
                                    "1pt minus 2pt", "1pt plus2pt minus 3pt", "1xx",
                                    "1pt\\foo", "1pt plus 2pt minus 3pt 4pt", "1pt\n"]))
    , ("with retex the preamble has no pdflatex-only encoding packages",
            let t = toTeX defaultConfig { oLuaOnly = True } (parse (lex "= T\n\nx\n"))
            in "{fontspec}" `isInfixOf` t && not ("inputenc" `isInfixOf` t) && not ("{fontenc}" `isInfixOf` t)
               && "inputenc" `isInfixOf` translate "= T\n\nx\n")
    , ("html output loads lwarp, other output does not",
            "{lwarp}" `isInfixOf` toTeX defaultConfig { oLwarp = True } (parse (lex "= T\n\nx\n"))
            && not ("lwarp" `isInfixOf` translate "= T\n\nx\n"))
    -- R1: line endings
    , ("CR LF and CR line endings give the same output as LF",
            translate "=   T\r\n\r\n.   a\r\n    b\r\n\r\n*   x\r\n"
            == translate "=   T\n\n.   a\n    b\n\n*   x\n"
            && translate "=   T\r\r.   a\r" == translate "=   T\n\n.   a\n"
            && not ('\r' `elem` translate ".   a\r\n    b\r\n"))
    , ("CR LF files have no unknown blocks",
            null (warnings (parse (lex "=   T\r\n\r\n.   a\r\n"))))
    -- R3: nesting of inline markers
    , ("bold may contain emphasis",
            "\\textbf{bold \\emph{em} more}" `isInfixOf` translate ".   **bold *em* more**\n")
    , ("emphasis may contain bold",
            "\\emph{em \\textbf{b} x}" `isInfixOf` translate ".   *em **b** x*\n")
    , ("small caps may contain a slash",
            "\\textsc{a/b}" `isInfixOf` translate ".   //a/b//\n")
    , ("different markers still nest",
            "\\emph{em \\underline{u} x}" `isInfixOf` translate ".   *em _u_ x*\n")
    , ("an unclosed marker runs to the end of the block",
            "\\emph{open and more}" `isInfixOf` translate ".   *open and more\n\n.   next\n"
            && "\\textbf{open}" `isInfixOf` translate ".   **open\n"
            && "\\textsc{open}" `isInfixOf` translate ".   //open\n")
    , ("neighbouring spans stay separate",
            "\\emph{a} and \\emph{b}" `isInfixOf` translate ".   *a* and *b*\n"
            && "\\textbf{a} \\textbf{b}" `isInfixOf` translate ".   **a** **b**\n")
    , ("a marker followed by a space is still literal",
            "2 *3" `isInfixOf` translate ".   2 * 3\n")
    -- R4: shortcuts that look like text
    , ("f(x) stays text",
            "f(x)" `isInfixOf` translate ".   Call f(x) now\n"
            && not ("otimes" `isInfixOf` translate ".   Call f(x) now\n"))
    , ("f(x) stays text in math",
            "$f(x)$" `isInfixOf` translate ".   $f(x)$\n"
            && "f(x)" `isInfixOf` translate ".math\n    f(x) = 1\n")
    , ("brackets after a word or a closing bracket stay text",
            all (\s -> not ("ensuremath" `isInfixOf` translate (".   " ++ s ++ "\n")))
                ["a[x]", "g(x)(y)", "v[+]", "n(-)", "h(.)", "p(*)", "q(/)"])
    , ("a symbol name followed by (x) keeps the argument",
            "\\ensuremath{\\alpha}(x)" `isInfixOf` translate ".   \\alpha(x)\n")
    , ("standalone shortcuts are still substituted",
            "\\ensuremath{\\otimes}" `isInfixOf` translate ".   a (x) b\n"
            && "\\ensuremath{\\boxplus}" `isInfixOf` translate ".   a [+] b\n"
            && "\\ensuremath{\\rightarrow}" `isInfixOf` translate ".   a -> b\n")
    , ("links are not rewritten",
            "\\href{http://a.b/c->d/(x)}" `isInfixOf` translate ".   \\[http://a.b/c->d/(x) link]\n"
            && "\\url{http://a.b/c->d}" `isInfixOf` translate ".   \\{http://a.b/c->d}\n")
    -- R5: lists of any depth, and literal error messages
    , ("lists nest to any depth",
            length (filter (== "\\begin{itemize}") (lines (translate "*   a\n**  b\n*** c\n**** d\n"))) == 4)
    , ("a list may go up several levels at once",
            "\\end{itemize}\n\\end{itemize}\n\\item d" `isInfixOf` translate "*   a\n**  b\n*** c\n*   d\n")
    , ("a jump of several levels goes one level deeper",
            length (filter (== "\\begin{itemize}") (lines (translate "*   a\n**** b\n"))) == 2)
    , ("a list may start with a deeper marker",
            "\\begin{itemize}" `isInfixOf` translate "**  a\n"
            && null (warnings (parse (lex "**  a\n"))))
    , ("another kind of item at the first level starts a new list",
            length (filter (== "\\begin{enumerate}") (lines (translate "*   a\n+   b\n"))) == 1
            && length (filter (== "\\begin{itemize}") (lines (translate "*   a\n+   b\n"))) == 1)
    , ("another kind of item at a deeper level nests as a sibling list",
            length (filter (== "\\begin{enumerate}") (lines (translate "*   a\n**  b\n++  c\n"))) == 1)
    , ("a line of four dashes is a horizontal rule",
            "\\rule{0.8\\linewidth}{0.7pt}" `isInfixOf` translate "----\n\n.   after\n"
            && null (warnings (parse (lex "----\n\n.   after\n")))
            && not ("\\begin{enumerate}" `isInfixOf` translate "----\n\n.   after\n"))
    , ("four dashes inside a list are still a list item",
            "\\item d" `isInfixOf` translate "-   a\n--  b\n--- c\n---- d\n"
            && not ("\\rule" `isInfixOf` translate "-   a\n--  b\n--- c\n---- d\n"))
    , ("a rule right after a list ends the list",
            "\\rule{0.8\\linewidth}{0.7pt}" `isInfixOf` translate "*   a\n\n----\n\n.   after\n"
            && "\\rule{0.8\\linewidth}{0.7pt}" `isInfixOf` translate "-   a\n--- b\n----\n"
            && not ("\\begin{enumerate}\n\\item \n" `isInfixOf` translate "*   a\n\n----\n\n.   after\n")
            && length (filter (== "\\begin{itemize}") (lines (translate "*   a\n\n----\n\n.   after\n"))) == 1)
    -- R16: numbers that are not numbers
    , ("readNat accepts only plain digits",
            map readNat ["0", "12", "000123", "123456789"] == map Just [0, 12, 123, 123456789]
            && all (isNothing . readNat) ["", "x", "1x", "-1", "+1", "1.5", " 1", "1 ", "1234567890"])
    , ("columns with a number opens columns",
            "\\begin{multicols}{2}" `isInfixOf` translate "columns 2\n\n.   a\n"
            && null (warns "columns 2\n\n.   a\n\nendcolumns\n"))
    , ("columns with something else is ignored and reported",
            all (\a -> not ("multicols" `isInfixOf` translate ("columns " ++ a ++ "\n"))
                        && length (warnings (parse (lex ("columns " ++ a ++ "\n")))) == 1)
                ["x", "2x", "0", "-1", "1.5", "99999999999999999999", "&"]
            && length (warnings (parse (lex "columns\n"))) == 1)
    , ("huge or odd table spans do not crash",
            all survives [">99999999999999999999 x\n", ">,99999999999999999999 x\n",
                          ">1,2,3 x\n", ">,, x\n", ">99999999999999999999,99999999999999999999 x\n"])
    , ("numeric options are checked",
            let bad a = either (const False) (const True) (parseFlags a)
                msgs a = either (const []) id (parseFlags a)
            in all bad [["--density=abc"], ["--density=0"], ["--quality=0"], ["--quality=101"],
                        ["--quality=x"], ["--watch=0"], ["--watch=1s"], ["--density="]]
               && all (not . null . msgs) [["--density=abc"], ["--quality=101"], ["--watch=x"]])
    , ("valid numeric options are kept",
            case parseFlags ["--density=300", "--quality=50", "--watch=500", "f.simplex"] of
                Left (o, files) -> optDensity o == 300 && optQuality o == 50
                                   && optWatch o == Just 500 && files == ["f.simplex"]
                _ -> False
            && case parseFlags ["--watch"] of
                Left (o, _) -> optWatch o == Just 2000
                _ -> False)
    , ("--init takes a template name, which must exist",
            (case parseFlags ["--init", "article", "x.simplex"] of
                Left (o, files) -> optInit o == Just "article" && files == ["x.simplex"]
                _ -> False)
            && (case parseFlags ["--init=nothing"] of
                Right msgs -> any ("minimal" `isInfixOf`) msgs && any ("nothing" `isInfixOf`) msgs
                _ -> False)
            && (case parseFlags ["--init"] of
                Right _ -> True
                _ -> False))
    , ("a macro is replaced by its text with the arguments",
            let viaMacros s = toTeX defaultConfig (parse (map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))))
            in  viaMacros "define note\n    .   Note: %1 (%2) 100%%\n\nnote A | B\n"
                    == translate ".   Note: A (B) 100%\n"
                && viaMacros "define two\n    *   %1\n    *   %2\n\ntwo a \\| b | c\n"
                    == translate "*   a | b\n*   c\n"
                && viaMacros "define hi\n    .   Hello\n\nhi\nhi\n"
                    == translate ".   Hello\n\n.   Hello\n"
                -- a later definition replaces an earlier one; macros use macros
                && viaMacros "define a\n    .   one\n\ndefine a\n    .   two\n\na\n"
                    == translate ".   two\n"
                && viaMacros "define in\n    .   [%1]\n\ndefine out\n    in <%1>\n\nout x\n"
                    == translate ".   [<x>]\n")
    , ("macro mistakes are errors at the place of use",
            let msgs s = [ m | (TControl ".error", TBlock m) <- zip ts (drop 1 ts) ]
                    where ts = map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))
                viaMacrosOf s = toTeX defaultConfig (parse (map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))))
            in  msgs "nothing x\n" == []
                && msgs "define newpage\n    .   x\n" == ["`newpage' is a command of simplex and cannot be a macro"]
                && msgs "define label\n    .   x\n\ndefine tableofcontents\n    .   x\n" /= []
                && viaMacrosOf "define e\n\n    text\n\ne\n" == viaMacrosOf "    text\n"
                && msgs "define n\n    .   %1 %2\n\nn a\n"
                    == ["macro `n' takes 2 arguments, but is given 1"]
                && msgs "define n\n    .   x\n\nn a\n"
                    == ["macro `n' takes 0 arguments, but is given 1"]
                && length (msgs "define r\n    r\n\nr\n") == 1
                && length (msgs "define a b\n    .   x\n\ndefine\n\ndefine a.b\n    .   x\n") == 3)
    , ("the text of a macro can have empty lines when enddefine ends it",
            let via s = toTeX defaultConfig (parse (map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))))
                msgs s = [ m | (TControl ".error", TBlock m) <- zip ts (drop 1 ts) ]
                    where ts = map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))
            in  via "define two\n    .   one\n\n    .   two\n\nenddefine\n\ntwo\n"
                    == translate ".   one\n\n.   two\n"
                && via "define n inline\n    one\n\n    two\n\nenddefine\n\n.   \\n!\n"
                    == translate ".   one two!\n"
                -- the macro can have more than two parts, and a use inside a part
                && via "define i inline\n    <%1>\n\nenddefine\n\ndefine p\n    .   a\n\n    .   \\i{b}\n\n    .   c\n\nenddefine\n\np\n"
                    == translate ".   a\n\n.   <b>\n\n.   c\n"
                -- without enddefine the text is the one block after the command
                && via "define a\n    .   x\n\n    para\n\na\n" == translate "    para\n\n.   x\n"
                && via "define e\n\nenddefine\n\ne\n" == via ""
                && msgs "enddefine\n" == ["enddefine without a define before it"]
                && null (msgs "define a\n    .   x\n\nenddefine\n"))
    , ("the file of the commands of the user is read line by line",
            let parse = parseUserCommands (`elem` ["digraph", "code"])
                (e1, c1) = parse "# a comment\n\nshot out=jpg src=html cache=no /usr/bin/shot --in '{in}' \"--out={out}\"\ntikz tikz2png {in} {out}\n"
                (e2, c2) = parse "digraph a {in} {out}\nBad a {in} {out}\nx {in} {out}\ny prog {in}\nz prog {out}\nw out=gif prog {in} {out}\n\
                                 \v prog {in} {out}\nv prog {in} {out}\nu 'prog {in} {out}\nt\nq {in} {out}\n"
            in  null e1
                && map ucName c1 == ["shot", "tikz"]
                && ucArgv (c1 !! 0) == ["/usr/bin/shot", "--in", "{in}", "--out={out}"]
                && (ucOutExt (c1 !! 0), ucSrcExt (c1 !! 0), ucCache (c1 !! 0)) == (".jpg", ".html", False)
                && (ucOutExt (c1 !! 1), ucSrcExt (c1 !! 1), ucCache (c1 !! 1)) == (".png", ".txt", True)
                -- every line that is wrong is told, and the others are used
                && map ucName c2 == ["v"]
                && map (takeWhile (/= ':')) e2 == ["1", "2", "3", "4", "5", "6", "8", "9", "10", "11"]
                && "is the name of a block of simplex" `isInfixOf` (e2 !! 0)
                && "cannot be the name of a command" `isInfixOf` (e2 !! 1)
                && "the program itself cannot be {in} or {out}" `isInfixOf` (e2 !! 2)
                && "no argument has {out}" `isInfixOf` (e2 !! 3)
                && "no argument has {in}" `isInfixOf` (e2 !! 4)
                && "expected one of png jpg jpeg pdf" `isInfixOf` (e2 !! 5)
                && "`v' is defined twice" `isInfixOf` (e2 !! 6)
                && "a quote is not closed" `isInfixOf` (e2 !! 7)
                && "`t' has no program" `isInfixOf` (e2 !! 8))
    , ("the abstract has smaller margins on a narrow screen",
            let page = html "@abstract\n    A summary.\n\n.   text\n"
                rule1 = ".abstract { margin: 1em 3em;"
                rule2 = "@media (max-width: 40em) { .abstract { margin: 1em 0.5em; } }"
                pos needle hay = length (takeWhile (not . isPrefixOf needle) (iterate' hay))
                iterate' [] = [[]]
                iterate' s@(_ : r) = s : iterate' r
            in  rule1 `isInfixOf` page && rule2 `isInfixOf` page
                -- after the general rule, so that it wins, and before the dark and print rules
                && pos rule1 page < pos rule2 page
                && pos rule2 page < pos "@media (prefers-color-scheme: dark)" page)
    , ("a bibliography file is read",
            let src = "@string{tcs = \"Theory\"}\n@comment{x}\n@Article{Key1,\n  Author = {A. {B}ob and C, D},\n  title = \"T {x} y\",\n  journal = tcs # \" Journal\",\n  year = 1999,\n}\n@book(k2, title={B})\n@article{broken, title = {no end"
                (errs, es) = parseBib src
                field k n = lookup n (beFields (head' k))
                head' k = case findEntry k es of { Just e -> e; Nothing -> BibEntry "" "" [] }
            in  map beKey es == ["Key1", "k2", "broken"] && length errs == 1
                && map beType es == ["article", "book", "article"]
                && field "KEY1" "journal" == Just "Theory Journal"
                && field "key1" "title" == Just "T {x} y" && field "key1" "year" == Just "1999"
                && field "key1" "author" == Just "A. {B}ob and C, D"
                && field "k2" "title" == Just "B"
                && isNothing (findEntry "nokey" es)
                && plainValue "M{\\\"u}ller {\\LaTeX} \\& 10--20 a~b \\ss{}" == "M\252ller LaTeX & 10\8211\&20 a b \223")
    , ("an entry is set as a line of the references",
            let flat = concatMap (\p -> case p of { BText s -> s; BEmph s -> s; BUrl s -> s })
                one src = case snd (parseBib src) of { (e : _) -> flat (entryPieces e); [] -> "" }
            in  one "@article{k, author = {Donald E. Knuth}, title = {Literate Programming}, journal = {The Computer Journal}, volume = {27}, number = {2}, pages = {97--111}, year = {1984}, doi = {10.1/x}}"
                    == "Donald E. Knuth. Literate Programming. The Computer Journal 27(2):97\8211\&111, 1984. https://doi.org/10.1/x"
                && one "@book{k, author = \"Lamport, Leslie\", title = {{\\LaTeX}: A Document Preparation System}, publisher = {Addison-Wesley}, address = {Reading}, year = 1994}"
                    == "Leslie Lamport. LaTeX: A Document Preparation System. Addison-Wesley, Reading, 1994."
                && one "@inproceedings{k, author = {M{\\\"u}ller, Hans and Smith, Jane and others}, title = {A Study.}, booktitle = {Proceedings}, pages = {1--10}, year = {2001}, publisher = {ACM}}"
                    == "Hans M\252ller, Jane Smith et al. A Study. In Proceedings, 1\8211\&10, ACM, 2001."
                && one "@misc{k, title = {Only a title}}" == "Only a title."
                && one "@article{k, editor = {A and B}, title = {T}, year = 2000}" == "A and B (ed.). T. 2000.")
    , ("a citation is read, and written for TeX",
            let cites t = [ (ks, n, ok) | Cite ks n ok <- parseInline t ]
                tex t = renderInline (parseInline t)
            in  cites "a \\cite{k1, k2|p. 3} b" == [(["k1", "k2"], Just "p. 3", True)]
                && cites "\\cite{k}" == [(["k"], Nothing, True)]
                && cites "\\cite{k" == [(["k"], Nothing, False)]
                && null (cites "\\cite and \\citex{k}")
                && length (inlineProblems (parseInline "\\cite{k")) == 1
                && inlineProblems (parseInline "\\cite{}") == ["\\cite{} needs a key"]
                && tex "x \\cite{a,b|p. 3} y" == "x \\cite[{p. 3}]{a,b} y"
                && tex "\\cite{a&b,c}" == "\\cite{c}"
                && tex "\\cite{a&b}" == ""
                && isReserved True "cite")
    , ("citations are numbered and listed in the page",
            let entries = snd (parseBib "@book{a, title = {Alpha}, year = 1}\n@book{b, title = {Beta}, year = 2}")
                page src = renderDocument htmlBackend defaultConfig { oBib = entries } (parse (lex src))
                p = page ".   See \\cite{b,a|p. 2} and \\cite{a} and \\cite{zz}.\n\nbibliography\n"
                pos needle hay = length (takeWhile (not . isPrefixOf needle) (suffixes hay))
                suffixes [] = [[]]
                suffixes s@(_ : r) = s : suffixes r
            in  "[<a class=\"cite\" href=\"#bib-b\">1</a>, <a class=\"cite\" href=\"#bib-a\">2</a>, p. 2]" `isInfixOf` p
                && "and [<a class=\"cite\" href=\"#bib-a\">2</a>] and [<span class=\"error\" title=\"no entry for zz\">?</span>]" `isInfixOf` p
                && pos "<li id=\"bib-b\">" p < pos "<li id=\"bib-a\">" p
                && "<li id=\"bib-zz\" class=\"error\">" `isInfixOf` p
                && "<em>Beta</em>" `isInfixOf` p
                -- without the command there is no list and no link
                && not ("bib-b" `isInfixOf` page ".   See \\cite{b}.\n")
                && "[1]" `isInfixOf` page ".   See \\cite{b}.\n")
    , ("the citations of a document are checked",
            let entries = snd (parseBib "@book{a, title = {Alpha}}")
                check src = [ m | (_, _, m) <- citationProblems entries (parse (lex src)) ]
                full = "@bibliography refs\n\n.   x \\cite{a}\n\nbibliography\n"
            in  check full == []
                && check "=   H\n" == []
                && check ".   x \\cite{a}\n" == [ "citations need the directive @bibliography (the file with the entries)"
                                                 , "the document cites, but has no `bibliography' command: the references are not listed" ]
                && check "@bibliography refs\n\n.   x \\cite{a,zz}\n\nbibliography\n" == ["no entry `zz' in the bibliography"]
                && check "@bibliography refs\n\n.   x \\cite{a&b}\n\nbibliography\n" == ["`a&b' cannot be a key of a citation (letters, digits and _-:./+)"]
                && check "@bibliography refs\n\n.   x \\cite{A}\n\nbibliography\n" == []
                && check "bibliography\n" == ["`bibliography' needs the directive @bibliography (the file with the entries)"]
                && null (directiveProblems (directivesOf (lexLocated "f" "@bibliography a.bib, b\n\n@bibstyle alpha\n")))
                && length (directiveProblems (directivesOf (lexLocated "f" "@bibliography a{b}\n\n@bibstyle a b\n"))) == 2)
    , ("\\nocite lists entries without citing them",
            let entries = snd (parseBib "@book{a, title = {Alpha}}\n@book{b, title = {Beta}}\n@book{c, title = {Gamma}}")
                page src = renderDocument htmlBackend defaultConfig { oBib = entries } (parse (lex src))
                tex t = renderInline (parseInline t)
                pos needle hay = length (takeWhile (not . isPrefixOf needle) (suffixes hay))
                suffixes [] = [[]]
                suffixes s@(_ : r) = s : suffixes r
                nocites t = [ (ks, ok) | NoCite ks ok <- parseInline t ]
                check src = [ m | (_, _, m) <- citationProblems entries (parse (lex ("@bibliography refs\n\n" ++ src ++ "\nbibliography\n"))) ]
            in  nocites "a \\nocite{x, y} b" == [(["x", "y"], True)]
                && nocites "\\nocite{x" == [(["x"], False)]
                && inlineProblems (parseInline "\\nocite{}") == ["\\nocite{} needs a key"]
                && tex "a \\nocite{x,*,a&b} b" == "a \\nocite{x,*} b"
                && tex "\\cite{*}" == "" && tex "\\nocite{a&b}" == ""
                && isReserved True "nocite"
                -- in the page: nothing for the note, the entry is in the list, in its place
                && not ("nocite" `isInfixOf` page ".   x \\cite{b}\n\n.   y \\nocite{c}\n\nbibliography\n")
                && pos "<li id=\"bib-b\">" (page ".   x \\cite{b}\n\n.   y \\nocite{c}\n\nbibliography\n")
                   < pos "<li id=\"bib-c\">" (page ".   x \\cite{b}\n\n.   y \\nocite{c}\n\nbibliography\n")
                && not ("<li id=\"bib-a\"" `isInfixOf` page ".   x \\cite{b}\n\n.   y \\nocite{c}\n\nbibliography\n")
                -- * is all the entries, after what was used before
                && let p = page ".   x \\cite{b}\n\n.   \\nocite{*}\n\nbibliography\n"
                   in  pos "<li id=\"bib-b\">" p < pos "<li id=\"bib-a\">" p && pos "<li id=\"bib-a\">" p < pos "<li id=\"bib-c\">" p
                -- a key that TeX could not take is not listed (as in the PDF)
                && let odd = snd (parseBib "@book{a&b, title = {X}}\n@book{ok, title = {Y}}")
                       q = renderDocument htmlBackend defaultConfig { oBib = odd } (parse (lex ".   \\nocite{*}\n\nbibliography\n"))
                   in  "bib-ok" `isInfixOf` q && not ("a&amp;b" `isInfixOf` q) && not ("a&b" `isInfixOf` q)
                -- the checks
                && check ".   \\nocite{*}\n" == []
                && check ".   \\nocite{a,zz}\n" == ["no entry `zz' in the bibliography"]
                && check ".   \\cite{*}\n" == ["`*' can only be used by \\nocite"])
    , ("the fields of an entry come from the entry that it names by crossref",
            let flat = concatMap (\p -> case p of { BText s -> s; BEmph s -> s; BUrl s -> s })
                entries = snd (parseBib (concat
                    [ "@inproceedings{p, crossref = {CONF}, author = {Doe, J.}, title = {A Paper}, pages = {1--2}}\n"
                    , "@incollection{c, crossref = {b}, author = {Child, X}, title = {A Chapter}, pages = {3--4}}\n"
                    , "@inbook{i, crossref = {b}, title = {Own}, chapter = 2}\n"
                    , "@article{lost, crossref = {nowhere}, title = {T}, year = 2001}\n"
                    , "@proceedings{conf, title = {Proceedings of X}, editor = {Smith, Jane}, publisher = {ACM}, year = 2000, pages = {999}}\n"
                    , "@book{b, author = {Parent, A.}, title = {The Book}, publisher = {P}, year = 1999}\n"
                    , "@book{early, author = {E}, title = {Early}, year = 1}\n"
                    , "@article{late, crossref = {early}, title = {Late}}\n" ]))
                line k = maybe "" (flat . entryPiecesIn entries) (findEntry k entries)
                check src = [ m | (_, _, m) <- citationProblems entries (parse (lex ("@bibliography refs\n\n" ++ src ++ "\nbibliography\n"))) ]
            in  line "p" == "J. Doe. A Paper. In Proceedings of X, 1\8211\&2, ACM, 2000."
                && line "c" == "X Child. A Chapter. In The Book, 3\8211\&4, P, 1999."
                -- the author of the parent is the author of a part of a book that has none
                && "A. Parent" `isInfixOf` line "i"
                -- without the parent, only what the entry has
                && line "lost" == "T. 2001."
                && check ".   \\cite{lost}\n" == ["the entry `lost' has the crossref `nowhere', which the bibliography does not have"]
                && check ".   \\cite{p}\n" == []
                -- BibTeX needs the entry of a crossref after the one that names it
                && check ".   \\cite{late}\n" == ["the entry `late' has the crossref `early', which is before it in the file (BibTeX needs it after)"])
    , ("the command bibliography writes the style and the files for BibTeX",
            let tex src = toTeX defaultConfig (parse (lex src))
            in  "\\bibliographystyle{alpha}\n\\bibliography{refs,other}" `isInfixOf` tex "@bibliography refs.bib, other\n@bibstyle alpha\n\nbibliography\n"
                && "\\bibliographystyle{unsrt}\n\\bibliography{refs}" `isInfixOf` tex "@bibliography refs\n\nbibliography\n"
                && not ("\\bibliography{" `isInfixOf` tex "@bibliography a{b}\n\nbibliography\n")
                && not ("\\bibliography{" `isInfixOf` tex "bibliography\n"))
    , ("the Typst backend writes the core of a document",
            let typ src = renderDocument typstBackend defaultConfig (parse (lex src))
                has needle hay = needle `isInfixOf` hay
            in  -- headings: the sections are level 1, or shifted by chapters and parts
                has "\n= One\n" (typ "=   One\n")
                && has "\n== Sub\n" (typ "=   One\n\n==  Sub\n")
                && has "\n= Chap\n" (typ "!!  Chap\n\n.   t\n") && has "\n== Sec\n" (typ "!!  Chap\n\n=   Sec\n")
                && has "#heading(level: 1, numbering: none)[Part]" (typ "!!! Part\n\n!!  Chap\n")
                && has "\n== Chap\n" (typ "!!! Part\n\n!!  Chap\n") && has "\n=== Sec\n" (typ "!!! Part\n\n!!  Chap\n\n=   Sec\n")
                -- the head: the title, numbering and the contents
                && has "#set document(title: [T])" (typ "@title\n    T\n\n.   x\n")
                && has "#set heading(numbering: \"1.1\")" (typ "tableofcontents\n\n=   S\n")
                && has "#outline(depth: 3)" (typ "tableofcontents\n\n=   S\n")
                && has "#outline(depth: 2)" (typ "@tocdepth 1\n\ntableofcontents\n\n!!  C\n\n=   S\n")
                && has "#set text(size: 11pt, lang: \"de\")" (typ "@fontsize 11pt\n@language ngerman\n\n.   x\n")
                && has "#set page(paper: \"a4\", margin: (top: 1cm, right: 2cm, bottom: 3cm, left: 4cm))" (typ "@margins 1cm 2cm 3cm 4cm\n\n.   x\n")
                -- text
                && has "Some #emph[em], #strong[bold], #underline[under], #smallcaps[sc] and #raw(\"code\")."
                       (typ ".   Some *em*, **bold**, _under_, //sc// and \\#code#.\n")
                && has "\\# \\$ \\*\\@ x \\[ \\]" (typ ".   # \\$ * @ \\<x> [ ]\n")
                && has "\\- not a list" (typ ".   - not a list\n") && has "\\+ x" (typ ".   + x\n") && has "1\\. x" (typ ".   1. x\n")
                && has "#link(\"http://example.org\")[Example]" (typ ".   \\[http://example.org Example]\n")
                && has "#footnote[The note.]" (typ ".   Text\\^The note.^ more.\n")
                && has "\945 and" (typ ".   \\alpha and\n") == False
                -- lists and descriptions
                && has "- a\n  - b\n- c\n" (typ "*   a\n**  b\n*   c\n")
                && has "+ one\n+ two\n" (typ "+   one\n+   two\n")
                && has "/ Term: Text\n" (typ ":   Term: Text\n")
                -- code, math
                && has "```python\nx = 1\n```" (typ ".python\n    x = 1\n")
                && has "````\na ``` b\n````" (typ ".!\n    a ``` b\n")
                && has "$ a ^(2) + b ^(2) $" (typ ".math\n    a^2 + b^2\n")
                && has "```\n\\foo{x}\n```" (typ ".math\n    \\foo{x}\n")
                && typstMath "a^2 + b^2" == Just "a ^(2) + b ^(2)"
                && typstMath "\\frac{1}{x_{i}}" == Just "frac(1, x _( i ))"
                && typstMath "\\sum_{i=1}^n \\alpha_i" == Just "sum _( i =1)^(n) alpha _(i)"
                && typstMath "\\sqrt{x}\\le y" == Just "sqrt( x ) <= y"
                && typstMath "\\text{if } x" == Just "\"if \" x"
                && isNothing (typstMath "\\unknown{x}") && isNothing (typstMath "x \\over y")
                -- tables, figures, columns, labels
                && has "#table(\n  columns: 3,\n  stroke: none,\n  align: (left, center, right,)," (typ ">@  lcr\n>   a\n>   b\n>R  c\n")
                && has "table.cell(align: right)[c]" (typ ">@  lcr\n>   a\n>   b\n>R  c\n")
                && has "table.hline()," (typ ">@  lcr\n>-\n>   a\n>   b\n>   c\n>-\n")
                && has "#figure(\n" (typ ">^  Cap\n>   a\n") && has "caption: [Cap]" (typ ">^  Cap\n>   a\n")
                && has "#figure([\n#image(\"z.jpg\")\n\n], caption: [A zebra])" (typ "figure\nimage z.jpg\ncaption A zebra\n")
                && has "#columns(2)[\n" (typ "columns 2\n") && has "]\n" (typ "columns 2\nendcolumns\n")
                && has "#pagebreak()" (typ "newpage\n")
                && has "#metadata(none) <sec:a>" (typ "=   A\nlabel sec:a\n")
                && has "#link(<sec:a>)[1]" (typ "tableofcontents\n\n=   A\nlabel sec:a\n\n.   See \\<sec:a>.\n")
                -- citations and the bibliography are Typst's own
                && let withBib src = renderDocument typstBackend defaultConfig { oBib = snd (parseBib "@book{a, title = {T}}\n@book{b, title = {U}}") }
                                                    (parse (lex ("@bibliography refs\n@bibstyle alpha\n\n" ++ src)))
                   in  has "#cite(<a>)" (withBib ".   x \\cite{a}\n\nbibliography\n")
                       && has "#cite(<a>, supplement: [p. 3])" (withBib ".   x \\cite{a|p. 3}\n\nbibliography\n")
                       && has "#cite(<a>) #cite(<b>)" (withBib ".   x \\cite{a,b}\n\nbibliography\n")
                       && has "#text(fill: red)[?]" (withBib ".   x \\cite{zz}\n\nbibliography\n")
                       && has "#cite(<b>, form: none)" (withBib ".   x \\nocite{b}\n\nbibliography\n")
                       && has "#bibliography(\"refs.bib\", style: \"alphanumeric\")" (withBib ".   x \\cite{a}\n\nbibliography\n")
                       && has ", full: true)" (withBib ".   x \\nocite{*}\n\nbibliography\n")
                       && not (has "#bibliography" (withBib ".   x\n")))
    , ("a macro can have text for one backend",
            let via b s = toTeX defaultConfig (parse (map snd (expandMacros (MacroEnv isReserved b) (lexLocated "f" s))))
                msgs b s = [ m | (TControl ".error", TBlock m) <- zip ts (drop 1 ts) ]
                    where ts = map snd (expandMacros (MacroEnv isReserved b) (lexLocated "f" s))
                two = "define who latex\n    .   TeX\n\ndefine who html\n    .   Web\n\n"
            in  via "latex" (two ++ "who\n") == translate ".   TeX\n"
                && via "html" (two ++ "who\n") == translate ".   Web\n"
                -- the text for no backend in particular is the other one
                && via "html" (two ++ "define who\n    .   Any\n\nwho\n") == translate ".   Web\n"
                && via "latex" ("define who\n    .   Any\n\ndefine who html\n    .   Web\n\nwho\n")
                    == translate ".   Any\n"
                -- a text for a backend replaces the one for that backend only
                && via "latex" (two ++ "define who latex\n    .   TeX2\n\nwho\n") == translate ".   TeX2\n"
                && via "html" (two ++ "define who latex\n    .   TeX2\n\nwho\n") == translate ".   Web\n"
                -- inline macros too, and the words can come in any order
                && via "latex" ("define n inline latex\n    TeX\n\ndefine n html inline\n    Web\n\n.   a \\n b\n")
                    == translate ".   a TeX b\n"
                && via "html" ("define n inline latex\n    TeX\n\ndefine n html inline\n    Web\n\n.   a \\n b\n")
                    == translate ".   a Web b\n"
                && msgs "latex" "define x html\n    .   w\n\nx\n" == ["macro `x' has no text for latex"]
                && msgs "html" "define x inline html\n    w\n\n.   \\x\n" == []
                && msgs "latex" "define x inline html\n    w\n\n.   \\x\n" == ["macro `x' has no text for latex"]
                && msgs "latex" "define x latex html\n    .   w\n" == ["define: `x' is given the same kind of word twice"]
                && msgs "latex" "define x pdf\n    .   w\n"
                    == ["define: unexpected `pdf' after the name of the macro (expected inline, latex, html or typst)"])
    , ("inline macros are replaced inside the text of blocks",
            let viaMacros s = toTeX defaultConfig (parse (map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))))
                tm = "define tm inline\n    Simplex(TM)\n\n"
            in  viaMacros (tm ++ ".   Use \\tm and \\tm{}, \\tm.\n")
                    == translate ".   Use Simplex(TM) and Simplex(TM), Simplex(TM).\n"
                && viaMacros (tm ++ "=   About \\tm\n") == translate "=   About Simplex(TM)\n"
                && viaMacros (tm ++ "*   \\tm\n*   two\n") == translate "*   Simplex(TM)\n*   two\n"
                && viaMacros "define b inline\n    **%1**-%2\n\n.   \\b{x|y} z \\b{a \\| b|c}\n"
                    == translate ".   **x**-y z **a | b**-c\n"
                -- the arguments can use macros, and macros use macros
                && viaMacros "define i inline\n    <%1>\n\n.   \\i{a \\i{b} c}\n"
                    == translate ".   <a <b> c>\n"
                && viaMacros (tm ++ "define two\n    .   \\tm and \\tm\n\ntwo\n")
                    == translate ".   Simplex(TM) and Simplex(TM)\n"
                -- code, and the text of a macro of blocks, are not touched
                && viaMacros (tm ++ ".   \\#\\tm# and \\!\\tm!\n") == translate ".   \\#\\tm# and \\!\\tm!\n"
                && viaMacros (tm ++ ".code\n    \\tm\n") == translate ".code\n    \\tm\n"
                -- symbols, and other backslashes, are left to the translator
                && viaMacros (tm ++ ".   \\alpha \\break \\tmx \\* \\\\tm\n")
                    == translate ".   \\alpha \\break \\tmx \\* \\\\tm\n"
                && viaMacros ".   \\alpha \\unknown\n" == translate ".   \\alpha \\unknown\n")
    , ("inline macro mistakes are errors at the place of use",
            let msgs s = [ m | (TControl ".error", TBlock m) <- zip ts (drop 1 ts) ]
                    where ts = map snd (expandMacros (MacroEnv isReserved "latex") (lexLocated "f" s))
                b = "define b inline\n    %1%2\n\n"
            in  msgs (b ++ ".   a \\zz b\n") == []
                && msgs "define alpha inline\n    x\n" == ["`alpha' is a symbol of simplex and cannot be an inline macro"]
                && msgs "define a-b inline\n    x\n" == ["`a-b' cannot be the name of an inline macro (letters only)"]
                && msgs (b ++ ".   \\b{x}\n") == ["macro `b' takes 2 arguments, but is given 1"]
                && msgs (b ++ ".   \\b{x|y\n") == ["the arguments of macro `b' are not closed (missing })"]
                && length (msgs "define r inline\n    \\r\n\n.   \\r\n") == 1)
    -- the syntax of macros stays consistent with the language: nothing the
    -- language already has can be redefined, and the names of the two kinds
    -- are told apart in the same way
    , ("no command or symbol of the language can be the name of a macro",
            let refused = isReserved
                cmds = knownCommands ++ map fst knownLengths ++ map fst specialCommands
                       ++ ["define", "image", "ignore"]
                syms = knownSymbols ++ map fst specialSymbols
                defines name kind = [ m | (TControl ".error", TBlock m)
                        <- let ts = map snd (expandMacros (MacroEnv isReserved "latex")
                                        (lexLocated "f" ("define " ++ name ++ kind ++ "\n    x\n")))
                           in zip ts (drop 1 ts) ]
            in  not (null cmds) && not (null syms)
                && all (refused False) cmds && all (refused True) syms
                && all (\n -> length (defines n "") == 1) cmds
                && all (\n -> length (defines n " inline") == 1) (filter (all (\c -> c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z')) syms)
                -- a command is no symbol, and the other way round, so a name can be
                -- a block macro and an inline macro at once only if it is neither
                && null (defines "fresh" "") && null (defines "fresh" " inline")
                && not (isReserved True "fresh") && not (isReserved False "fresh"))
    , ("with @mathml the formulas are MathML, and what is not understood stays to MathJax",
            let ml d s = texToMathML d s
                has' t x = maybe False (t `isInfixOf`) x
                mathmlHtml src = let Document bs ps = parse (lex src)
                                 in  concat (mathmlPages ps (renderPages htmlBackend defaultConfig (Document bs ps)))
                ok = mathmlHtml "@mathml\n\n=   T\n\n.   A formula $a^2 + \\frac{b}{c}$ and\n\n.math\n    \\sum_{i=1}^n x_i\n"
                mixed = mathmlHtml "@mathml\n\n=   T\n\n.   A formula $a^2$ and $\\unknown{x}$.\n"
            in  has' "<msup><mi>a</mi><mn>2</mn></msup>" (ml False "a^2")
                && has' "<mfrac><mi>a</mi><mi>b</mi></mfrac>" (ml False "\\frac{a}{b}")
                && has' "<msqrt>" (ml False "\\sqrt{x}") && has' "<mroot>" (ml False "\\sqrt[3]{x}")
                && has' "<munderover><mo>\8721</mo>" (ml True "\\sum_{i=1}^n x_i")
                && has' "<msubsup><mo>\8721</mo>" (ml False "\\sum_{i=1}^n x_i")
                && has' "<mi>\945</mi>" (ml False "\\alpha")
                && has' "display=\"block\"" (ml True "x") && not (has' "display=" (ml False "x"))
                && has' "<mtable>" (ml True "\\begin{pmatrix} a & b \\\\ c & d \\end{pmatrix}")
                && has' "<mtext>if </mtext>" (ml False "\\text{if } x")
                && has' "annotation encoding=\"application/x-tex\">a&lt;b" (ml False "a<b")
                -- tags, labels, styles and the alignment of columns
                && has' "<span class=\"tag\">(1)</span>" (ml True "x \\tag{1}")
                && has' "<span class=\"tag\">Gauss</span>" (ml True "x \\tag*{Gauss}")
                && has' "<span class=\"eqn\" id=\"eq:a\"><math" (ml True "x \\label{eq:a}")
                && not (has' "tag" (ml True "x \\notag")) && not (has' "nonumber" (ml True "x \\nonumber"))
                && has' ">x</annotation>" (ml True "x \\tag{1}")
                && isNothing (ml False "x \\tag{1}") && isNothing (ml True "x \\tag{1} \\tag{2}")
                && isNothing (ml True "x \\label{a b}") && isNothing (ml True "x \\tag{\\alpha}")
                && has' "<mstyle displaystyle=\"true\"><mrow><munderover><mo>\8721</mo>" (ml False "\\displaystyle \\sum_{i}^{n} x")
                && has' "<msubsup><mo>\8721</mo>" (ml False "\\textstyle \\sum_{i}^{n} x")
                && has' "<mtd columnalign=\"right\"><mrow><mi>a</mi></mrow></mtd><mtd columnalign=\"left\">" (ml True "\\begin{aligned} a &= b \\\\ c &= d \\end{aligned}")
                && has' "<mtd columnalign=\"left\"><mrow><mn>1</mn></mrow></mtd><mtd><mrow><mn>22</mn>" (ml True "\\begin{array}{lcr} 1 & 22 & 333 \\end{array}")
                && has' "<mtd columnalign=\"right\"><mrow><mn>333</mn>" (ml True "\\begin{array}{lcr} 1 & 22 & 333 \\end{array}")
                -- a smaller size, a slash through a relation
                && has' "<mstyle displaystyle=\"false\" scriptlevel=\"+1\">" (ml False "x \\scriptstyle y")
                && has' "<mstyle displaystyle=\"false\" scriptlevel=\"+2\">" (ml False "\\scriptscriptstyle y")
                && has' "<mo>\8800</mo>" (ml False "a \\not= b") && has' "<mo>\8713</mo>" (ml False "a \\not\\in B")
                && has' "<mo>\8802</mo>" (ml False "a \\not\\equiv b")
                && isNothing (ml False "a \\not x") && isNothing (ml False "a \\not")
                -- every line of an align has its own tag, in a column after the formula
                && has' "<mtext>(1)</mtext>" (ml True "\\begin{align} a &= b \\tag{1} \\\\ c &= d \\tag{2} \\end{align}")
                && has' "<mtext>(2)</mtext>" (ml True "\\begin{align} a &= b \\tag{1} \\\\ c &= d \\tag{2} \\end{align}")
                && has' "<mtext>Q</mtext>" (ml True "\\begin{align} a &= b \\tag*{Q} \\\\ c &= d \\end{align}")
                && has' "<mtd columnalign=\"right\"><mrow></mrow></mtd></mtr>" (ml True "\\begin{align} a &= b \\tag{1} \\\\ c &= d \\end{align}")
                && not (has' "<mtext>" (ml True "\\begin{align} a &= b \\\\ c &= d \\label{x} \\end{align}"))
                && isNothing (ml True "\\begin{align} a &= b \\tag{1} \\tag{2} \\end{align}")
                && isNothing (ml False "\\begin{align} a &= b \\tag{1} \\end{align}")
                && isNothing (ml False "\\unknown{x}") && isNothing (ml False "{a") && isNothing (ml False "a}")
                && isNothing (ml False "\\frac{a}") && isNothing (ml False "x \\over y")
                && "<math " `isInfixOf` ok && not ("MathJax" `isInfixOf` ok) && not ("\\(" `isInfixOf` ok) && not ("\\[" `isInfixOf` ok)
                && "<math " `isInfixOf` mixed && "\\(\\unknown{x}\\)" `isInfixOf` mixed && "MathJax" `isInfixOf` mixed
                -- code is left alone
                && fst (mathmlPage "<code>\\(a^2\\)</code>") == "<code>\\(a^2\\)</code>")
    , ("\\ref and \\eqref are references, and a formula's labels stand for its tag",
            let src = "=   T\n\n.   See \\ref{eq:e} and \\eqref{eq:e}.\n\n.math\n    E = mc^2 \\tag{1} \\label{eq:e}\n"
                doc = parse (lex src)
                h = renderDocument htmlBackend defaultConfig doc
                t = renderDocument typstBackend defaultConfig doc
                l = toTeX defaultConfig doc
            in  parseInline "\\ref{a}" == [Ref "a"]
                && parseInline "\\eqref{a}" == [Text "(", Ref "a", Text ")"]
                && parseInline "\\ref{a b}" /= [Ref "a b"] && parseInline "\\ref{}" /= [Ref ""]
                -- HTML: the number is the tag, the formula is the target
                && "<a href=\"#eq:e\">1</a> and (<a href=\"#eq:e\">1</a>)" `isInfixOf` h
                && "<div class=\"math\" id=\"eq:e\">" `isInfixOf` h && not ("\\label" `isInfixOf` h)
                -- Typst: the label is an anchor, so the link does not dangle
                && "#metadata(none) <eq:e>" `isInfixOf` t && "#link(<eq:e>)[1]" `isInfixOf` t
                && "quad (\"1\")" `isInfixOf` t
                -- LaTeX: \tag needs the starred equation of amsmath
                && "\\begin{equation*}" `isInfixOf` l && "\\ref{eq:e}" `isInfixOf` l
                && "\\begin{displaymath}" `isInfixOf` toTeX defaultConfig (parse (lex ".math\n    x\n")))
    , ("every line of an align has its own labels and tags",
            let src = "=   T\n\n.   See \\eqref{eq:a} and \\eqref{eq:b} and \\ref{eq:c}.\n\n.math\n    \\begin{align}\n      a &= b \\tag{1} \\label{eq:a} \\\\\n      c &= d \\tag{2} \\label{eq:b} \\\\\n      e &= f \\label{eq:c}\n    \\end{align}\n"
                doc = parse (lex src)
                h = renderDocument htmlBackend defaultConfig doc
                l = toTeX defaultConfig doc
            in  "(<a href=\"#eq:a\">1</a>) and (<a href=\"#eq:b\">2</a>)" `isInfixOf` h
                && "<div class=\"math\" id=\"eq:a\"><a id=\"eq:b\"></a><a id=\"eq:c\"></a>" `isInfixOf` h
                -- an environment of several lines is a display of its own
                && not ("displaymath" `isInfixOf` l) && not ("equation*" `isInfixOf` l)
                && "\\begin{align}" `isInfixOf` l && "\\tag{2}" `isInfixOf` l)
    , ("backends that set the numbers give the lines the numbers that LaTeX does",
            let refs = "See \\ref{e1} \\ref{a} \\ref{b} \\ref{c} \\ref{d} \\ref{z}.\n\n"
                eqs = ".equation\n    x \\label{e1}\n\n"
                    ++ ".math\n    \\begin{align}\n      p &= 1 \\label{a} \\\\\n      q &= 2 \\notag \\\\\n      r &= 3 \\tag{X} \\\\\n      s &= 4 \\label{d}\n    \\end{align}\n\n"
                    ++ ".math\n    \\begin{align*}\n      m &= 1\n    \\end{align*}\n\n"
                    ++ ".equation\n    z \\label{z}\n\n"
                    ++ ".math\n    \\begin{gather}\n      g \\label{b} \\\\\n      h \\label{c}\n    \\end{gather}\n"
                h = renderDocument htmlBackend defaultConfig (parse (lex (".   " ++ refs ++ eqs)))
                num k = "<a href=\"#" ++ k ++ "\">"
                chapters = renderDocument htmlBackend defaultConfig (parse (lex ("!!  A\n\n.equation\n    x\n\n.math\n    \\begin{align}\n      a \\\\ b\n    \\end{align}\n\n!!  B\n\n.equation\n    y \\label{y}\n\n.   \\ref{y}\n")))
            in  hasAll h [ num "e1" ++ "1</a>", num "a" ++ "2</a>", num "d" ++ "3</a>", num "z" ++ "4</a>"
                         , num "b" ++ "5</a>", num "c" ++ "6</a>" ]
                -- a line with a \tag or \notag takes no number, a starred environment none at all
                && "\\tag{X}" `isInfixOf` h
                && all (\k -> ("\\tag{" ++ show (k :: Int) ++ "}") `isInfixOf` h) [1 .. 6]
                && not ("\\tag{7}" `isInfixOf` h) && not ("\\tag{8}" `isInfixOf` h)
                -- LaTeX numbers by itself: its source has no tags put in
                && not ("\\tag{1}" `isInfixOf` toTeX defaultConfig (parse (lex (".   " ++ refs ++ eqs))))
                -- the numbers begin again in each chapter, with the chapter in them
                && all (\t -> ("\\tag{" ++ t ++ "}") `isInfixOf` chapters) ["1.1", "1.2", "1.3", "2.1"]
                && "href=\"#y\">2.1</a>" `isInfixOf` chapters)
    , ("a reference is tied to the word before it in TeX",
            renderInline (parseInline "Section \\<sec:a> and page \\(p).") == "Section~\\ref{sec:a} and page~\\pageref{p}."
            && renderInline (parseInline "See\n\\<x>") == "See~\\ref{x}"
            && renderInline (parseInline "*Figure* \\ref{f}") == "\\emph{Figure}~\\ref{f}"
            -- nothing to tie to at the start, and no space is no tie
            && renderInline (parseInline " \\<x>") == " \\ref{x}"
            && renderInline (parseInline "\\<x>") == "\\ref{x}"
            && renderInline (parseInline "\\eqref{x}") == "(\\ref{x})"
            && renderInline (parseInline "a \\cite{k}") == "a \\cite{k}")
    , ("a table with a caption is a float that LaTeX does not have to change",
            let t = translate ">^  Cap\n>   a\n>   b\n"
            in  "\\begin{table}[!ht]" `isInfixOf` t && not ("[!h]" `isInfixOf` t))
    , ("every template is sound, translates and builds without warnings",
            not (null templates)
            && length (nub templateNames) == length templateNames
            && all (\t -> not (null (tName t)) && not (null (tDescription t))
                          && null (map snd (warnings (parse (expanded (tText t)))))
                          && null (directiveWarns (tText t))
                          && "\\documentclass" `isInfixOf` toTeX defaultConfig (parse (expanded (tText t)))
                          && "<html" `isInfixOf` renderDocument htmlBackend defaultConfig (parse (expanded (tText t)))) templates
            -- the files that go with a template are not empty and have names without a path
            && all (\t -> all (\(f, c) -> not (null c) && takeFileName f == f) (tExtra t)) templates)
    , ("a problem block is reported with its message",
            map snd (warnings (parse (lex ".error\n    include cycle: a -> a\n\n.   x\n")))
            == ["include cycle: a -> a"])
    -- R2: text that starts with a non-ASCII character is text
    , ("non-ASCII text at column 0 is a paragraph, not a command",
            "\20013\25991 text here" `isInfixOf` translate "\20013\25991 text here\n"
            && null (warns "\20013\25991 text here\n\n.   after\n")
            && "caf" `isInfixOf` translate "\233 caf\233\n"
            && not ("Unknown" `isInfixOf` translate "\8220quoted\8221 start\n"))
    , ("a non-ASCII line continues the paragraph above it",
            "a \20013\25991" `isInfixOf` translate ".   a\n\20013\25991\n"
            && "after" `isInfixOf` translate "\20013 one\n\n.   after\n"
            && "\\newpage" `isInfixOf` translate "\20013 one\nnewpage\n")
    , ("an ASCII letter at column 0 is still a command",
            warns "newpage\n" == [] && warns "frobnicate\n" == ["unknown command: frobnicate"])
    -- R6: lengths
    , ("a length that is not a length is passed on and reported",
            "\\setlength{\\parskip}{banana}" `isInfixOf` translate "parskip banana\n"
            && length (warns "parskip banana\n") == 1
            && "not a TeX length" `isInfixOf` concat (warns "parskip banana\n"))
    , ("the whole line is the length, rubber lengths too",
            "\\setlength{\\parskip}{1pt plus 2pt minus 1pt}" `isInfixOf` translate "parskip 1pt plus 2pt minus 1pt\n"
            && null (warns "parskip 1pt plus 2pt minus 1pt\n"))
    , ("lengths with macros are not reported",
            null (warns "textwidth 0.9\\textwidth\n") && null (warns "parindent 1.5em\n"))
    , ("a length command without a length is reported",
            warns "parindent\n" == ["parindent needs a length"])
    -- R7: a backslash before a marker prints the marker
    , ("backslash escapes of the inline markers",
            "a * b \\_ c \\$ d / e \\textbackslash{} f"
                `isInfixOf` translate ".   a \\* b \\_ c \\$ d \\/ e \\\\ f\n")
    , ("an escaped marker does not start a span",
            "*a*" `isInfixOf` translate ".   \\*a\\*\n"
            && not ("emph" `isInfixOf` translate ".   \\*a\\*\n")
            && "//x" `isInfixOf` translate ".   \\//x\n"
            && not ("textsc" `isInfixOf` translate ".   \\//x\n"))
    -- R8: a heading takes the indented line below it (documented, kept)
    , ("a heading takes the indented line directly below it",
            "\\section*{Title more}" `isInfixOf` translate "=   Title\n    more\n\n.   para\n"
            && "\\section*{Title}" `isInfixOf` translate "=   Title\n\n    para\n")
    -- R9: heading titles start at their first letter
    , ("headings written with a word alias have no leading space",
            all (\(a, c) -> (c ++ "{S}") `isInfixOf` translate (a ++ "   S\n\n"))
                [(".section", "\\section*"), (".subsection", "\\subsection*"),
                 (".subsubsection", "\\subsubsection*"), (".chapter", "\\chapter"), (".part", "\\part")])
    -- R10: Latin letters are left to the engine in text, converted in math
    , ("accented letters are the same in text",
            "\228 \233 \246 \252 \248 \229 \230" `isInfixOf` translate ".   \228 \233 \246 \252 \248 \229 \230\n"
            && not ("\\text{" `isInfixOf` translate ".   \228 \233 \246\n"))
    , ("accented letters are converted in math",
            "\\text{\\\"a}" `isInfixOf` translate ".   $\228$\n"
            && "\\ensuremath{\\alpha}" `isInfixOf` translate ".   \945\n")
    -- R11: a directive that is given again
    , ("arrow paragraphs are not unknown blocks",
            all (\m -> null (warns (m ++ "  text\n"))) ["=>", "=!>", "<=", "<!=", "<=>", "<!>"])
    , ("a repeated directive is reported at the repetition",
            map (\(p, m) -> (showPos p, m))
                (directiveProblems (directivesOf (lexLocated "f" "@title A\n\n=   T\n\n@title B\n")))
            == [("f:5", "@title was already given at f:1; the last one is used")])
    , ("different directives are not repeated ones",
            null (directiveProblems (directivesOf (lexLocated "f" "@title A\n\n@authors B\n\n@date C\n"))))
    , ("directives know their position",
            map (\(n, v, p) -> (n, v, showPos p))
                (directivesOf (lexLocated "f" "=   T\n\n@title Hello\n\n@cjk\n"))
            == [("title", "Hello", "f:3"), ("cjk", "", "f:5")])
    -- R12: arguments that are not used
    , ("extra arguments to a command without arguments",
            warns "newpage now please\n" == ["`newpage' takes no arguments; ignoring: now please"]
            && warns "bold x\n" == ["`bold' takes no arguments; ignoring: x"])
    , ("extra arguments to commands with arguments",
            warns "image a.png b.png\n" == ["`image' takes 1 argument; ignoring: b.png"]
            && warns "image-size 1cm 2cm 3cm\n" == ["`image-size' takes 2 arguments; ignoring: 3cm"]
            && warns "label a b\n" == ["`label' takes 1 argument; ignoring: b"])
    , ("commands that take any number of arguments are not reported",
            null (warns "lipsum 1 2\n") && null (warns "figure h! x\n\nendfigure\n")
            && null (warns "figure\ncaption a b c d\nendfigure\n"))
    -- R13: groups that are not closed
    , ("columns that are not closed are reported",
            map snd (warnings (parse (lex "columns 2\n\n.   a\n")))
            == ["columns is not closed by endcolumns or reset before the end of the document"]
            && map fst (warnings (parse (lex ".   x\n\ncolumns 2\n\n.   a\n"))) == [1])
    , ("closed groups are not reported",
            null (warns "columns 2\n\n.   a\n\nendcolumns\n")
            && null (warns "columns 2\n\n.   a\n\nreset\n")
            && null (warns "figure\n\n.   a\ncaption c\n\nendfigure\n")
            && null (warns "columns 2\n\ncolumns 3\n\nendcolumns\n"))
    , ("a figure that is not closed is reported",
            warns "figure\n\n.   a\n" == ["figure is not closed by endfigure before the end of the document"])
    , ("closing what is not open is reported",
            warns "endcolumns\n" == ["endcolumns without an open columns"]
            && warns "endfigure\n" == ["endfigure without an open figure"]
            && warns "caption x\n" == ["caption outside a figure is ignored"])
    -- R14: unknown block names
    , ("a misspelled block name is reported with a suggestion",
            warns ".pyhton\n    x = 1\n"
            == ["unknown block `.pyhton' is shown as plain verbatim text; did you mean `.python'?"]
            && "did you mean `.verbatim'" `isInfixOf` concat (warns ".verbatm\n    x\n"))
    , ("an unknown block name far from every known one has no suggestion",
            warns ".frobnicate\n    x\n"
            == ["unknown block `.frobnicate' is shown as plain verbatim text"])
    , ("the known block names are not reported",
            all (\n -> null (warns ("." ++ n ++ "\n    x\n"))) (filter (/= "error") verbatimNames))
    , ("unknown block names are shown as written",
            "Unknown Block: ?\\_x\\_" `isInfixOf` translate "?_x_  text\n"
            && "frob\\_n" `isInfixOf` translate "frob_n 1\n")
    , ("plainTeX escapes every TeX special",
            plainTeX "a_b*c** {x} 100% #1 &c $d ~ ^ \\ < > |" ==
                "a\\_b*c** \\{x\\} 100\\% \\#1 \\&c \\$d \\textasciitilde{} \\textasciicircum{} \\textbackslash{} \\textless{} \\textgreater{} \\textbar{}")
    , ("html output loads xcolor once, with its options",
            "\\usepackage[usenames,dvipsnames,table]{xcolor}" `isInfixOf`
                toTeX defaultConfig { oLwarp = True } (parse (lex "= T\n\nx\n"))
            && not ("{color}" `isInfixOf` toTeX defaultConfig { oLwarp = True } (parse (lex "= T\n\nx\n")))
            && "{color}" `isInfixOf` translate "= T\n\nx\n")
    , ("lwarp directives only apply to lwarp output",
            "\\setcounter{FileDepth}{2}" `isInfixOf`
                toTeX defaultConfig { oLwarp = True } (parse (lex "@filedepth 2\n\n= T\n\nx\n"))
            && not ("FileDepth" `isInfixOf` translate "@filedepth 2\n\n= T\n\nx\n"))
    , ("lipsum is loaded only when used",
            "{lipsum}" `isInfixOf` translate "lipsum 1\n"
            && not ("{lipsum}" `isInfixOf` translate "= T\n\nx\n"))
    , ("valid directive values are kept",
            null (directiveProblems (directivesOf (lexLocated "f" "@fontsize 11pt\n\n@tocdepth 2\n\n@pagestyle fancy\n")))
            && "[a4paper,11pt]" `isInfixOf` translate "@fontsize 11pt\n\n= T\n\nx\n")
    , ("invalid directive values are dropped and reported",
            length (directiveProblems (directivesOf (lexLocated "f" "@fontsize big\n\n@filedepth {x}\n"))) == 2
            && not ("big" `isInfixOf` translate "@fontsize big\n\n= T\n\nx\n"))
    , ("code blocks use listings with the right language",
            "\\begin{lstlisting}[language = C]" `isInfixOf` translate ".c\n    int x;\n"
            && "\\begin{lstlisting}[language = python]" `isInfixOf` translate ".python\n    x = 1\n"
            && "\\begin{verbatim}" `isInfixOf` translate ".nosuchlanguage\n    x\n")
    , ("umlaut literates are correct",
            "{Ä}{{\\\"A}}1{Ü}{{\\\"U}}1" `isInfixOf` translate "" )
    , ("short LaTeX logs are shown whole",
            errorLines "no such tool\n" == ["no such tool"])
    , ("retex runs once and its errors are kept with their place",
            retexStep defOpts { optRetex = "/x/retex" } "doc" == Step "/x/retex" ["doc.tex"] True
            && errorLines "warning: w\n  --> a.tex:1:1\nerror: bad\n  --> a.tex:4:2\nhint: h\n  --> a.tex:5:5\n"
               == ["error: bad", "  --> a.tex:4:2"])
    , ("long LaTeX logs keep only error lines",
            errorLines "This is TeX\nx.tex:3: Undefined control sequence\n more\nend\n"
            == ["x.tex:3: Undefined control sequence"])
    , ("unknown command is reported",  map snd (warnings (parse (lex "frobnicate 1\n"))) == ["unknown command: frobnicate"])
    , ("warning points at the block index",
            warnings (parse (lex "= T\n\nfrobnicate 1\n")) == [(1, "unknown command: frobnicate")])
    , ("blocks know their line",
            snd (parseLocated (lexLocated "f" "=  T\n\nfrobnicate 1\n"))
            == [Pos "f" 1, Pos "f" 3])
    , ("directives do not shift block lines",
            snd (parseLocated (lexLocated "f" "@a b\n\n=  T\n\nfrobnicate 1\n"))
            == [Pos "f" 3, Pos "f" 5])
    , ("verbatim and list blocks know their line",
            snd (parseLocated (lexLocated "f" "=  T\n\n.python\n    x = 1\n\n*   one\n*   two\n\nfrobnicate\n"))
            == [Pos "f" 1, Pos "f" 3, Pos "f" 6, Pos "f" 9])
    , ("known command is not reported", null (warnings (parse (lex "lipsum 1\n"))))
    , ("an unclosed marker is reported",
            warns ".   a *b c\n" == ["`*' is not closed; the rest of the text is emphasised"]
            && warns ".   a _b c\n" == ["`_' is not closed; the rest of the text is underlined"]
            && warns ".   a **b c\n" == ["`**' is not closed; the rest of the text is bold"]
            && warns ".   a $b c\n" == ["`$' is not closed; the rest of the text is math"]
            && warns ".   a \\#b c\n" == ["`\\#' is not closed; the rest of the text is verbatim"])
    , ("an unclosed marker in a heading or list item is reported",
            length (warns "=   a *b\n") == 1 && length (warns "*   a *b\n") == 1)
    , ("closed markers and star shortcuts are not reported",
            null (warns ".   a *b* **c** _d_ //e// $f$ \\#g# \\^h^ \\[u t] \\<l> \\(p) 2 * 3\n"))
    , ("a backend can be replaced piece by piece",
            renderDocument latexBackend { bHead = \_ _ _ -> "<", bFoot = \_ _ -> ">"
                                        , bParagraph = \i -> "P(" ++ renderInline i ++ ")"
                                        , bHeading = \_ _ i -> "H(" ++ renderInline i ++ ")" }
                           defaultConfig (parse (lex "=   T *x*\n\n.   hi\n"))
            == "<H(T \\emph{x})P(hi)>")
    , ("html: structure of a small document",
            html "@title T & U\n\n=   Head *em*\n\n.   Text with a < b and \\#code#.\n\n*   one\n*   two\n"
            `hasAll` [ "<title>T &amp; U</title>", "<h2 id=\"heading-0\">Head <em>em</em></h2>"
                     , "<p>Text with a &lt; b and <code>code</code>.</p>"
                     , "<ul>\n<li>one</li>\n<li>two</li>\n</ul>" ])
    , ("html: text and attributes are escaped",
            "<script>" `notInfixOf` html ".   <script>alert(1)</script> \\[javascript:alert(1) x]\n"
            && "href=\"#\"" `isInfixOf` html ".   \\[javascript:alert(1) x]\n")
    , ("html: urls keep http and relative links only",
            map safeUrl ["http://a.b/c", "mailto:x@y", "a/b.html", "JavaScript:x", "data:text/html,x", "#sec"]
            == ["http://a.b/c", "mailto:x@y", "a/b.html", "#", "#", "#sec"])
    , ("html: MathJax is loaded only for documents with math",
            not ("MathJax" `isInfixOf` html ".   plain \\alpha and \\infty\n")
            && "MathJax" `isInfixOf` html ".   a $x^2$ b\n"
            && "MathJax" `isInfixOf` html ".math\n    x = 1\n")
    , ("html: symbols become characters",
            "\945\8734" `isInfixOf` html ".   \\alpha \\infty\n")
    , ("html: nested lists, descriptions and tables",
            html "*   a\n**  b\n*   c\n" `hasAll` [ "<li>a<ul>\n<li>b</li>\n</ul>\n</li>", "<li>c</li>" ]
            && html ":   term: explanation\n" `hasAll` [ "<dt>term</dt>", "<dd> explanation</dd>" ]
            && html ">   a\n>   b\n" `hasAll` [ "<table>", "<td>a</td>", "<td>b</td>" ])
    , ("html: figures, images and columns",
            html "figure\nimage x.png\ncaption Hi\nendfigure\n"
            `hasAll` [ "<figure>", "<img src=\"x.png\"", "<figcaption>Figure 1: Hi</figcaption>", "</figure>" ]
            && html "columns 2\n\n.   a\n\nendcolumns\n" `hasAll` [ "column-count:2", "</div>" ])
    , ("html: table of contents and section numbers",
            html "tableofcontents\n\n=   A\n\n==  B\n\n==  C\n\n=   D\n"
            `hasAll` [ "<nav class=\"toc\">", "<a href=\"#heading-1\"><span class=\"num\">1</span> A</a>"
                     , "<span class=\"num\">1.2</span> C</a>", "<span class=\"num\">2</span> D</a>"
                     , "<h2 id=\"heading-1\"><span class=\"num\">1</span> A</h2>"
                     , "<h3 id=\"heading-3\"><span class=\"num\">1.2</span> C</h3>" ]
            && "<li><a href=\"#heading-1\"><span class=\"num\">1</span> A</a>\n<ol>" `isInfixOf` html "tableofcontents\n\n=   A\n\n==  B\n")
    , ("html: no numbers and no contents without tableofcontents",
            not ("class=\"num\"" `isInfixOf` html "=   A\n\n==  B\n") && not ("<nav" `isInfixOf` html "=   A\n"))
    , ("html: chapters number their sections, tocdepth limits the contents",
            "<span class=\"num\">2.1</span> S" `isInfixOf` html "tableofcontents\n\n!!  X\n\n!!  Y\n\n=   S\n"
            && "href=\"#heading-1\"" `isInfixOf` html "@tocdepth 1\n\ntableofcontents\n\n=   A\n\n==  B\n"
            && not ("href=\"#heading-2\"" `isInfixOf` html "@tocdepth 1\n\ntableofcontents\n\n=   A\n\n==  B\n"))
    , ("latex: the table of contents stays a command",
            "\\tableofcontents\n" `isInfixOf` translate "tableofcontents\n\n=   A\n")
    , ("html: math can come from a local KaTeX or MathJax",
            html "@katex vendor/katex/\n\n.   a $x$ b\n"
            `hasAll` [ "href=\"vendor/katex/katex.min.css\"", "src=\"vendor/katex/katex.min.js\""
                     , "src=\"vendor/katex/contrib/auto-render.min.js\"", "renderMathInElement" ]
            && not ("jsdelivr" `isInfixOf` html "@katex vendor/katex\n\n.   a $x$ b\n")
            && "src=\"js/mj.js\"" `isInfixOf` html "@mathjax js/mj.js\n\n.   a $x$ b\n"
            && not ("jsdelivr" `isInfixOf` html "@mathjax js/mj.js\n\n.   a $x$ b\n")
            && "jsdelivr" `isInfixOf` html ".   a $x$ b\n"
            && not ("katex" `isInfixOf` html "@katex k\n\n.   no math\n"))
    , ("html: a bad address for the math library is reported",
            length (directiveProblems (directivesOf (lexLocated "f" "@katex a\"b\n\n@mathjax x y\n"))) == 2)
    , ("html: footnotes become end notes",
            html ".   One\\^first note^ and two\\^^http://x.org more^.\n\n.   Three\\^third^.\n"
            `hasAll` [ "<sup class=\"fnref\"><a id=\"fnref-1\" href=\"#fn-1\">1</a></sup>"
                     , "id=\"fnref-2\"", "id=\"fnref-3\""
                     , "<li id=\"fn-1\" value=\"1\">first note <a class=\"back\" href=\"#fnref-1\">"
                     , "<a href=\"http://x.org\"><code>http://x.org</code> \8211 more</a>", "<li id=\"fn-3\" value=\"3\">third " ]
            && not ("<span class=\"footnote\">" `isInfixOf` html ".   a\\^n^\n"))
    , ("html: footnotes in lists, headings and emphasis are numbered in order",
            html "=   H\\^h^\n\n*   item\\^i^\n\n.   *em\\^e^*\n"
            `hasAll` [ "href=\"#fn-1\"", "href=\"#fn-2\"", "href=\"#fn-3\""
                     , "<li id=\"fn-1\" value=\"1\">h ", "<li id=\"fn-3\" value=\"3\">e " ])
    , ("html: the endnotes command writes the notes so far",
            let d = html ".   a\\^one^\n\nendnotes\n\n.   b\\^two^\n"
            in  length (filter (== "<section class=\"notes\">") (lines d)) == 2
                && "<li id=\"fn-2\" value=\"2\">two " `isInfixOf` d
                && not ("fn-1\" value=\"1\">one" `isInfixOf` (snd (breakOn "<li id=\"fn-2\"" d))))
    , ("html: references show the number of the section or figure",
            html "tableofcontents\n\n=   A\n\nlabel a\n\n==  B\n\nlabel b\n\nfigure\nlabel f\nendfigure\n\n.   See \\<a>, \\<b>, \\<f>, \\<zz>.\n"
            `hasAll` [ "<a href=\"#a\">1</a>", "<a href=\"#b\">1.1</a>", "<a href=\"#f\">1</a>"
                     , "<a href=\"#zz\">zz</a>" ])
    , ("html: references show the label when sections are not numbered",
            "<a href=\"#a\">a</a>" `isInfixOf` html "=   A\n\nlabel a\n\n.   See \\<a>.\n")
    , ("latex: references and footnotes are left to LaTeX",
            "\\footnote{n}" `isInfixOf` translate ".   a\\^n^\n"
            && "\\ref{a}" `isInfixOf` translate "=   A\n\nlabel a\n\n.   See \\<a>.\n")
    , ("html: footnotes and references work in table cells and captions",
            html "tableofcontents\n\n=   A\n\nlabel a\n\n>^  Top\\^cap^\n>   x\\^cell^\n>   see \\<a>\n"
            `hasAll` [ "<caption>Top<sup class=\"fnref\"><a id=\"fnref-1\" href=\"#fn-1\">1</a></sup></caption>"
                     , "<td>x<sup class=\"fnref\"><a id=\"fnref-2\" href=\"#fn-2\">2</a></sup></td>"
                     , "<td>see <a href=\"#a\">1</a></td>"
                     , "<li id=\"fn-1\" value=\"1\">cap ", "<li id=\"fn-2\" value=\"2\">cell " ])
    , ("html: code and math cells are not parsed for markup",
            html ".   t\n\n>#  \\^x^\n>$  \\^y^\n" `hasAll` [ "<code>\\^x^</code>" ]
            && not ("id=\"fnref-" `isInfixOf` html ">#  \\^x^\n"))
    , ("html: notes in a table are numbered with the notes around it",
            html ".   a\\^one^\n\n>   b\\^two^\n\n.   c\\^three^\n"
            `hasAll` [ "id=\"fnref-1\"", "<td>b<sup class=\"fnref\"><a id=\"fnref-2\"", "id=\"fnref-3\"" ])
    , ("html: filedepth splits the document into pages",
            let ps = htmlPages "@filedepth 1\n\n@title T\n\ntableofcontents\n\n=   One\n\nlabel one\n\n.   See \\<two>.\n\n=   Two\n\nlabel two\n\n.   Back \\<one> and note\\^n^.\n\n=   Three\n"
            in  length ps == 4
                && all (\p -> "<!DOCTYPE html>" `isPrefixOf` p && "</html>\n" `isSuffixOf` p) ps
                && "<h1 class=\"title\">T</h1>" `isInfixOf` (ps !! 0)
                && not ("<h1 class=\"title\">" `isInfixOf` (ps !! 1))
                && "<h2 id=\"heading-4\"><span class=\"num\">2</span> Two</h2>" `isInfixOf` (ps !! 2)
                && not ("<h2 id=\"heading-4\">" `isInfixOf` (ps !! 0)))
    , ("html: pages link to each other",
            let ps = htmlPages "@filedepth 1\n\n@title T\n\ntableofcontents\n\n=   One\n\nlabel one\n\n.   See \\<two>.\n\n=   Two\n\nlabel two\n\n.   Back \\<one> and note\\^n^.\n\n=   Three\n"
            in  "<nav class=\"pages\"><span></span><span></span><a href=\"doc-1.html\">Next &raquo;</a></nav>" `isInfixOf` (ps !! 0)
                && hasAll (ps !! 1) [ "<a href=\"doc.html\">&laquo; Previous</a><a href=\"doc.html\">Top</a><a href=\"doc-2.html\">Next &raquo;</a>" ]
                && "<a href=\"doc-2.html\">&laquo; Previous</a><a href=\"doc.html\">Top</a><span></span>" `isInfixOf` (ps !! 3))
    , ("html: the contents and references find the right page",
            let ps = htmlPages "@filedepth 1\n\n@title T\n\ntableofcontents\n\n=   One\n\nlabel one\n\n.   See \\<two>.\n\n=   Two\n\nlabel two\n\n.   Back \\<one> and note\\^n^.\n\n=   Three\n"
            in  hasAll (ps !! 0) [ "<a href=\"doc-1.html#heading-1\"><span class=\"num\">1</span> One</a>"
                                 , "<a href=\"doc-2.html#heading-4\"><span class=\"num\">2</span> Two</a>"
                                 , "<a href=\"doc-3.html#heading-7\">" ]
                && "See <a href=\"doc-2.html#two\">2</a>" `isInfixOf` (ps !! 1)
                && "Back <a href=\"doc-1.html#one\">1</a>" `isInfixOf` (ps !! 2)
                && "<a href=\"#heading-4\">" `notInfixOf` (ps !! 0))
    , ("html: end notes stay on their page, the numbers go on",
            let ps = htmlPages "@filedepth 1\n\n@title T\n\ntableofcontents\n\n=   One\n\nlabel one\n\n.   See \\<two>.\n\n=   Two\n\nlabel two\n\n.   Back \\<one> and note\\^n^.\n\n=   Three\n"
            in  "<li id=\"fn-1\" value=\"1\">n " `isInfixOf` (ps !! 2)
                && not ("<section class=\"notes\">" `isInfixOf` (ps !! 0))
                && not ("<section class=\"notes\">" `isInfixOf` (ps !! 1))
                && not ("<section class=\"notes\">" `isInfixOf` (ps !! 3))
                && "<li id=\"fn-2\" value=\"2\">m " `isInfixOf` (htmlPages "@filedepth 1\n\n=  A\n\n.   a\\^n^\n\n=  B\n\n.   b\\^m^\n" !! 1))
    , ("html: figures are numbered across pages",
            "Figure 2: y" `isInfixOf` (htmlPages "@filedepth 1\n\n=  A\n\nfigure\ncaption x\nendfigure\n\n=  B\n\nfigure\ncaption y\nendfigure\n" !! 1))
    , ("html: only headings up to the depth start a page, and the first block does not",
            length (htmlPages "@filedepth 1\n\n=  A\n\n=  B\n") == 2
            && length (htmlPages "@filedepth 1\n\n=  A\n\n==  B\n\n=  C\n") == 2
            && length (htmlPages "@filedepth 2\n\n=  A\n\n==  B\n\n=  C\n") == 3
            && length (htmlPages "@filedepth 0\n\n=  A\n\n=  B\n") == 1
            && length (htmlPages "@filedepth 0\n\n!!  A\n\n=  S\n\n!!  B\n") == 2
            && length (htmlPages "=  A\n\n=  B\n") == 1
            && length (htmlPages ".  x\n") == 1)
    , ("html: a file name with spaces is written as an address",
            let ps = renderPages htmlBackend defaultConfig { oBase = "my doc" } (parse (lex "@filedepth 1\n\n=  A\n\n.  x\n\n=  B\n"))
            in  "href=\"my%20doc-1.html\"" `isInfixOf` (ps !! 0) && "href=\"my%20doc.html\"" `isInfixOf` (ps !! 1))
    , ("html: page references point at the label, in the right file",
            let ps = htmlPages "@filedepth 1\n\ntableofcontents\n\n=  A\n\nlabel a\n\n=  B\n\n.  See \\(a), \\(nolabel).\n"
            in  "See <a href=\"doc-1.html#a\">1</a>, <a href=\"#nolabel\">nolabel</a>." `isInfixOf` (ps !! 2))
    , ("html: a document of one page has no navigation",
            not ("<nav class=\"pages\">" `isInfixOf` html "=  A\n\n.  x\n")
            && length (renderPages latexBackend defaultConfig (parse (lex "@filedepth 1\n\n=  A\n\n=  B\n"))) == 1)
    , ("html: math is written for MathJax, without ensuremath",
            let d = html ".math\n    \\int_0^1 x\\,dx = \\alpha x + \\sum_i y_i\n"
            in  "\\[\\int_0^1 x\\,dx = \\alpha x + \\sum_i y_i\\]" `isInfixOf` d
                && not ("ensuremath" `isInfixOf` d))
    , ("html: inline math and math cells also lose ensuremath",
            "\\(\\alpha x\\)" `isInfixOf` html ".   $\\alpha x$\n"
            && "\\(\\sum_i x_i\\)" `isInfixOf` html ">$  \\sum_i x_i\n"
            && not ("ensuremath" `isInfixOf` html ".   $\\alpha\\beta \\Gamma$\n\n>$  \\infty\n"))
    , ("html: text gets the dashes and quotes TeX makes",
            "a \8211 b \8212 c \8220q\8221 it\8217s \8216x\8217" `isInfixOf` html ".   a -- b --- c ``q'' it's `x'\n"
            && "<code>a--b</code>" `isInfixOf` html ".   \\#a--b#\n"
            && "<pre><code>a--b &#39;q&#39;" `isInfixOf` html ".verbatim\n    a--b 'q'\n")
    , ("html: the page works in both colour schemes",
            let d = html ".   x\n"
            in  "color-scheme: light dark" `isInfixOf` d
                -- the dark colours must come after the light ones to win
                && inOrder d [ "pre { background: #f4f4f4", "@media (prefers-color-scheme: dark)", "pre { background: #2b2b2b" ]
                && inOrder d [ ".error { color: #b00020", "@media (prefers-color-scheme: dark)", ".error { color: #ff6b81" ])
    , ("html: a tinted cell keeps dark text in either colour scheme",
            "background:#f8c8c8;color:#000;" `isInfixOf` html ">   a\n>red  b\n")
    , ("html: a table scrolls by itself on a narrow screen",
            hasAll (html ">   a\n>   b\n") [ "<div class=\"table-wrap\">\n<table>", "</table>\n</div>" ]
            && ".table-wrap { overflow-x: auto" `isInfixOf` html ".   x\n"
            && "overflow-wrap: anywhere" `isInfixOf` html ".   x\n")
    , ("html: the page has a stylesheet for paper",
            let d = html ".   x\n"
            in  inOrder d [ "@media (prefers-color-scheme: dark)", "@media print", "color-scheme: light; }" ]
                && hasAll d [ "nav.pages, a.back { display: none; }", "h1, h2, h3, h4 { break-after: avoid; }"
                            , "white-space: pre-wrap", "attr(href)" ])
    , ("html: a link with text can show its address on paper",
            "<a class=\"named\" href=\"http://x.org\">Example</a>" `isInfixOf` html ".   \\[http://x.org Example]\n"
            && not ("class=\"named\"" `isInfixOf` html ".   \\[http://x.org]\n")
            && not ("class=\"named\"" `isInfixOf` html ".   \\{http://x.org Example}\n"))
    , ("html: a document still open at the end is closed",
            html "figure\n\n.   a\n" `hasAll` [ "</figure>\n</main>" ])
    , ("html: LaTeX-only parts are left out",
            not ("documentclass" `isInfixOf` html ".   a\n")
            && "LaTeX block left out" `isInfixOf` html ".latex\n    \\foo\n")
    , ("an unclosed marker is reported on its own line",
            warnLines ".   one\n    two *three\n    four\n" == [(1, "`*' is not closed; the rest of the text is emphasised")]
            && warnLines ".   one\n    two\n    three _four\n" == [(2, "`_' is not closed; the rest of the text is underlined")]
            && map fst (warnLines "=   Title *x\n") == [0]
            && map fst (warnLines ".   a *b\n    c _d\n") == [0, 1])
    , ("the line of a marker in a definition counts from the term",
            map fst (warnLines ":=  Term: some *text\n") == [0]
            && map fst (warnLines ":=  Term\n    on two lines: some *text\n") == [1])
    , ("items are named when there are several",
            map snd (warnLines "*   a *b\n") == ["`*' is not closed; the rest of the text is emphasised"]
            && map snd (warnLines "*   fine\n*   a *b\n")
               == ["item 2: `*' is not closed; the rest of the text is emphasised"]
            && map snd (warnLines ":   t: d\n:   u: v *x\n")
               == ["item 2: `*' is not closed; the rest of the text is emphasised"])
    , ("arrow paragraphs and remarks are checked too",
            length (warns "=>  a *b\n") == 1 && length (warns ":-  t: a *b\n") == 1)
    , ("an empty heading is reported",
            warns "=\n\n.   x\n" == ["empty heading"] && null (warns "=   T\n"))
    , ("a directive that needs a value and has none is reported",
            directiveWarns "@tocdepth\n\n@margin-left\n\n@css\n\n=   T\n"
            == ["@tocdepth needs a value", "@margin-left needs a value", "@css needs a value"])
    , ("directives that may be empty are not reported",
            null (directiveWarns "@lhead\n\n@rhead\n\n@date\n\n@title\n\n@cjk\n\n@draft\n\n@book\n\n=   T\n"))
    , ("an unknown directive is reported, with a suggestion",
            directiveWarns "@frobnicate x\n\n@titel T\n\n@fontsize 11pt\n"
            == ["unknown directive @frobnicate", "unknown directive @titel; did you mean `@title'?"])
    , ("a value that is not usable is still reported once",
            directiveWarns "@tocdepth abc\n" == ["invalid value for @tocdepth: \"abc\" (ignored)"])
    , ("unknown cell options are reported",
            warns ">%  a\n" == ["unknown cell option `%' in `>%'"]
            && warns ">purple  a\n" == ["unknown colour `purple' in `>purple' (red, yellow, blue, green or gray)"]
            && warns ">LR  a\n" == ["more than one alignment in `>LR' (use one of L, R or C)"]
            && warns ">Q  a\n" == ["unknown cell option `Q' in `>Q'"])
    , ("known cell options are not reported",
            null (warns ">2Lred  a\n>|C$  b\n>#  c\n>!R  d\n>1,2  e\n"))
    , ("a column specification shorter than the cells is reported",
            warns ">@  cl\n>   a\n>   b\n>   c\n"
            == ["the column specification `cl' describes 2 columns, but a row has 3 cells; the others are left-aligned"]
            && null (warns ">@  p{3cm}l\n>   a\n>   b\n")
            && null (warns ">   a\n>   b\n>   c\n"))
    , ("a short row is not a problem",
            null (warns ">   a\n>   b\n>+\n>   c\n"))
    , ("unclosed markers in table cells and captions are reported",
            warns ">   a\n>   b *c\n" == ["row 1, cell 2: `*' is not closed; the rest of the text is emphasised"]
            && warns ">^  Cap _x\n>   a\n" == ["caption: `_' is not closed; the rest of the text is underlined"]
            && null (warns ">#  *x\n>$  $y\n"))
    , ("base64 follows RFC 4648",
            map (base64 . BC.pack) ["", "f", "fo", "foo", "foob", "fooba", "foobar"]
            == ["", "Zg==", "Zm8=", "Zm9v", "Zm9vYg==", "Zm9vYmE=", "Zm9vYmFy"])
    , ("images become data addresses by their extension",
            dataUri "a/x.png" (BC.pack "abc") == Just "data:image/png;base64,YWJj"
            && dataUri "x.JPG" (BC.pack "abc") == Just "data:image/jpeg;base64,YWJj"
            && dataUri "x.svg" (BC.pack "abc") == Just "data:image/svg+xml;base64,YWJj"
            && dataUri "x.pdf" (BC.pack "abc") == Nothing
            && dataUri "x" (BC.pack "abc") == Nothing)
    , ("html: only images are allowed as data addresses",
            safeImage "data:image/png;base64,YWJj" == "data:image/png;base64,YWJj"
            && safeImage "data:text/html;base64,YWJj" == "#"
            && safeImage "data:image/png;base64,YW\"onerror=x" == "#"
            && safeImage "data:image/png;charset=x,abc" == "#"
            && safeImage "javascript:alert(1)" == "#"
            && safeImage "img/a.png" == "img/a.png")
    , ("html: an embedded image is written as it is",
            "<img src=\"data:image/png;base64,YWJj\"" `isInfixOf` html "image data:image/png;base64,YWJj\n"
            && "<img src=\"#\"" `isInfixOf` html "image data:text/html;base64,YWJj\n")
    , ("html: a letter is laid out as a letter",
            let d = html "@letter\n\n@address\n    1 High St\n    Town\n\n@signature\n    Jane Doe\n\n@recipient\n    Bob\n    2 Low St\n\n@subject\n    About *this*\n\n@date\n    1 May 2027\n\n.   Body text.\n"
            in  hasAll d [ "<main class=\"letter\">"
                         , "<div class=\"sender\"><strong>Jane Doe</strong><br>\n1 High St<br>\nTown</div>"
                         , "<p class=\"date\">1 May 2027</p>"
                         , "<div class=\"recipient\">Bob<br>\n2 Low St</div>"
                         , "<p class=\"subject\">About <em>this</em></p>"
                         , "<p class=\"opening\">Dear Sir or Madam,</p>"
                         , "<p class=\"closing\">Yours Faithfully,</p>"
                         , "<p class=\"signature\">Jane Doe</p>" ]
                && inOrder d [ "class=\"sender\"", "class=\"date\"", "class=\"recipient\"", "class=\"subject\""
                             , "class=\"opening\"", "<p>Body text.</p>", "class=\"closing\"", "class=\"signature\""
                             , "</main>" ]
                && not ("<header>" `isInfixOf` d))
    , ("html: a letter takes its own opening and closing, and leaves out what it lacks",
            let d = html "@letter\n\n@opening\n    Hi Bob,\n\n@closing\n    Cheers,\n\n.   x\n"
            in  hasAll d [ "<p class=\"opening\">Hi Bob,</p>", "<p class=\"closing\">Cheers,</p>" ]
                && not ("class=\"signature\"" `isInfixOf` d) && not ("class=\"recipient\"" `isInfixOf` d)
                && not ("class=\"subject\"" `isInfixOf` d) && not ("class=\"sender\"" `isInfixOf` d))
    , ("html: a document that is no letter has no letter parts",
            not ("<main class=\"letter\">" `isInfixOf` html ".   x\n")
            && "<main>" `isInfixOf` html ".   x\n")
    , ("html: today's date for a document with a title and for a letter",
            let withToday = renderDocument htmlBackend defaultConfig { oToday = "May 1, 2027" } . parse . lex
            in  "<p class=\"date\">May 1, 2027</p>" `isInfixOf` withToday "@title T\n\n=  A\n"
                && "<p class=\"date\">2 June 2027</p>" `isInfixOf` withToday "@title T\n\n@date\n    2 June 2027\n\n=  A\n"
                && not ("class=\"date\"" `isInfixOf` withToday "=  A\n")
                && "<p class=\"date\">May 1, 2027</p>" `isInfixOf` withToday "@letter\n\n.  x\n"
                && not ("class=\"date\"" `isInfixOf` html "@title T\n\n=  A\n"))
    , ("a bare paragraph starts on its first line",
            snd (parseLocated (lexLocated "f" "    one\n    two\n\n    three\n"))
            == [Pos "f" 1, Pos "f" 4])
    ]

main :: IO ()
main = do
    hSetEncoding stdout utf8
    update <- maybe False (not . null) <$> lookupEnv "UPDATE_GOLDEN"
    files  <- sort . filter ((== ".simplex") . takeExtension) <$> getDirectoryContents goldenDir
    -- the manual is a fixture too, as it is: a copy of it would go stale
    let fixtures = [ (goldenDir </> f, replaceExtension (goldenDir </> f) ".tex") | f <- files ]
                   ++ [ ("doc" </> "Simplex.simplex", goldenDir </> "manual.tex") ]
    putStrLn "Golden tests:"
    gs <- forM fixtures (uncurry (golden update))
    putStrLn "Warnings in the fixtures (the documents of the repository must give none):"
    ws <- forM (map fst fixtures) $ \p -> do
        src <- readUtf8 p
        let f = takeFileName p
            found = map snd (warnings (parse (lex src)))
                    ++ map snd (directiveProblems (directivesOf (lexLocated f src)))
        mapM_ (putStrLn . ("    " ++)) found
        -- verb-newline.simplex has an unclosed span on purpose
        let expected = if f == "verb-newline.simplex" then 1 else 0 :: Int
            ok = length found == expected
        putStrLn ((if ok then "  PASS " else "  FAIL ") ++ f ++ ": " ++ show expected ++ " warnings")
        return ok
    putStrLn "Unit tests:"
    us <- forM unitTests $ \(name, ok) ->
        putStrLn ((if ok then "  PASS " else "  FAIL ") ++ name) >> return ok
    putStrLn "Process tests:"
    ps <- forM processTests $ \(name, act) ->
        if isWindows && name `elem` needShell
            then putStrLn ("  skip " ++ name ++ " (needs a POSIX shell)") >> return True
            else do
                ok <- act
                putStrLn ((if ok then "  PASS " else "  FAIL ") ++ name) >> return ok
    unless (and gs && and ws && and us && and ps) exitFailure

-- | Whether the tests run on Windows.
isWindows :: Bool
isWindows = os == "mingw32"

-- | The tests that run scripts with @#!/bin/sh@ as fake tools, which Windows
-- cannot start.
needShell :: [String]
needShell =
    [ "a command of the user renders its block, and is cached"
    , "a command of the user can make text for the document"
    , "the commands of the user can be in the files of a folder"
    , "the commands of the user are read from the given or the default file"
    , "the engine is run as often as the log asks for"
    , "diagram images are cached, and the cache is kept in order"
    , "a child that reads stdin sees end of file, not a hang"
    ]

-- | Tests that run a child process.
-- | Runs an action in a fresh temporary directory, removed afterwards.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir act = do
    tmp <- getTemporaryDirectory
    n <- getStdRandom (randomR (0 :: Int, 999999999))
    let dir = tmp </> ("simplex-test-" ++ show n)
    bracket (createDirectoryIfMissing True dir >> return dir) removeDirectoryRecursive act

-- | Loads the includes of @main@ (files given as name and text) and returns
-- the tokens and the text of the problem blocks.  Gives up after 5 seconds.
includeResult :: [(FilePath, String)] -> IO (Maybe ([Token], [String]))
includeResult files = withTempDir $ \dir -> do
    let path name = dir </> name
    mapM_ (\(name, text) -> writeFile (path name) (replace "DIR" dir text)) files
    src <- readFile (path "main.simplex")
    r <- timeout 5000000 $ do
        toks <- loadIncludesFrom (MacroEnv isReserved "latex") (path "main.simplex")
                    (lexLocated (path "main.simplex") (replace "DIR" dir src))
        _ <- evaluate (length (show toks))
        return (map snd toks)
    return (fmap (\ts -> (ts, problems ts)) r)
  where
    problems ts = [ m | (TControl ".error", TBlock m) <- zip ts (drop 1 ts) ]
    replace from to = go
      where go [] = []
            go s@(c:cs) | from `isInfixOf` take (length from) s && take (length from) s == from
                                    = to ++ go (drop (length from) s)
                        | otherwise = c : go cs

processTests :: [(String, IO Bool)]
processTests =
    [ ("a command of the user renders its block, and is cached",
            withTempDir $ \dir -> do
                let counter = dir </> "runs"
                tool <- scriptFile (dir </> "fake-tool")
                    ("#!/bin/sh\necho run >> '" ++ counter ++ "'\ncat \"$1\" > \"$2\"\n")
                failing <- scriptFile (dir </> "fake-fail") "#!/bin/sh\necho broken\nexit 1\n"
                writeFile counter ""
                let cmd = UserCommand "mytool" ".txt" ".png" ImageOut True [tool, "{in}", "{out}"]
                    opts = defOpts { optCacheDir = dir </> "cache", optUserCommands = [cmd] }
                    doc t = Document [BVerbatim "mytool" t, BVerbatim "python" "x"] []
                    runs = do { ls <- fmap lines (readFile counter); evaluate (length ls) }
                    image (_, Document (BCommand "image" [f] : _) _) = Just f
                    image _ = Nothing
                r1 <- processSpecials opts newSpec (doc "hello")
                n1 <- runs
                r2 <- processSpecials opts newSpec (doc "hello")
                n2 <- runs
                -- another command line makes the image again
                r3 <- processSpecials opts { optUserCommands = [cmd { ucArgv = [tool, "{in}", "{out}", "--x"] }] } newSpec (doc "hello")
                n3 <- runs
                -- a program that fails shows its output in the document
                (_, Document fb _) <- processSpecials opts { optUserCommands = [cmd { ucArgv = [failing, "{in}", "{out}"] }] } newSpec (doc "other")
                -- without the command the block stays as it is
                (_, Document nb _) <- processSpecials opts { optUserCommands = [] } newSpec (doc "hello")
                content <- maybe (return "") readFile (image r1)
                return (fmap (const ()) (image r1) == Just ()
                        && image r1 == image r2 && n1 == 1 && n2 == 1
                        && image r3 /= image r1 && n3 == 2
                        && content == "hello\n"
                        && take 1 fb == [BVerbatim "error" "mytool .mytool failed: broken"]
                        && take 1 nb == [BVerbatim "mytool" "hello"]))
    , ("a style template gives defaults that the document can change",
            withTempDir $ \dir -> do
                let props ts = let (Document _ ps, _) = parseLocated ts in ps
                    errors ts = [ m | (TControl ".error", TBlock m) <- zip (map snd ts) (drop 1 (map snd ts)) ]
                    apply src = applyStyles (lexLocated "f" src)
                    warns' ts = map snd (warnings (fst (parseLocated ts)))
                    mine = dir </> "mine.style"
                    other = dir </> "other.style"
                    loopy = dir </> "loopy.style"
                    bad = dir </> "bad.style"
                writeFile mine "@fontsize 11pt\n\n@pagestyle plain\n\n@preamble\n    \\usepackage{one}\n"
                writeFile other "@template " >> appendFile other mine >> appendFile other "\n\n@fontsize 9pt\n\n@preamble\n    \\usepackage{two}\n"
                writeFile loopy ("@template " ++ loopy ++ "\n")
                writeFile bad "@fontsize 10pt\n\n.   not a directive\n"
                -- every style of simplex is made of known directives with good values
                builtins <- mapM (\s -> do
                                ts <- apply ("@template " ++ styleName s ++ "\n\n=   T\n\n    text\n")
                                return (null (errors ts) && not (null (props ts))
                                        && null (directiveProblems (directivesOf ts))
                                        && null (warns' ts))) styles
                a <- apply ("@template " ++ mine ++ "\n\n=   T\n")
                -- the document wins, the preambles are put together, the style is not in the document
                b <- apply ("@fontsize 12pt\n\n@preamble\n    \\usepackage{doc}\n\n@template " ++ mine ++ "\n")
                -- a style that uses another one, and the last of two styles
                c <- apply ("@template " ++ other ++ "\n")
                d <- apply ("@template " ++ mine ++ "\n\n@template " ++ other ++ "\n")
                e1 <- apply "@template nothing\n"
                e2 <- apply "@template\n"
                e3 <- apply ("@template " ++ loopy ++ "\n")
                e4 <- apply ("@template " ++ bad ++ "\n")
                e5 <- apply ("@template " ++ dir </> "missing.style\n")
                -- the page: the rules of a style come after the default ones and before
                -- those of the document; a value with a `<' is not used
                h1 <- apply "@template compact\n\n=   T\n"
                h2 <- apply "@htmlstyle\n    body { color: red; }\n\n@template compact\n\n=   T\n"
                h3 <- apply "@htmlstyle\n    </style><b>x</b>\n\n=   T\n"
                h4 <- apply "@template manuscript\n\n@template sans\n\n=   T\n"
                let page ts = let (d, _) = parseLocated ts in renderDocument htmlBackend defaultConfig d
                    at needle hay = length (takeWhile (not . isPrefixOf needle) (tails' hay))
                    tails' [] = [[]]
                    tails' s@(_ : r) = s : tails' r
                    p1 = page h1
                    p2 = page h2
                    p4 = page h4
                    none = lexLocated "f" "=   T\n"
                n <- applyStyles none
                return (and builtins
                        && lookup "fontsize" (props a) == Just "11pt" && lookup "pagestyle" (props a) == Just "plain"
                        && lookup "template" (props a) == Nothing
                        && lookup "fontsize" (props b) == Just "12pt"
                        && lookup "preamble" (props b) == Just "\\usepackage{one}\n\\usepackage{doc}"
                        && lookup "pagestyle" (props b) == Just "plain"
                        && lookup "fontsize" (props c) == Just "9pt" && lookup "pagestyle" (props c) == Just "plain"
                        && lookup "preamble" (props c) == Just "\\usepackage{one}\n\\usepackage{two}"
                        && lookup "fontsize" (props d) == Just "9pt"
                        && any ("unknown style `nothing'" `isInfixOf`) (errors e1)
                        && any ("needs the name of a style" `isInfixOf`) (errors e2)
                        && any ("uses itself" `isInfixOf`) (errors e3)
                        && any ("can only have directives" `isInfixOf`) (errors e4)
                        && lookup "fontsize" (props e4) == Just "10pt"
                        && any ("missing.style" `isInfixOf`) (errors e5)
                        && "max-width: 56em" `isInfixOf` p1
                        && at ".math { overflow-x: auto;" p1 < at "max-width: 56em" p1
                        && at "max-width: 56em" p2 < at "color: red" p2
                        && not ("<b>x</b>" `isInfixOf` page h3)
                        && any ("invalid value for @htmlstyle" `isInfixOf`) (warns' h3 ++ map snd (directiveProblems (directivesOf h3)))
                        && "font-family: sans-serif" `isInfixOf` p4 && "line-height: 2" `isInfixOf` p4
                        && n == none))
    , ("the styles can be listed",
            withTempDir $ \dir -> do
                old <- lookupEnv "XDG_CONFIG_HOME"
                (do setEnv "XDG_CONFIG_HOME" dir
                    none <- listStyles
                    createDirectoryIfMissing True (dir </> "simplex" </> "styles")
                    writeFile (dir </> "simplex" </> "styles" </> "mine.style") "% my own style\n@fontsize 11pt\n"
                    writeFile (dir </> "simplex" </> "styles" </> "plain.style") "@fontsize 10pt\n"
                    writeFile (dir </> "simplex" </> "styles" </> "notes.txt") "not a style\n"
                    some <- listStyles
                    (_, found) <- userStyles
                    return (all (\s -> any ((styleName s `isPrefixOf`) . dropWhile (== ' ')) (lines none)) styles
                            && "  none: a style is a file" `isInfixOf` none
                            && found == [("mine", "my own style"), ("plain", "")]
                            && any (\l -> "mine" `isInfixOf` l && "my own style" `isInfixOf` l) (lines some)
                            && "  plain\n" `isInfixOf` some
                            && "notes" `notElem` words some
                            && "  compact" `isInfixOf` some))
                  `finally` maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") old)
    , ("a command of the user can make text for the document",
            withTempDir $ \dir -> do
                let counter = dir </> "runs"
                tool <- scriptFile (dir </> "fake-text")
                    ("#!/bin/sh\necho run >> '" ++ counter ++ "'\nprintf '.   ' > \"$2\"\ntr a-z A-Z < \"$1\" >> \"$2\"\n")
                plain <- scriptFile (dir </> "fake-plain")
                    "#!/bin/sh\ntr a-z A-Z < \"$1\" > \"$2\"\n"
                failing <- scriptFile (dir </> "fake-fail") "#!/bin/sh\necho broken\nexit 1\n"
                writeFile counter ""
                let up kind prog = UserCommand "up" ".txt" ".out" kind True [prog, "{in}", "{out}"]
                    opts k p = defOpts { optCacheDir = dir </> "cache", optUserCommands = [up k p] }
                    toks = lexLocated "f" ".up\n    hello *x*\n\n.   after\n"
                    blocks ts = let Document bs _ = parse (map snd ts) in bs
                    runs = do { ls <- fmap lines (readFile counter); evaluate (length ls) }
                t1 <- processTextCommands (opts SimplexOut tool) toks
                n1 <- runs
                t2 <- processTextCommands (opts SimplexOut tool) toks
                n2 <- runs
                v <- processTextCommands (opts VerbatimOut plain) toks
                e <- processTextCommands (opts SimplexOut failing) toks
                none <- processTextCommands defOpts toks
                -- the macros of the document are replaced in the text of a command
                withMacros <- scriptFile (dir </> "fake-macros")
                    "#!/bin/sh\nprintf '.   hi \\\\who{}\\n\\nbang\\n' > \"$2\"\n"
                let env = MacroEnv isReserved "latex"
                    raw = lexLocated "f" "define who inline\n    World\n\ndefine bang\n    .   Bang!\n\n.up\n    x\n\n.   after\n"
                m1 <- processTextCommandsWith (expandMacrosWith env (collectMacros env raw)) (opts SimplexOut withMacros) (expandMacros env raw)
                m2 <- processTextCommands (opts SimplexOut withMacros) (expandMacros env raw)
                -- a command can make blocks for another one, and does not loop
                outer <- scriptFile (dir </> "fake-outer") "#!/bin/sh\nprintf '.up\\n    nested\\n\\n.   tail\\n' > \"$2\"\n"
                self <- scriptFile (dir </> "fake-self") "#!/bin/sh\nprintf '.loop\\n    x\\n' > \"$2\"\n"
                grow <- scriptFile (dir </> "fake-grow") "#!/bin/sh\nprintf '.grow\\n    ' > \"$2\"\ntr -d '\\n' < \"$1\" >> \"$2\"\nprintf 'x\\n' >> \"$2\"\n"
                let named n prog = (up SimplexOut prog) { ucName = n }
                    several = defOpts { optCacheDir = dir </> "cache"
                                      , optUserCommands = [up SimplexOut tool, named "outer" outer, named "loop" self, named "grow" grow] }
                nest <- processTextCommands several (lexLocated "f" ".outer\n    x\n")
                lp <- processTextCommands several (lexLocated "f" ".loop\n    x\n")
                gr <- processTextCommands several (lexLocated "f" ".grow\n    a\n")
                let errorsOf ts = [ m | BVerbatim "error" m <- blocks ts ]
                return (blocks nest == [BParagraph "NESTED", BParagraph "tail"]
                        && errorsOf lp == ["loop .loop makes itself: the same block is its own text"]
                        && length (errorsOf gr) == 1 && "nested more than 8 deep" `isInfixOf` concat (errorsOf gr)
                        && blocks m1 == [BParagraph "hi World", BParagraph "Bang!", BParagraph "after"]
                        && length (blocks m2) == 3 && blocks m2 /= blocks m1
                        && blocks t1 == [BParagraph "HELLO *X*", BParagraph "after"]
                        && map snd t1 == map snd t2 && n1 == 1 && n2 == 1
                        && blocks v == [BVerbatim "verbatim" "HELLO *X*\n", BParagraph "after"]
                        && blocks e == [BVerbatim "error" "up .up failed: broken", BParagraph "after"]
                        && none == toks))
    , ("the commands of the user can be in the files of a folder",
            withTempDir $ \dir -> do
                let folder = dir </> "cmds"
                createDirectoryIfMissing True (folder </> "sub")
                writeFile (folder </> "20-b.conf") "beta prog {in} {out}\nshared prog {in} {out}\n"
                writeFile (folder </> "10-a.conf") "alpha prog {in} {out}\nshared other {in} {out}\nbad\n"
                writeFile (folder </> ".hidden") "hidden prog {in} {out}\n"
                writeFile (folder </> "old.conf~") "old prog {in} {out}\n"
                writeFile (folder </> "sub" </> "x") "sub prog {in} {out}\n"
                old <- lookupEnv "XDG_CONFIG_HOME"
                (do (e1, c1) <- loadUserCommands (const False) (Just folder)
                    -- the default places: the file `commands` and the folder `commands.d`
                    let base = dir </> "xdg" </> "simplex"
                    createDirectoryIfMissing True (base </> "commands.d")
                    writeFile (base </> "commands") "first prog {in} {out}\n"
                    writeFile (base </> "commands.d" </> "b") "third prog {in} {out}\nfirst prog {in} {out}\n"
                    writeFile (base </> "commands.d" </> "a") "second prog {in} {out}\n"
                    setEnv "XDG_CONFIG_HOME" (dir </> "xdg")
                    (e2, c2) <- loadUserCommands (const False) Nothing
                    (e3, _) <- loadUserCommands (const False) (Just (dir </> "nothing"))
                    return (map ucName c1 == ["alpha", "shared", "beta"]
                            && ucArgv (c1 !! 1) == ["other", "{in}", "{out}"]
                            && length e1 == 2
                            && any ("10-a.conf:3:" `isInfixOf`) e1
                            && any ("20-b.conf: `shared' is already defined in " `isInfixOf`) e1
                            && map ucName c2 == ["first", "second", "third"]
                            && length e2 == 1 && "`first' is already defined in" `isInfixOf` concat e2
                            && length e3 == 1 && "no such file or folder" `isInfixOf` concat e3))
                  `finally` maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") old)
    , ("the commands of the user are read from the given or the default file",
            withTempDir $ \dir -> do
                let file = dir </> "commands"
                writeFile file "tool1 prog {in} {out}\nbad line\n"
                old <- lookupEnv "XDG_CONFIG_HOME"
                (do (e1, c1) <- loadUserCommands (const False) (Just file)
                    (e2, c2) <- loadUserCommands (const False) (Just (dir </> "missing"))
                    -- the default file is in the configuration folder, and need not be there
                    setEnv "XDG_CONFIG_HOME" dir
                    (e3, c3) <- loadUserCommands (const False) Nothing
                    createDirectoryIfMissing True (dir </> "simplex")
                    writeFile (dir </> "simplex" </> "commands") "tool2 prog {in} {out}\n"
                    (e4, c4) <- loadUserCommands (const False) Nothing
                    return (map ucName c1 == ["tool1"] && length e1 == 1 && (file ++ ":2:") `isPrefixOf` concat (take 1 e1)
                            && null c2 && length e2 == 1
                            && null e3 && null c3
                            && null e4 && map ucName c4 == ["tool2"]))
                  `finally` maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") old)
    , ("watching wakes up when a file is written, and not before",
            withTempDir $ \dir -> do
                w <- openWatcher dir
                if not (hasEvents w) then return True else do
                    quiet <- timeout 500000 (awaitChange w 1000)
                    _ <- forkIO (threadDelay 300000 >> writeFile (dir </> "a.simplex") "x\n")
                    woken <- timeout 5000000 (awaitChange w 1000)
                    closeWatcher w
                    return (isNothing quiet && isJust woken))
    , ("the examples of the newer features translate without warnings",
            do
                texts <- mapM (\n -> readUtf8 ("examples" </> n ++ ".simplex"))
                              ["macros", "citations", "diagrams", "web", "typst", "mathml"]
                return (all (\t -> null (map snd (warnings (parse (expanded t))))
                                   && null (directiveWarns t)
                                   && "\\documentclass" `isInfixOf` toTeX defaultConfig (parse (expanded t))
                                   && "<html" `isInfixOf` renderDocument htmlBackend defaultConfig (parse (expanded t))) texts))
    , ("--init writes the template, refusing to overwrite",
            withTempDir $ \dir -> do
                cwd <- getCurrentDirectory
                (`finally` setCurrentDirectory cwd) $ do
                    setCurrentDirectory dir
                    let expected = maybe "" tText (templateFor "article")
                    r1 <- initFile False "article" []
                    r2 <- initFile False "article" []
                    r3 <- initFile True "article" []
                    r4 <- initFile False "letter" ["sub/dir/l"]
                    r5 <- initFile False "letter" ["a", "b"]
                    r6 <- initFile False "nothing" []
                    r7 <- initFile False "paper" ["sub/p"]
                    bib <- readFile ("sub" </> "refs.bib")
                    length bib `seq` return ()
                    writeFile ("sub" </> "refs.bib") "mine\n"
                    r8 <- initFile False "paper" ["sub/q"]
                    keptBib <- readFile ("sub" </> "refs.bib")
                    length keptBib `seq` return ()
                    r9 <- initFile True "paper" ["sub/q"]
                    replacedBib <- readFile ("sub" </> "refs.bib")
                    length replacedBib `seq` return ()
                    txt <- readFile "article.simplex"
                    length txt `seq` return ()
                    txt4 <- readFile ("sub" </> "dir" </> "l.simplex")
                    length txt4 `seq` return ()
                    return (r1 == Right "article.simplex"
                            && isLeft r2 && r3 == Right "article.simplex"
                            && r4 == Right "sub/dir/l.simplex"
                            && isLeft r5 && isLeft r6
                            && r7 == Right "sub/p.simplex" && "knuth84" `isInfixOf` bib
                            -- a file that goes with the template is kept, unless --force
                            && r8 == Right "sub/q.simplex" && keptBib == "mine\n"
                            && r9 == Right "sub/q.simplex" && "knuth84" `isInfixOf` replacedBib
                            && txt == expected && not (null expected) && length txt4 > 0))
    , ("images are checked and embedded as asked",
            withTempDir $ \dir -> do
                writeFile (dir </> "x.png") "abc"
                writeFile (dir </> "y.pdf") "abc"
                let img n = BCommand "image" [n]
                    blocks = [ img (dir </> "x.png"), img (dir </> "y.pdf"), img (dir </> "z.png")
                             , img "http://a/b.png", BParagraph "t" ]
                (embedded, ws) <- embedImages True blocks
                (kept, ws') <- embedImages False blocks
                return (embedded !! 0 == img "data:image/png;base64,YWJj"
                        && drop 1 embedded == drop 1 blocks
                        && map fst ws == [1, 2]
                        && "cannot be embedded" `isInfixOf` snd (ws !! 0)
                        && "not found" `isInfixOf` snd (ws !! 1)
                        && kept == blocks && map fst ws' == [2]))
    , ("a file that includes itself is reported, not followed forever",
            fmap (\r -> case r of
                    Just (_, [m]) -> "include cycle" `isInfixOf` m
                    _ -> False)
                 (includeResult [("main.simplex", "=   A\n\n#include DIR/main.simplex\n\n.   after\n")]))
    , ("a cycle through two files is reported",
            fmap (\r -> case r of
                    Just (_, [m]) -> "include cycle" `isInfixOf` m && "other.simplex" `isInfixOf` m
                    _ -> False)
                 (includeResult [ ("main.simplex",  "#include DIR/other.simplex\n")
                                , ("other.simplex", "=   B\n\n#include DIR/main.simplex\n") ]))
    , ("the text after a cyclic include is still read",
            fmap (\r -> case r of
                    Just (ts, _) -> TBlock "after" `elem` ts || any (== TBlock "after") ts
                    _ -> False)
                 (includeResult [("main.simplex", "#include DIR/main.simplex\n\n.   after\n")]))
    , ("including the same file twice is not a cycle",
            fmap (\r -> case r of
                    Just (_, ms) -> null ms
                    _ -> False)
                 (includeResult [ ("main.simplex", "#include DIR/part.simplex\n\n#include DIR/part.simplex\n")
                                , ("part.simplex", ".   part\n") ]))
    , ("a missing include is reported",
            fmap (\r -> case r of
                    Just (_, [m]) -> "does not exist" `isInfixOf` m
                    _ -> False)
                 (includeResult [("main.simplex", "#include DIR/nothing.simplex\n")]))
    , ("a very long chain of includes is cut off",
            fmap (\r -> case r of
                    Just (_, ms) -> any ("nested more than" `isInfixOf`) ms
                    _ -> False)
                 (includeResult
                    (("main.simplex", "#include DIR/f0.simplex\n")
                     : [ ("f" ++ show i ++ ".simplex", "#include DIR/f" ++ show (i + 1 :: Int) ++ ".simplex\n")
                       | i <- [0 .. 80] ])))
    , ("a child that reads stdin sees end of file, not a hang",
            -- cat waits for input until its stdin is closed
            fmap (either (const False) null) (exec False "cat" []))
    , ("a missing tool is reported, not thrown",
            fmap (either ((== 127) . fst) (const False)) (exec False "no-such-tool-simplex" []))
    , ("the same document gives the same TeX, diagram file names included",
            determinism)
    , ("the engine is run as often as the log asks for",
            passesTests)
    , ("diagram images are cached, and the cache is kept in order",
            cacheTests)
    ]

-- | A graphviz that makes an image (the file of its @-o@ argument) and notes
-- that it ran, to the file in the variable @RUNS@ (nowhere when it is not set).
fakeGraphvizScript :: String
fakeGraphvizScript = unlines
    [ "#!/bin/sh"
    , "[ -n \"$RUNS\" ] && echo run >> \"$RUNS\""
    , "for a in \"$@\"; do case \"$a\" in -o*) echo image > \"${a#-o}\";; esac; done" ]

-- | Makes a script file that can be run.
scriptFile :: FilePath -> String -> IO FilePath
scriptFile file body = do
    writeFile file body
    p <- getPermissions file
    setPermissions file (setOwnerExecutable True p)
    return file

-- | Runs 'texPasses' with a fake engine in a temporary directory.  The n-th
-- run writes the n-th pair of log and aux file (the last one is repeated).
-- Tells the runs, as whether each was fatal, and whether the document settled.
fakePasses :: Opts -> [(String, String)] -> IO ([Bool], Bool)
fakePasses opts outs = withTempDir $ \dir -> do
    old <- getCurrentDirectory
    setCurrentDirectory dir
    runs <- newIORef []
    let run step = do
            n <- fmap length (readIORef runs)
            modifyIORef runs (++ [stepFatal step])
            let (logText, auxText) = outs !! min n (length outs - 1)
            writeFile "d.log" logText
            writeFile "d.aux" auxText
    settled <- texPasses opts False "d" run `finally` setCurrentDirectory old
    fatal <- readIORef runs
    return (fatal, settled)

-- | The commands that 'texPasses' runs, in order, when the n-th run writes the
-- n-th log and aux file.
fakeCommands :: [(String, String)] -> IO [String]
fakeCommands outs = withTempDir $ \dir -> do
    old <- getCurrentDirectory
    setCurrentDirectory dir
    runs <- newIORef []
    let run step = do
            n <- fmap length (readIORef runs)
            modifyIORef runs (++ [stepCmd step])
            let (logText, auxText) = outs !! min n (length outs - 1)
            writeFile "d.log" logText
            writeFile "d.aux" auxText
    _ <- texPasses defOpts False "d" run `finally` setCurrentDirectory old
    readIORef runs

passesTests :: IO Bool
passesTests = do
    let clean   = "Output written on d.pdf (1 page).\n"
        asks    = "LaTeX Warning: Label(s) may have changed. Rerun to get cross-references right.\n"
        typo    = "LaTeX Warning: There were undefined references.\n"
    a <- fakePasses defOpts [(clean, "a")]
    b <- fakePasses defOpts [(asks, "a1"), (clean, "a2")]
    c <- fakePasses defOpts [(asks, "a1"), (asks, "a2"), (clean, "a3")]
    d <- fakePasses defOpts [(asks, "a1")]
    e <- fakePasses defOpts { optThreeTimes = True } [(clean, "a")]
    f <- fakePasses defOpts [(typo, "a1"), (typo, "a1")]
    g <- fakePasses defOpts [("No file d.toc.\n", "a1"), (clean, "a1")]
    bib <- fakeCommands [(clean, "\\bibdata{refs}\n")]
    nobib <- fakeCommands [(clean, "a\n")]
    return (  a == ([True], True)                          -- one run for a document that asks for nothing
           && b == ([True, False], True)                   -- the log asked once
           && c == ([True, False, False], True)            -- and twice
           && d == ([True, False, False, False], False)    -- it never settles: four runs, then it stops
           && e == ([True, False, False], True)            -- --three-times
           && f == ([True, False], True)                   -- a reference that is not there: no endless runs
           && g == ([True, False], True)                   -- the contents were not there
           -- a bibliography: BibTeX after the first run, then two more runs of the engine
           && bib == ["pdflatex", "bibtex", "pdflatex", "pdflatex"]
           && nobib == ["pdflatex"] )

-- | A cache directory, a graphviz and a gnuplot that count their runs.
cacheTests :: IO Bool
cacheTests = withTempDir $ \dir -> do
    let counter = dir </> "runs"
    dot <- scriptFile (dir </> "fake-dot")
        ("#!/bin/sh\necho run >> '" ++ counter ++ "'\n"
         ++ "for a in \"$@\"; do case \"$a\" in -o*) echo image > \"${a#-o}\";; esac; done\n")
    plot <- scriptFile (dir </> "fake-gnuplot")
        ("#!/bin/sh\necho run >> '" ++ counter ++ "'\n"
         ++ "out=$(sed -n 's/^set output \"\\(.*\\)\"$/\\1/p' \"$1\")\necho image > \"$out\"\n")
    failing <- scriptFile (dir </> "fake-fail") "#!/bin/sh\necho broken\nexit 1\n"
    nothing <- scriptFile (dir </> "fake-nothing") "#!/bin/sh\nexit 0\n"
    old <- getCurrentDirectory
    setCurrentDirectory dir
    writeFile counter ""
    let runs = do { ls <- fmap lines (readFile counter); evaluate (length ls) }
        opts = defOpts { optGraphviz = dot, optGnuplot = plot }
        two = Document [BParagraph "a", BVerbatim "digraph" "a -> b", BVerbatim "digraph" "b -> c"] []
        images (_, Document bs _) = [ f | BCommand "image" [f] <- bs ]
        listCache = fmap (filter (`notElem` [".", ".."])) (getDirectoryContents ".simplex-cache")
    r <- (do
        r1 <- processSpecials opts newSpec two;                               n1 <- runs
        r2 <- processSpecials opts newSpec two;                               n2 <- runs
        r3 <- processSpecials opts { optNoCache = True } newSpec two;         n3 <- runs
        _ <- processSpecials opts newSpec (Document [BVerbatim "digraph" "a -> b", BVerbatim "digraph" "c -> d"] [])
        n4 <- runs
        names <- listCache
        there <- mapM doesFileExist (images r1)
        -- gnuplot can read files the text does not tell of: never cached
        let plotDoc = Document [BVerbatim "gnuplot" "plot x"] []
        _ <- processSpecials opts newSpec plotDoc
        _ <- processSpecials opts newSpec plotDoc
        n5 <- runs
        -- a tool that fails, and one that makes nothing: error blocks, nothing kept
        before <- listCache
        (_, Document fb _) <- processSpecials opts { optGraphviz = failing } newSpec (Document [BVerbatim "digraph" "x -> y"] [])
        (_, Document nb _) <- processSpecials opts { optGraphviz = nothing } newSpec (Document [BVerbatim "digraph" "y -> z"] [])
        after <- listCache
        -- html: the image is copied next to the page, and the page links to it
        h <- processSpecials opts { optType = HTML } newSpec two
        copied <- mapM doesFileExist (images h)
        return (  n1 == 2 && n2 == 2 && n3 == 4 && n4 == 5
               && images r1 == images r2 && images r1 == images r3
               && all (".simplex-cache/simplex-digraph-" `isPrefixOf`) (images r1)
               && and there
               && length names == 3                                       -- a->b, b->c, c->d
               && not (any (\n -> ".tmp" `isInfixOf` n || ".dot" `isSuffixOf` n) names)
               && n5 == 7
               && before == after
               && [ m | [BVerbatim "error" m] <- [fb] ] /= [] && [ m | [BVerbatim "error" m] <- [nb] ] /= []
               && all (\m -> "did not make an image" `isInfixOf` m) [ m | [BVerbatim "error" m] <- [nb] ]
               && all (\f -> '/' `notElem` f) (images h) && and copied) )
        `finally` setCurrentDirectory old
    -- pruning: a simplex file that was not used for long goes, others stay
    pruned <- withTempDir $ \d2 -> do
        now <- getCurrentTime
        let age days = addUTCTime (negate (fromIntegral (days * 86400 :: Int))) now
            put name days = do { writeFile (d2 </> name) "x"; setModificationTime (d2 </> name) (age days) }
        put "simplex-digraph-old.jpeg" 60
        put "simplex-digraph-aging.jpeg" 20
        put "simplex-digraph-fresh.jpeg" 0
        put "notes.txt" 90
        pruneCache d2
        names <- fmap (filter (`notElem` [".", ".."])) (getDirectoryContents d2)
        return (sort names == ["notes.txt", "simplex-digraph-aging.jpeg", "simplex-digraph-fresh.jpeg"])
    -- an image that is used is kept young
    touched <- withTempDir $ \d3 -> do
        old' <- getCurrentDirectory
        tool <- scriptFile (d3 </> "fake-dot") fakeGraphvizScript
        setCurrentDirectory d3
        (do now <- getCurrentTime
            let doc = Document [BVerbatim "digraph" "a -> b"] []
                o = defOpts { optGraphviz = tool }
            (_, Document [BCommand "image" [img]] _) <- processSpecials o newSpec doc
            setModificationTime img (addUTCTime (negate (20 * 86400)) now)
            _ <- processSpecials o newSpec doc
            t <- getModificationTime img
            return (diffUTCTime now t < 600)) `finally` setCurrentDirectory old'
    return (r && pruned && touched)

-- | Translates a document with a diagram block twice (a fake tool that
-- succeeds stands in for graphviz) and compares the TeX.  The names of the
-- temporary files used to be random and reached the output.
determinism :: IO Bool
determinism = withTempDir $ \dir -> do
    let tool = dir </> "fake-dot"
    writeFile tool fakeGraphvizScript
    p <- getPermissions tool
    setPermissions tool (setOwnerExecutable True p)
    old <- getCurrentDirectory
    let opts = defOpts { optGraphviz = tool }
        doc = Document [ BParagraph "a", BVerbatim "digraph" "a -> b", BVerbatim "digraph" "b -> c"
                       , BVerbatim "digraph" "a -> b" ] []
        run = do
            (_, d) <- processSpecials opts newSpec doc
            return (toTeX defaultConfig d)
    setCurrentDirectory dir
    r <- (do a <- run; b <- run; return (a, b)) `finally` setCurrentDirectory old
    let (t1, t2) = r
    return (t1 == t2
            && stemFor (renderer "digraph") "a -> b" == stemFor (renderer "digraph") "a -> b"
            && stemFor (renderer "digraph") "a -> b" /= stemFor (renderer "digraph") "b -> c"
            && stemFor (renderer "digraph") "a" /= stemFor (renderer "graph") "a")
  where
    renderer n = case rendererFor n of { Just r -> r; Nothing -> error n }

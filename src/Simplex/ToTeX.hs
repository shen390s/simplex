{-# LANGUAGE Haskell2010 #-}

module Simplex.ToTeX (toTeX, docProps, warnings, directiveProblems, listingBlocks, verbatimNames) where

import Simplex.Parser
import Simplex.Config
import Simplex.Util
import Simplex.Table
import Simplex.EscapeTeX
import Simplex.Inline (inlineProblems, parseInline)
import Simplex.Commands (Cmd (..))
import Simplex.Specials (Renderer (..), renderers)

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (intersperse, isInfixOf, nubBy, sortBy)
import Data.Ord (comparing)
import Data.Maybe

import Prelude hiding (lex)

makePreambleLengths p
  = let s x v
            | isValidLength v = ("\\setlength{\\" ++ x ++ "}{" ++ v ++ "}\n")
            | otherwise = ""
        f (x, (def, _))
            | isJust def = maybe (s x $ fromJust def) (s x) (lookup x p)
            | otherwise  = maybe ""                   (s x) (lookup x p)
    in  concat $ map f knownLengths

gatherDimensions :: [(String, String)] -> [String]
gatherDimensions decl = case decl of
    (("margin-left", v) : xs)   -> ("left="   ++ v) : gatherDimensions xs
    (("margin-right", v) : xs)  -> ("right="  ++ v) : gatherDimensions xs
    (("margin-top", v) : xs)    -> ("top="    ++ v) : gatherDimensions xs
    (("margin-bottom", v) : xs) -> ("bottom=" ++ v) : gatherDimensions xs
    (("margins", v) : _xs)       -> zipWith (++) ["top=", "right=", "bottom=", "left="] $ words v
    (_ : xs)                    -> gatherDimensions xs
    []                          -> []

makeDimensions p
    | dim == [] = ""
    | otherwise = "\\usepackage[" ++ (concat (intersperse "," dim)) ++ "]{geometry}\n"
        where
            dim = nubBy (\a b -> pref a == pref b ) $ gatherDimensions p
            pref = fst . break (== '=')

makeFancyHeader _p = ""

itemsToTeX :: [Items] -> String
itemsToTeX = concatMap f
    where
        f (Item x) = "\\item " ++ escapeTeX "\n" x
        f (Items Itemize is) =
            "\\begin{itemize}\n" ++ itemsToTeX is ++ "\\end{itemize}\n"
        f (Items Enumerate is) =
            "\\begin{enumerate}\n" ++ itemsToTeX is ++ "\\end{enumerate}\n"

articleType ((x, _): xs)
    | x `elem` documentClasses = x
    | otherwise = articleType xs
articleType [] = "article"

documentClass cfg props
    | oStandalone cfg = "\\documentclass[preview]{standalone}\n"
    | oLetter cfg = "\\documentclass[a4paper]{scrlttr2}\n"
    | otherwise = concat $ "\\documentclass[a4paper"

          : maybe "" (',':) (lookup "fontsize" props)
          : maybe "" (const ",draft") (lookup "draft" props)
          : maybe "" (const ",landscape") (lookup "landscape" props)

          : "]{" : articleType props : ["}\n"]

docProps _doc@(Document _blocks props) = props

-- | Problems found in the document, each with the index of the block it is
-- about.  They are shown on stderr.  Nothing here stops a build: like TeX,
-- Simplex goes on and makes the best of it.
warnings :: Document -> [(Int, String)]
warnings (Document blocks _) = [ (i, m) | (i, b) <- zip [0 ..] blocks, m <- f b ] ++ groups
    where
        f (BAny "%" _) = []
        f (BAny t _)
            | t `elem` ["=>", "=!>", "<=", "<!=", "<=>", "<!>"] = []   -- arrow paragraphs
            | otherwise = ["unknown block: " ++ t]
        -- problems shown in the document: a missing or cyclic include, a
        -- failed diagram tool
        f (BVerbatim "error" msg) = [takeWhile (/= '\n') msg]
        f (BVerbatim name _)
            | name `notElem` verbatimNames
            = ["unknown block `." ++ name ++ "' is shown as plain verbatim text"
               ++ didYouMean name]
        f (BCommand c args) = commandProblems c args
        f blk = concatMap (inlineProblems . parseInline) (inlineTexts blk)

        -- the groups that commands open (columns, figure) and close again
        groups = finish (foldl step (Nothing, Nothing, []) (zip [0 :: Int ..] blocks))
        step (cols, fig, ps) (i, BCommand c args) = case c of
            "columns" | validColumns args -> (Just i, fig, ps)
            "endcolumns" | isNothing cols -> (cols, fig, ps ++ [(i, "endcolumns without an open columns")])
                         | otherwise      -> (Nothing, fig, ps)
            "reset"     -> (Nothing, fig, ps)
            "figure"    -> (cols, Just i, ps)
            "endfigure" | isNothing fig -> (cols, fig, ps ++ [(i, "endfigure without an open figure")])
                        | otherwise     -> (cols, Nothing, ps)
            "caption" | isNothing fig -> (cols, fig, ps ++ [(i, "caption outside a figure is ignored")])
            _ -> (cols, fig, ps)
        step st _ = st
        finish (cols, fig, ps) =
            ps ++ [ (i, "columns is not closed by endcolumns or reset before the end of the document")
                  | Just i <- [cols] ]
              ++ [ (i, "figure is not closed by endfigure before the end of the document")
                 | Just i <- [fig] ]

-- | The texts of a block that have inline markup.
inlineTexts :: Block -> [String]
inlineTexts b = case b of
    BParagraph s     -> [s]
    BSection s       -> [s]
    BSubsection s    -> [s]
    BSubsubsection s -> [s]
    BChapter s       -> [s]
    BPart s          -> [s]
    BAdvise l        -> l
    BItems is        -> items is
    BDescription l   -> concat [ [a, c] | (a, c) <- l ]
    BDescribeItems l -> concat [ [a, c] | (a, c) <- l ]
    _                -> []
    where
        items (Item x)    = [x]
        items (Items _ l) = concatMap items l

-- | Whether the arguments of @columns@ make a valid number of columns.
validColumns :: [String] -> Bool
validColumns args = maybe False (>= 1) (readNat (concat (take 1 args)))

-- | The problems with one command line.
commandProblems :: String -> [String] -> [String]
commandProblems c args
    -- a length: the whole rest of the line.  A value without a backslash
    -- that is not a TeX length would make TeX complain; it is still passed on.
    | isJust (lookup c knownLengths) =
        if null args then [c ++ " needs a length"]
        else [ "`" ++ value ++ "' is not a TeX length (such as 1cm, 2em or 1pt plus 2pt)"
             | not (isValidLength value), '\\' `notElem` value ]
    | c `elem` knownCommands = extras 0
    | Just cmd <- lookup c specialCommands =
        maybe [] extras (cmdArity cmd)
        ++ [ "columns needs a positive number, not `" ++ unwords args ++ "'"
           | c == "columns", not (validColumns args) ]
    | otherwise = ["unknown command: " ++ c]
    where
        value = unwords args
        extras n = [ "`" ++ c ++ "' takes " ++ count n ++ "; ignoring: " ++ unwords (drop n args)
                   | length args > n ]
        count n | n == 0    = "no arguments"
                | n == 1    = "1 argument"
                | otherwise = show n ++ " arguments"

-- | The names that a @.name@ block can have.
verbatimNames :: [String]
verbatimNames = map fst listingBlocks
    ++ ["verbatim", "!", "ascii", "math", "equation", "$", "table", "error", "latex", "comment", "%"]
    ++ map rBlock renderers

-- | "; did you mean `.python'?" for a name that is close to a known one.
didYouMean :: String -> String
didYouMean name =
    case sortBy (comparing fst) [ (d, n) | n <- verbatimNames, all isAlpha n
                                         , let d = editDistance name n, d <= 2 ] of
        ((_, n) : _) -> "; did you mean `." ++ n ++ "'?"
        []           -> ""

-- | The number of single-character changes that turn one string into the other.
editDistance :: String -> String -> Int
editDistance s t = last (foldl row [0 .. length s] t)
    where
        row prev@(p : ps) c = scanl step (p + 1) (zip3 s prev ps)
            where step left (sc, diag, up) = minimum [up + 1, left + 1, diag + fromEnum (sc /= c)]
        row [] _ = []

-- | The directives (@name followed by a block) whose value is put into the
-- TeX source as it is, with the rule a value must satisfy.  A value that
-- breaks its rule would produce TeX that fails with a confusing message, so
-- it is dropped and reported instead.
directiveRules :: [(String, String -> Bool)]
directiveRules = [
        ("filedepth",    number)
    ,   ("sidetocdepth", number)
    ,   ("tocdepth",     number)
    ,   ("fontsize",     \v -> case span isDigit v of { (_:_, "pt") -> True; _ -> False })
    ,   ("pagestyle",    \v -> not (null v) && all isAlpha v)
    ,   ("language",     \v -> not (null v) && all (\c -> isAlphaNum c || c `elem` ",=-_") v)
    ,   ("css",          \v -> not (null v) && not (any (`elem` "{}\\%#$&^~\n") v))
    ]
    where
        number v = case v of
            ('-':ds) -> digits ds
            ds       -> digits ds
        digits ds = not (null ds) && all isDigit ds

-- | Splits the directives into the usable ones and a message per rejected one.
checkDirectives :: [(String, String)] -> ([(String, String)], [String])
checkDirectives props = (good, concatMap complain bad)
    where
        ok (k, v) = maybe True ($ v) (lookup k directiveRules)
        good = filter ok props
        bad  = filter (not . ok) props
        complain (k, v) = ["invalid value for @" ++ k ++ ": " ++ show v ++ " (ignored)"]

-- | Problems with the directives of a document (see 'directivesOf'): a value
-- that is not usable, and a directive that is given again.  Each one comes
-- with the position it is about.
directiveProblems :: [(String, String, Pos)] -> [(Pos, String)]
directiveProblems ds = invalid ++ again
    where
        invalid = [ (p, "invalid value for @" ++ n ++ ": " ++ show v ++ " (ignored)")
                  | (n, v, p) <- ds, not (maybe True ($ v) (lookup n directiveRules)) ]
        again = [ (p, "@" ++ n ++ " was already given at " ++ showPos q ++ "; the last one is used")
                | (i, (n, _, p)) <- zip [0 :: Int ..] ds
                , (_, _, q) : _ <- [ [ d | d@(n', _, _) <- take i ds, n' == n ] ] ]

-- | The lwarp setup, which is only needed for HTML output.
htmlPreamble :: [(String, String)] -> String
htmlPreamble props = concat [
        "\\usepackage[\nlatexmk\n]{lwarp}\n"
    ,   maybe "" (\x -> "\\setcounter{FileDepth}{" ++ x ++ "}\n") (lookup "filedepth" props)
    ,   maybe "" (\x -> "\\setcounter{SideTOCDepth}{" ++ x ++ "}\n") (lookup "sidetocdepth" props)
    ,   maybe "" (const "\\boolfalse{FileSectionNames}\n") (lookup "nofilesectionnames" props)
    ,   maybe "" (\x -> "\\CSSFilename{" ++ x ++ "}\n") (lookup "css" props)
    ]

-- | Whether the document needs the lipsum package: the @lipsum command, or
-- a mention of it in raw LaTeX.
usesLipsum :: [Block] -> [(String, String)] -> Bool
usesLipsum blocks props = any block blocks || maybe False mentions (lookup "preamble" props)
    where
        block (BCommand "lipsum" _) = True
        block (BVerbatim "latex" t) = mentions t
        block _ = False
        mentions = isInfixOf "lipsum"

-- | The verbatim blocks that are typeset as code, and the options given to
-- @lstlisting@ for them.
listingBlocks :: [(String, String)]
listingBlocks = [
        ("code",    "")
    ,   ("code$",   "")
    ,   ("@",       "[mathescape]")
    ,   ("#",       "")
    ,   ("php",     "[language = php]")
    ,   ("java",    "[language = java]")
    ,   ("python",  "[language = python]")
    ,   ("haskell", "[language = haskell]")
    ,   ("c",       "[language = C]")
    ,   ("cpp",     "[language = C++]")
    ,   ("sql",     "[language = SQL]")
    ,   ("xml",     "[language = XML]")
    ,   ("html",    "[language = HTML]")
    ,   ("perl",    "[language = Perl]")
    ,   ("ruby",    "[language = Ruby]")
    ,   ("bash",    "[language = bash]")
    ,   ("tex",     "[language = TeX]")
    ]

toTeX cfg doc@(Document blocks props0) = concat $ preamble $ toTeX' cfg' $ blocks
    where
        props = fst (checkDirectives props0)
        cfg' = config cfg doc
        preamble xs =
            documentClass cfg' props

          : "\\usepackage{iftex}\n"
          : "\\ifPDFTeX"
          : "\\usepackage{lmodern} % pdflatex or dvi latex\n"
          : "\\usepackage[T1]{fontenc}\n"
          : "\\usepackage[utf8]{inputenc}\n"
          : "\\else\n"
          : "\\usepackage{fontspec} % XeLaTeX or LuaLaTeX\n"
          : "\\fi\n"
          : maybe
                 ""
                 (\_x -> "\\usepackage[heading = true ]{ctex}\n") 
                 (lookup "cjk" props)
          : (if oHtml cfg' then htmlPreamble props else "")
          : maybe
                ""
                (\x -> "\\usepackage[" ++ x ++ "]{babel}\n")
                (lookup "language" props)

          : "\\usepackage{fancyhdr}\n"
          : "\\usepackage{tabularx}\n"

          : "\\usepackage{amsmath}\n"
          : "\\usepackage{amsfonts}\n"
          : "\\usepackage{amssymb}\n"

          : "\\usepackage{stmaryrd}\n"

          : "\\usepackage{verbatim}\n"
          : "\\usepackage{listings}\n"
          : "\\usepackage{multicol}\n"

          -- lwarp replaces color by a version that loads xcolor without
          -- options, so in HTML mode xcolor must be loaded once, with all of
          -- them, instead of color followed by xcolor[table]
          : (if oHtml cfg'
               then "\\usepackage[usenames,dvipsnames,table]{xcolor}\n"
               else "\\usepackage[usenames,dvipsnames]{color}\n\\usepackage[table]{xcolor}\n")
          : "\\usepackage{multirow}\n"

          : "\\usepackage{lastpage}\n"
          : "\\usepackage{graphicx}\n"
          : maybe
                "\\usepackage[section]{placeins}\n"
                (const "")
                (lookup "letter" props)
          : "\\usepackage{float}\n"

          : (if usesLipsum blocks props then "\\usepackage{lipsum}\n" else "")

          : "\\usepackage["
          : "colorlinks,"
          : "pdfpagelabels,"
          : "pdfstartview=FitH,"
          : "bookmarksopen=true,"
          : "bookmarksnumbered=true,"
          : "linkcolor=black,"
          : "plainpages=false,"
          : "hypertexnames=false,"
          : "citecolor=black,"
          : "urlcolor=black]"
          : "{hyperref}\n"

          : "\\lstset{"
          : "basicstyle=\\small\\ttfamily,"
          : "flexiblecolumns=false,"
          : "basewidth={0.5em,0.45em},"
          : "numbers=left,"
          : "numberstyle=\\tiny,"
          : "stepnumber=1,"
          : "numbersep=5pt,"
          : "keywordstyle=\\slshape,"
          : "literate={ö}{{\\\"o}}1\n{ä}{{\\\"a}}1{ü}{{\\\"u}}1{Ö}{{\\\"O}}1\n{Ä}{{\\\"A}}1{Ü}{{\\\"U}}1"
          : "}\n"

          : "\\makeatletter\n"
          : "\\def\\advise{\\par\\list\\labeladvise\n"
          : "{\\advance\\linewidth\\@totalleftmargin\n"
          : "\\@totalleftmargin\\z@\n"
          : "\\@listi\n"
          : "\\let\\small\\footnotesize \\small\\sffamily\n"
          : "\\parsep \\z@ \\@plus\\z@ \\@minus\\z@\n"
          : "\\topsep6\\p@ \\@plus1\\p@\\@minus2\\p@\n"
          : "\\def\\makelabel##1{\\hss\\llap{##1}}}}\n"
          : "\\let\\endadvise\\endlist\n"
          : "\\def\\advisespace{\\hbox{}\\qquad}\n"
          : "\\def\\labeladvise{$\\to$}\n"
          : "\\makeatother\n"

          : makePreambleLengths props
          : makeDimensions props
          : makeFancyHeader props

          : maybe
                ""
                (\x -> "\\pagestyle{" ++ x ++ "}\n")
                (lookup "pagestyle" props)

          : maybe
                ""
                (\x -> "\\chead{" ++ escapeTeX' "}\n" x)
                (lookup "chead" props)
          : maybe
                ""
                (\x -> "\\lhead{" ++ escapeTeX' "}\n" x)
                (lookup "lhead" props)
          : maybe
                ""
                (\x -> "\\rhead{" ++ escapeTeX' "}\n" x)
                (lookup "rhead" props)

          : maybe
                ""
                (\x -> "\\cfoot{" ++ escapeTeX' "}\n" x)
                (lookup "cfoot" props)
          : maybe
                ""
                (\x -> "\\lfoot{" ++ escapeTeX' "}\n" x)
                (lookup "lfoot" props)
          : maybe
                ""
                (\x -> "\\rfoot{" ++ escapeTeX' "}\n" x)
                (lookup "rfoot" props)

          : maybe
                ""
                (const $ "\\usepackage{endnotes}\n"
                      ++ "\\let\\footnote=\\endnote\n")
                (lookup "endnotes" props)

          : maybe
                ""
                (const "\\usepackage{setspace}\n\\doublespacing\n")
                (lookup "doublespacing" props)

          : maybe
                ""
                (\x -> "\\setcounter{tocdepth}{" ++ x ++ "}\n")
                (lookup "tocdepth" props)

          : maybe
                "\\newcommand{\\setkomavar}[2]{} %% FIXME: later\n"
                (\_x -> "")
                (lookup "letter" props)
          : maybe
                ""
                (\x -> "\\setkomavar{fromaddress}{" ++ escapeTeX' "}\n" x)
                (lookup "address" props)
          : maybe
                ""
                (\x -> "\\setkomavar{fromname}{" ++ escapeTeX' "}\n" x)
                (lookup "signature" props)
          : maybe
                ""
                (\x -> "\\setkomavar{subject}{" ++ escapeTeX' "}\n" x)
                (lookup "subject" props)

          : maybe ""
                (("\\author{" ++) . escapeTeX "}\n" . concat . intersperse ", " . lines)
                (lookup "authors" props)
          : maybe ""
                (("\\title{" ++) . escapeTeX' "}\n")
                (lookup "title" props)
          : maybe
                "\\date{\\today}\n"
                (("\\date{" ++) . escapeTeX' "}\n")
                (lookup "date" props)

          : maybe "" id (lookup "preamble" props)
          : "\n\n"

          : "\n\\begin{document}\n"

          : maybe ""
                (const "\\maketitle\n\\thispagestyle{empty}\n\n")
                (lookup "title" props)
          : maybe ""
                (("\\begin{abstract}\n" ++) . escapeTeX "\\end{abstract}\n\n")
                (lookup "abstract" props)          

          : maybe
                ""
                (const $ "\n\\begin{letter}{"
                    ++ maybe "\\color{red} You forgot to add @recipient"
                          (escapeTeX' "") (lookup "recipient" props)
                    ++ "}\n\\opening{"
                    ++ maybe defaultOpening
                          (escapeTeX' "") (lookup "opening" props)
                    ++ "}\n")
                (lookup "letter" props)

          : "\n{\n"
          : xs

toTeX' opt []
    = when' (oColumns opt > 0) "\\end{multicols}\n"
    : when' (oFigure opt) "\\end{figure}\n"
    : "\n}\n"
    : when' (oLetter opt)
            ("\\closing{" ++ escapeTeX' "}\n\\end{letter}\n" (oLetterClosing opt))
    : ["\\end{document}\n"]

toTeX' opt (BSection s : xs)
    = when' (doNewPageOnTopLevelHeading opt) "\\newpage\n"
    : "\\section" : when' (not $ doNumberSections opt) "*"
    : "{" : escapeTeX "}\n\n" (dropWhile isSpace s) : toTeX' opt xs

toTeX' opt (BSubsection s : xs)
    = "\\subsection" : when' (not $ doNumberSections opt) "*"
    : "{" : escapeTeX "}\n\n" (dropWhile isSpace s) : toTeX' opt xs

toTeX' opt (BSubsubsection s : xs)
    = "\\subsubsection" : when' (not $ doNumberSections opt) "*"
    : "{" : escapeTeX "}\n\n" (dropWhile isSpace s) : toTeX' opt xs

toTeX' opt (BPart s : xs)
    = "\\part{" : escapeTeX "}\n\n" (dropWhile isSpace s) : toTeX' opt xs

toTeX' opt (BChapter s : xs)
    = "\\chapter{" : escapeTeX "}\n\n" (dropWhile isSpace s) : toTeX' opt xs

toTeX' opt (BLine : xs)
    = "\n\\hspace{\\fill}\\rule{0.8\\linewidth}{0.7pt}\\hspace{\\fill}\n\n"
    : toTeX' opt xs

toTeX' opt (BAny "=>" s : xs)
    = "\\paragraph{$\\Rightarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BAny "=!>" s : xs)
    = "\\paragraph{$\\nRightarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BAny "<=" s : xs)
    = "\\paragraph{$\\Leftarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BAny "<!=" s : xs)
    = "\\paragraph{$\\nLeftarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BAny "<=>" s : xs)
    = "\\paragraph{$\\Leftrightarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BAny "<!>" s : xs)
    = "\\paragraph{$\\nLeftrightarrow$} " : escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BDefine w s : xs)
    = "\\paragraph{" : escapeTeX ('}' : escapeTeX "\n\n" s) w : toTeX' opt xs

toTeX' opt (BRemark w s : xs)
    = "\\subparagraph{\\underline{" : escapeTeX ('}' : '}' : escapeTeX "\n\n" s) w : toTeX' opt xs

toTeX' opt (BAdvise l : xs)
    = "\\begin{advise}\n"
    : (concat ("\\item " : intersperse "\\item " (map (escapeTeX "\n") l)))
    : "\\end{advise}\n" : toTeX' opt xs

toTeX' opt (BItems (Items Itemize is) : xs)
    = "\\begin{itemize}\n"
    : itemsToTeX is
    : "\\end{itemize}\n" : toTeX' opt xs

toTeX' opt (BItems (Items Enumerate is) : xs)
    = "\\begin{enumerate}\n"
    : itemsToTeX is
    : "\\end{enumerate}\n" : toTeX' opt xs

toTeX' opt (BDescription l : xs)
    = "\\begin{description}\n"
    : concat (map (\(dt, dd) -> "\\item[" ++ escapeTeX (']' : ' ' : escapeTeX "\n" dd) dt) l)
    : "\\end{description}\n" : toTeX' opt xs

toTeX' opt (BDescribeItems l : xs)
    = "\\begin{itemize}\n"
    : concat (map (\(dt, dd) -> "\\item[\\textbf{" ++ escapeTeX ('}' : ']' : ' ' : escapeTeX "\n" dd) dt) l)
    : "\\end{itemize}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "ascii" l : xs)
    = "\\begin{verbatim}\n" : l : "\\end{verbatim}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "verbatim" l : xs)
    = "\\begin{verbatim}\n" : l : "\\end{verbatim}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "!" l : xs)
    = "\\begin{verbatim}\n" : l : "\\end{verbatim}\n" : toTeX' opt xs

toTeX' opt (BVerbatim name l : xs)
    | Just o <- lookup name listingBlocks
    = ("\\begin{lstlisting}" ++ o ++ "\n") : l : "\\end{lstlisting}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "math" l : xs)
    = "\\begin{displaymath}\n" : safeTeX l : "\\end{displaymath}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "equation" l : xs)
    = "\\begin{equation}\n" : safeTeX l : "\\end{equation}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "table" l : xs)
    = toTeX' opt (BTable (mkAsciiTable l) : xs)

toTeX' opt (BVerbatim "error" l : xs)
    = "\\textcolor{red}{Exception: " : plainTeX l : "}\n\n" : toTeX' opt xs

toTeX' opt (BVerbatim "$" l : xs)
    = "\\begin{displaymath}\n" : safeTeX l : "\\end{displaymath}\n" : toTeX' opt xs

toTeX' opt (BVerbatim "latex" l : xs)
    = "\n" : l : "\n" : toTeX' opt xs

toTeX' opt (BVerbatim "comment" l : xs)
    = "\n" : (unlines $ map ('%':) $ lines l) : "\n" : toTeX' opt xs

toTeX' opt (BVerbatim "%" l : xs)
    = "\n" : (unlines $ map ('%':) $ lines l) : "\n" : toTeX' opt xs

toTeX' opt (BVerbatim _ l : xs)
    = "\\begin{verbatim}\n" : l : "\\end{verbatim}\n" : toTeX' opt xs

toTeX' opt (BTable table : xs)
    = mkTable table : toTeX' opt xs

toTeX' opt (BAny "%" _ : xs)
    = toTeX' opt xs

-- maybe report unknown BAny here
toTeX' opt (BAny t _s : xs)
    = "\\textcolor{red}{Unknown Block: " : plainTeX t : "}\n\n" : toTeX' opt xs

toTeX' opt (BParagraph s : xs)
    = escapeTeX "\n\n" s : toTeX' opt xs

toTeX' opt (BCommand c args@(_:_) : xs)
    | isJust l = "\\setlength{\\" : c : "}{" : unwords args : "}\n" : toTeX' opt xs
        where l = lookup c knownLengths

toTeX' opt (BCommand c args : xs)
    | c `elem` knownCommands = ('\\' : c) : "\n" : toTeX' opt xs
    | isJust c' = snd r : "\n" : toTeX' (fst r) xs
    | otherwise = "\\textcolor{red}{Unknown Command: " : plainTeX c : "}\n\n" : toTeX' opt xs
        where c' = lookup c specialCommands
              r  = cmdRun (fromJust c') opt args

-- blocks the parser never produces today (BImport, a bare BItems Item)
toTeX' opt (_ : xs) = toTeX' opt xs



{-# LANGUAGE Haskell2010 #-}

-- | The LaTeX backend.
module Simplex.Backend.LaTeX (
        latexBackend, listingBlocks, directiveRules, checkDirectives
    ) where

import Simplex.Parser
import Simplex.Config
import Simplex.Util
import Simplex.Table
import Simplex.EscapeTeX
import Simplex.Backend
import Simplex.Commands (Cmd (..))
import Simplex.Inline (Inline)
import Simplex.MathML (cleanFormula, isNumberedEnv)

import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.List (intersperse, isInfixOf, nubBy)
import Data.Maybe

import Prelude hiding (lex)

-- | Writes documents as LaTeX.
latexBackend :: Backend
latexBackend = Backend {
        bHead         = latexHead,
        bFoot         = \c _ -> latexFoot c,
        bResolve      = False,
        bNativeNotes  = False,
        bNotes        = const "",
        bHeading      = latexHeading,
        bToc          = \_ _ _ -> "\\tableofcontents\n",
        bSplit        = \_ _ -> False,
        bTarget       = \_ _ a -> '#' : a,
        bParagraph    = \s -> text s ++ "\n\n",
        bRule         = "\n\\hspace{\\fill}\\rule{0.8\\linewidth}{0.7pt}\\hspace{\\fill}\n\n",
        bArrow        = latexArrow,
        bDefine       = \w s -> "\\paragraph{" ++ text w ++ "}" ++ text s ++ "\n\n",
        bRemark       = \w s -> "\\subparagraph{\\underline{" ++ text w ++ "}}" ++ text s ++ "\n\n",
        bAdvise       = latexAdvise,
        bList         = latexList,
        bDescription  = latexDescription,
        bVerbatim     = latexVerbatim,
        bTable        = \t _ -> mkTable t,
        bUnknownBlock = \t -> "\\textcolor{red}{Unknown Block: " ++ plainTeX t ++ "}\n\n",
        bCommand      = latexCommand
    }

-- | An inline text as TeX.
text :: [Inline] -> String
text = renderInline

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
    ,   ("htmlstyle",    \v -> '<' `notElem` v)
    ,   ("bibliography", \v -> not (null (words v)) && all (\c -> c < '\128' && (c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9'] || c `elem` "_-./, ")) v)
    ,   ("bibstyle",     \v -> not (null v) && all (\c -> c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` "-_") v)
    ,   ("katex",        addressOk)
    ,   ("mathjax",      addressOk)
    ]
    where
        -- an address that goes into an attribute of the page
        addressOk v = not (null v) && not (any (`elem` "\"'<>\\ \n\t") v)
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

-- | The preamble and the start of the document.
latexHead :: Config -> [Block] -> [(String, String)] -> String
latexHead cfg' blocks props0 = concat preamble
    where
        props = fst (checkDirectives props0)
        preamble =
            documentClass cfg' props

          : (if oLuaOnly cfg'
               then "\\usepackage{fontspec} % retex (LuaLaTeX)\n"
               else "\\usepackage{iftex}\n"
                 ++ "\\ifPDFTeX"
                 ++ "\\usepackage{lmodern} % pdflatex or dvi latex\n"
                 ++ "\\usepackage[T1]{fontenc}\n"
                 ++ "\\usepackage[utf8]{inputenc}\n"
                 ++ "\\else\n"
                 ++ "\\usepackage{fontspec} % XeLaTeX or LuaLaTeX\n"
                 ++ "\\fi\n")
          : maybe
                 ""
                 (\_x -> "\\usepackage[heading = true ]{ctex}\n") 
                 (lookup "cjk" props)
          : (if oLwarp cfg' then htmlPreamble props else "")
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
          : (if oLwarp cfg'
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
          : []

latexFoot :: Config -> String
latexFoot opt = concat (
      when' (oColumns opt > 0) "\\end{multicols}\n"
    : when' (oFigure opt) "\\end{figure}\n"
    : "\n}\n"
    : when' (oLetter opt)
            ("\\closing{" ++ escapeTeX' "}\n\\end{letter}\n" (oLetterClosing opt))
    : ["\\end{document}\n"])

latexHeading :: Config -> HeadingInfo -> [Inline] -> String
latexHeading opt info s = case hLevel info of
    HSection -> when' (doNewPageOnTopLevelHeading opt) "\\newpage\n"
                ++ "\\section" ++ when' (not $ doNumberSections opt) "*" ++ arg
    HSubsection -> "\\subsection" ++ when' (not $ doNumberSections opt) "*" ++ arg
    HSubsubsection -> "\\subsubsection" ++ when' (not $ doNumberSections opt) "*" ++ arg
    HPart -> "\\part" ++ arg
    HChapter -> "\\chapter" ++ arg
    where arg = "{" ++ text s ++ "}\n\n"

latexArrow :: Arrow -> [Inline] -> String
latexArrow a s = "\\paragraph{" ++ symbol ++ "} " ++ text s ++ "\n\n"
    where symbol = case a of
              Implies       -> "$\\Rightarrow$"
              NotImplies    -> "$\\nRightarrow$"
              ImpliedBy     -> "$\\Leftarrow$"
              NotImpliedBy  -> "$\\nLeftarrow$"
              Equivalent    -> "$\\Leftrightarrow$"
              NotEquivalent -> "$\\nLeftrightarrow$"

latexAdvise :: [[Inline]] -> String
latexAdvise l = "\\begin{advise}\n"
    ++ concat ("\\item " : intersperse "\\item " (map (\i -> text i ++ "\n") l))
    ++ "\\end{advise}\n"

latexList :: ItemType -> [ListItem] -> String
latexList t is = "\\begin{" ++ env ++ "}\n" ++ concatMap item is ++ "\\end{" ++ env ++ "}\n"
    where
        env = case t of Itemize -> "itemize"; Enumerate -> "enumerate"
        item (LItem x)    = "\\item " ++ text x ++ "\n"
        item (LList t' l) = latexList t' l

latexDescription :: DescKind -> [([Inline], [Inline])] -> String
latexDescription Description l =
    "\\begin{description}\n"
    ++ concat [ "\\item[" ++ text dt ++ "] " ++ text dd ++ "\n" | (dt, dd) <- l ]
    ++ "\\end{description}\n"
latexDescription DescribeItems l =
    "\\begin{itemize}\n"
    ++ concat [ "\\item[\\textbf{" ++ text dt ++ "}] " ++ text dd ++ "\n" | (dt, dd) <- l ]
    ++ "\\end{itemize}\n"

latexVerbatim :: String -> String -> String
latexVerbatim name l = case name of
    "ascii"    -> verbatim
    "verbatim" -> verbatim
    "!"        -> verbatim
    _ | Just o <- lookup name listingBlocks
               -> "\\begin{lstlisting}" ++ o ++ "\n" ++ l ++ "\\end{lstlisting}\n"
    "math"     -> display
    "equation" -> "\\begin{equation}\n" ++ safeTeX l ++ "\\end{equation}\n"
    "error"    -> "\\textcolor{red}{Exception: " ++ plainTeX l ++ "}\n\n"
    "$"        -> display
    "latex"    -> "\n" ++ l ++ "\n"
    "comment"  -> comment
    "%"        -> comment
    _          -> verbatim
    where
        verbatim = "\\begin{verbatim}\n" ++ l ++ "\\end{verbatim}\n"
        -- the environments of amsmath with several lines are displays of their
        -- own; amsmath allows \tag in the starred equation, not in displaymath
        display
            | isNumberedEnv l = safeTeX l
            | otherwise = case cleanFormula l of
                Just (_, rows) | any (not . null . snd) rows -> "\\begin{equation*}\n" ++ safeTeX l ++ "\\end{equation*}\n"
                _              -> "\\begin{displaymath}\n" ++ safeTeX l ++ "\\end{displaymath}\n"
        comment  = "\n" ++ (unlines $ map ('%':) $ lines l) ++ "\n"

latexCommand :: Config -> String -> [String] -> (Config, String)
latexCommand opt c args
    | isJust l, not (null args) = (opt, "\\setlength{\\" ++ c ++ "}{" ++ unwords args ++ "}\n")
    | c `elem` knownCommands = (opt, ('\\' : c) ++ "\n")
    | isJust c' = let (opt', s) = cmdRun (fromJust c') opt args in (opt', s ++ "\n")
    | otherwise = (opt, "\\textcolor{red}{Unknown Command: " ++ plainTeX c ++ "}\n\n")
    where l  = lookup c knownLengths
          c' = lookup c specialCommands

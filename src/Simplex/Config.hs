{-# LANGUAGE Haskell2010 #-}

module Simplex.Config (
        verbs, knownLengths, knownSymbols, knownCommands, isCommand, isReserved,
        specialCommands, specialSymbols,
        Config (..), config, defaultConfig,
        documentClasses, directiveFlags, directiveValues, directiveRequired, defaultClosing, defaultOpening
    ) where

import Simplex.Parser
import Simplex.Commands (Cmd (..), Command (..))
import qualified Simplex.Commands as C
import Simplex.ConfigData
import Simplex.Util

import Data.List
import Data.Maybe (isJust)

config cfg (Document blocks props)
 = configuration { oLetter = maybe False (const True)
                                   (lookup "letter" props),
                   oLetterClosing = maybe defaultClosing id
                                    (lookup "closing" props),
                   oLetterSignature = maybe "" id (lookup "signature" props),
                   oBibFile = lookup "bibliography" props,
                   oBibStyle = lookup "bibstyle" props,
                   oHasParts = not (null [ () | BPart _ <- blocks ]),
                   oHasChapters = not (null [ () | BChapter _ <- blocks ]),
                   doNewPageOnTopLevelHeading = maybe False (const True)
                                                      (lookup "newpagesections" props) }
 where
    configuration = conf cfg blocks

conf c (BCommand "tableofcontents" [] : xs) = conf (c { doNumberSections = True }) xs
conf c (_x : xs) = conf c xs
conf c _ = c

defaultOpening = "Dear Sir or Madam,"
defaultClosing = "Yours Faithfully,"

documentClasses = ["article", "book", "report", "slides", "scrartcl"]

-- | The directives that are a switch: they need no value.
directiveFlags = ["cjk", "doublespacing", "draft", "embedimages", "endnotes", "landscape", "letter",
                  "mathml", "newpagesections", "nofilesectionnames"] ++ documentClasses

-- | The directives that need a value.
directiveValues
 = ["abstract", "address", "authors", "bibliography", "bibstyle", "cfoot", "chead", "closing", "css", "date",
    "filedepth", "fontsize", "htmlstyle", "katex", "language", "lfoot", "lhead", "margin-bottom",
    "margin-left", "margin-right", "margin-top", "margins", "mathjax", "opening",
    "pagestyle", "preamble", "recipient", "rfoot", "rhead", "sidetocdepth",
    "signature", "subject", "template", "title", "tocdepth"]

-- | The directives that are no use without a value.  The others may be empty
-- on purpose: an empty @lhead clears the header, an empty @date leaves out
-- the date.
directiveRequired
 = ["bibliography", "css", "filedepth", "fontsize", "katex", "language", "margin-bottom", "margin-left",
    "margin-right", "margin-top", "margins", "mathjax", "pagestyle", "sidetocdepth",
    "template", "tocdepth"]

-- chars that introduce an inline verbatim
verbs = "#!@"

knownLengths
 = [("baselineskip",    (Nothing, "The normal vertical distance between lines in a paragraph")),
    ("baselinestretch", (Nothing, "Multiplies @baselineskip")),
    ("columnsep",       (Just "20pt",  "The distance between columns")),
    ("columnwidth",     (Nothing, "The width of the column")),
    ("evensidemargin",  (Nothing, "The margin for 'even' pages (think of a printed booklet)")),
    ("oddsidemargin",   (Nothing, "The margin for 'odd' pages (think of a printed booklet)")),
    ("paperwidth",      (Nothing, "The width of the page")),
    ("paperheight",     (Nothing, "The height of the page")),
    ("textfloatsep",    (Just "10pt plus 4pt minus 3pt", "")),
    ("parskip",         (Just "1ex",  "The extra vertical space between paragraphs")),
    ("parindent",       (Just "0cm",   "The normal paragraph indentation")),
    ("textwidth",       (Nothing, "The width of the text on the page")),
    ("textheight",      (Nothing, "The height of text on the page")),
    ("tabcolsep",       (Nothing, "The default separation between columns in a tabular environment")),
    ("topmargin",       (Nothing, "The size of the top margin")),
    ("columnseprule",   (Nothing, "")),
    ("headheight",      (Nothing, ""))]

knownSymbols
 = ["alpha", "beta", "chi", "delta", "epsilon", "eta", "gamma",
    "iota", "kappa", "lambda", "mu", "nu", "omega", "phi",
    "pi", "psi", "rho", "sigma", "tau", "theta", "upsilon",
    "xi", "zeta", "digamma", "varepsilon", "varkappa", "varphi",
    "varpi", "varrho", "varsigma", "vartheta",

    "Delta", "Gamma", "Lambda", "Omega", "Phi", "Pi", "Psi",
    "Sigma", "Theta", "Upsilon", "Xi",

    "aleph", "beth", "daleth", "gimel",

    "vert", "Vert",
    "langle", "rangle", "lfloor", "rfloor", "lceil", "rceil",
    "llcorner", "lrcorner", "ulcorner", "urcorner",

    "leftarrow", "Leftarrow", "rightarrow", "Rightarrow",
    "leftrightarrow", "Leftrightarrow", "longleftarrow",
    "Longleftarrow", "longrightarrow", "Longrightarrow",
    "longleftrightarrow", "Longleftrightarrow",

    "uparrow", "Uparrow", "downarrow", "Downarrow",
    "updownarrow", "Updownarrow", "mapsto", "hookleftarrow",
    "leftharpoonup", "leftharpoondown", "rightleftharpoons",
    "longmapsto", "hookrightarrow", "rightharpoonup",
    "rightharpoondown", "leadsto",
    "nearrow", "searrow", "swarrow", "nwarrow",

    "dashrightarrow", "leftrightarrows", "leftarrowtail",
    "curvearrowleft", "upuparrows", "multimap",
    "rightleftarrows", "twoheadrightarrow",
    "Rsh", "downharpoonright", "nleftarrow", "nRightarrow",
    "nrightarrow", "nleftrightarrow", "nLeftarrow",
    "nLeftrightarrow",
    "dashleftarrow", "Lleftarrow", "looparrowleft",
    "circlearrowleft", "upharpoonleft", "leftrightsquigarrow",
    "rightarrowtail", "curvearrowright",
    "downdownarrows", "rightsquigarrow", "leftleftarrows",
    "twoheadleftarrow", "leftrightharpoons", "Lsh",
    "downharpoonleft", "rightrightarrows",
    "looparrowright", "circlearrowright", "upharpoonright",

    "sum", "prod", "coprod", "int", "oint", "iint",
    "biguplus", "bigcap", "bigcup",
    "bigoplus", "bigotimes", "bigodot",
    "bigvee", "bigwedge", "bigsqcup",

    "ast", "star", "cdot", "circ", "bullet", "bigcirc", "diamond",
    "times", "div", "centerdot", "circledast", "circledcirc",
    "circleddash", "dotplus", "divideontimes", "pm", "mp",
    "amalg", "odot", "ominus", "oplus", "oslash", "otimes",
    "wr", "Box", "boxplus", "boxminus", "boxtimes", "boxdot",
    "square", "cap", "cup", "uplus", "sqcap", "sqcup",
    "wedge", "vee", "dagger", "ddagger", "barwedge", "curlywedge",
    "Cap", "bot", "intercal", "doublebarwedge", "lhd", "rhd",
    "triangleleft", "triangleright", "unlhd", "unrhd",
    "bigtriangledown", "bigtriangleup", "setminus", "veebar",
    "curlyvee", "Cup", "top", "rightthreetimes", "leftthreetimes",

    "equiv", "cong", "neq", "sim", "simeq", "approx", "asymp",
    "doteq", "propto", "models", "leq", "prec", "preceq", "ll",
    "subset", "subseteq", "sqsubset", "sqsubseteq", "dashv",
    "in", "ni", "notin", "geq", "succ", "succeq", "gg", "supset",
    "supseteq", "sqsupset", "sqsupseteq", "vdash", "perp", "mid",
    "parallel", "bowtie", "Join", "ltimes", "rtimes", "smile",
    "frown",

    "approxeq", "thicksim", "backsim", "backsimeq", "triangleq",
    "circeq", "bumpeq", "Bumpeq", "doteqdot", "thickapprox",
    "fallingdotseq", "risingdotseq", "varpropto", "therefore",
    "because", "eqcirc", "leqq", "leqslant", "lessapprox",
    "lll", "lessdot", "lesssim", "eqslantless", "precsim",
    "precapprox", "Subset", "subseteqq", "preccurlyeq",
    "curlyeqprec", "blacktriangleleft", "trianglelefteq",
    "vartriangleleft", "geqq", "geqslant", "gtrapprox", "ggg",
    "gtrdot", "gtrsim", "eqslantgtr", "succsim", "succapprox",
    "Supset", "supseteqq", "succcurlyeq",
    "curlyeqsucc", "blacktriangleright", "trianglerighteq",
    "vartriangleright", "lessgtr", "lesseqgtr", "gtreqqless",
    "gtreqless", "gtrless", "backepsilon", "between", "pitchfork",
    "shortmid", "smallfrown", "smallsmile", "Vdash", "vDash",
    "Vvdash", "shortparallel",

    "ncong", "nmid", "nparallel", "nshortmid", "nshortparallel",
    "nsim", "nVDash", "nvDash", "nvdash", "ntriangleleft",
    "ntrianglelefteq", "ntriangleright", "ntrianglerighteq",
    "nleq", "nleqq", "nleqslant", "nless", "nprec", "npreceq",
    "precnapprox", "precnsim", "lnapprox", "lneq", "lneqq", "lnsim",
    "lvertneqq", "ngeq", "ngeqq", "ngeqslant", "ngtr", "nsucc",
    "nsucceq", "succnapprox", "succnsim", "gnapprox", "gneq",
    "gneqq", "gnsim", "gvertneqq", "nsubseteq", "nsupseteq",
    "nsubseteqq", "nsupseteqq", "subsetneq", "supsetneq",
    "subsetneqq", "supsetneqq", "varsubsetneq", "varsupsetneq",
    "varsubsetneqq", "varsupsetneqq",

    "infty", "nabla", "partial", "eth", "clubsuit", "diamondsuit",
    "heartsuit", "spadesuit", "cdots", "vdots", "ldots", "ddots",
    "Im", "Re", "forall", "exists", "nexists", "emptyset",
    "varnothing", "imath", "jmath", "ell", "iiiint", "iiint",
    "sharp", "flat", "natural", "Bbbk", "bigstar", "diagdown",
    "diagup", "Diamond", "Finv", "Game", "hbar", "hslash", "lozenge",
    "mho", "prime", "surd", "wp", "angle", "complement",
    "measuredangle", "sphericalangle", "triangledown", "triangle",
    "vartriangle", "blacklozenge", "blacksquare", "blacktriangle",
    "blacktriangledown", "backprime", "circledS" ]

specialSymbols =
   [("lastpage", "\\pageref{LastPage}"),
    ("thepage", "\\thepage"),
    ("thechapter", "\\thechapter"),
    ("thesection", "\\thesection"),

    ("A", "\\ensuremath{\\mathbb{A}}"),
    ("B", "\\ensuremath{\\mathbb{B}}"),
    ("C", "\\ensuremath{\\mathbb{C}}"),
    ("D", "\\ensuremath{\\mathbb{D}}"),
    ("E", "\\ensuremath{\\mathbb{E}}"),
    ("F", "\\ensuremath{\\mathbb{F}}"),
    ("G", "\\ensuremath{\\mathbb{G}}"),
    ("H", "\\ensuremath{\\mathbb{H}}"),
    ("I", "\\ensuremath{\\mathbb{I}}"),
    ("J", "\\ensuremath{\\mathbb{J}}"),
    ("K", "\\ensuremath{\\mathbb{K}}"),
    ("L", "\\ensuremath{\\mathbb{L}}"),
    ("M", "\\ensuremath{\\mathbb{M}}"),
    ("N", "\\ensuremath{\\mathbb{N}}"),
    ("O", "\\ensuremath{\\mathbb{O}}"),
    ("P", "\\ensuremath{\\mathbb{P}}"),
    ("Q", "\\ensuremath{\\mathbb{Q}}"),
    ("R", "\\ensuremath{\\mathbb{R}}"),
    ("S", "\\ensuremath{\\mathbb{S}}"),
    ("T", "\\ensuremath{\\mathbb{T}}"),
    ("U", "\\ensuremath{\\mathbb{U}}"),
    ("V", "\\ensuremath{\\mathbb{V}}"),
    ("W", "\\ensuremath{\\mathbb{W}}"),
    ("X", "\\ensuremath{\\mathbb{X}}"),
    ("Y", "\\ensuremath{\\mathbb{Y}}"),
    ("Z", "\\ensuremath{\\mathbb{Z}}"),

    ("Af", "\\ensuremath{\\mathfrak{A}}"),
    ("Bf", "\\ensuremath{\\mathfrak{B}}"),
    ("Cf", "\\ensuremath{\\mathfrak{C}}"),
    ("Df", "\\ensuremath{\\mathfrak{D}}"),
    ("Ef", "\\ensuremath{\\mathfrak{E}}"),
    ("Ff", "\\ensuremath{\\mathfrak{F}}"),
    ("Gf", "\\ensuremath{\\mathfrak{G}}"),
    ("Hf", "\\ensuremath{\\mathfrak{H}}"),
    ("If", "\\ensuremath{\\mathfrak{I}}"),
    ("Jf", "\\ensuremath{\\mathfrak{J}}"),
    ("Kf", "\\ensuremath{\\mathfrak{K}}"),
    ("Lf", "\\ensuremath{\\mathfrak{L}}"),
    ("Mf", "\\ensuremath{\\mathfrak{M}}"),
    ("Nf", "\\ensuremath{\\mathfrak{N}}"),
    ("Of", "\\ensuremath{\\mathfrak{O}}"),
    ("Pf", "\\ensuremath{\\mathfrak{P}}"),
    ("Qf", "\\ensuremath{\\mathfrak{Q}}"),
    ("Rf", "\\ensuremath{\\mathfrak{R}}"),
    ("Sf", "\\ensuremath{\\mathfrak{S}}"),
    ("Tf", "\\ensuremath{\\mathfrak{T}}"),
    ("Uf", "\\ensuremath{\\mathfrak{U}}"),
    ("Vf", "\\ensuremath{\\mathfrak{V}}"),
    ("Wf", "\\ensuremath{\\mathfrak{W}}"),
    ("Xf", "\\ensuremath{\\mathfrak{X}}"),
    ("Yf", "\\ensuremath{\\mathfrak{Y}}"),
    ("Zf", "\\ensuremath{\\mathfrak{Z}}"),

    ("Ac", "\\ensuremath{\\mathcal{A}}"),
    ("Bc", "\\ensuremath{\\mathcal{B}}"),
    ("Cc", "\\ensuremath{\\mathcal{C}}"),
    ("Dc", "\\ensuremath{\\mathcal{D}}"),
    ("Ec", "\\ensuremath{\\mathcal{E}}"),
    ("Fc", "\\ensuremath{\\mathcal{F}}"),
    ("Gc", "\\ensuremath{\\mathcal{G}}"),
    ("Hc", "\\ensuremath{\\mathcal{H}}"),
    ("Ic", "\\ensuremath{\\mathcal{I}}"),
    ("Jc", "\\ensuremath{\\mathcal{J}}"),
    ("Kc", "\\ensuremath{\\mathcal{K}}"),
    ("Lc", "\\ensuremath{\\mathcal{L}}"),
    ("Mc", "\\ensuremath{\\mathcal{M}}"),
    ("Nc", "\\ensuremath{\\mathcal{N}}"),
    ("Oc", "\\ensuremath{\\mathcal{O}}"),
    ("Pc", "\\ensuremath{\\mathcal{P}}"),
    ("Qc", "\\ensuremath{\\mathcal{Q}}"),
    ("Rc", "\\ensuremath{\\mathcal{R}}"),
    ("Sc", "\\ensuremath{\\mathcal{S}}"),
    ("Tc", "\\ensuremath{\\mathcal{T}}"),
    ("Uc", "\\ensuremath{\\mathcal{U}}"),
    ("Vc", "\\ensuremath{\\mathcal{V}}"),
    ("Wc", "\\ensuremath{\\mathcal{W}}"),
    ("Xc", "\\ensuremath{\\mathcal{X}}"),
    ("Yc", "\\ensuremath{\\mathcal{Y}}"),
    ("Zc", "\\ensuremath{\\mathcal{Z}}"),

    ("c", "\\text{\\copyright}"),
    ("copyright", "\\text{\\copyright}"),
    ("ae", "\\text{\\ae}"),
    ("AE", "\\text{\\AE}"),
    ("oe", "\\text{\\oe}"),
    ("OE", "\\text{\\OE}"),

    ("par", "\\text{\\P}"),
    ("sec", "\\text{\\S}"),
    ("sect", "\\text{\\S}"),
    ("section", "\\text{\\S}"),

    ("aa", "\\text{\\aa}"),
    ("AA", "\\text{\\AA}"),
    ("ss", "\\text{\\ss}"),
    ("dag", "\\text{\\dag}"),
    ("ddag", "\\text{\\ddag}"),
    ("pounds", "\\text{\\pounds}"),

    ("bullet", "\\text{\\textbullet}"),
    ("backslash", "\\text{\\textbackslash}"),

    ("clubs", "\\ensuremath{\\clubsuit}"),
    ("hearts", "\\ensuremath{\\heartsuit}"),
    ("spades", "\\ensuremath{\\spadesuit}"),
    ("diamonds", "\\ensuremath{\\diamondsuit}"),

    ("space", "~"),
    ("nbsp", "~"),
    ("newline", "\\newline "),
    ("break", "\\\\ "),

    ("today", "\\text{\\today}"),
    ("TeX", "\\text{\\TeX}"),
    ("LaTeX", "\\text{\\LaTeX}"),
    ("LaTeXe", "\\text{\\LaTeXe}")]

knownCommands
 = ["newpage", "vfill", "hfill", "normalsize", "normalfont",
    "noindent", "tableofcontents", "appendix",

    "tiny", "scriptsize", "footnotesize", "small",
    "large", "Large", "LARGE", "huge", "Huge",

    "rmfamily", "sffamily", "ttfamily", "mdseries", "bfseries",
    "upshape", "itshape", "slshape", "scschape", "em"]

specialCommands
 = ["pagebreak" ~> "\\newpage",
    "italic" ~> "\\itshape",
    "bold" ~> "\\bfseries",
    "right" ~> "\\raggedleft",
    "left" ~> "\\raggedright",
    "center" ~> "\\centering",
    "endnotes" ~> "\\theendnotes",
    "bibliography" ~> Cmd (Just 0) (\o _ -> (o, bibliographyTeX o)),
    "figures" ~> "\\listoffigures",
    "label" ~> (\x -> "\\label{" ++ x ++ "}"),
    "reset" ~> (\o -> ifElse (oColumns o > 0)
                        (o { oColumns = 0 }, "\\end{multicols}}{")
                        (o, "}{")),

    "float-barrier" ~> "\\FloatBarrier",
    "pagenumbering" ~> (\x -> "\\pagenumbering{" ++ x ++ "}"),

    "endignore" ~> "",
    "endnoinclude" ~> "",
    "noinclude" ~> "",
    "pagestyle" ~> (\x -> "\\pagestyle{" ++ x ++ "}"),
    "thispagestyle" ~> (\x -> "\\thispagestyle{" ++ x ++ "}"),
    "lipsum" ~> (\x -> case x of { [] -> "\\lipsum"; (y:_) -> "\\lipsum[" ++ y ++ "]" }),

    "image-defaults" ~> (\o -> o { oImageWidth = Nothing,
                                   oImageHeight = Nothing,
                                   oImageScale = Nothing,
                                   oImageAngle = Nothing,
                                   oImagePage = Nothing,
                                   oImageTrim = Nothing }),
    "image-size" ~> (\o x y -> o { oImageWidth = Just x, oImageHeight = Just y }),
    "image-width" ~> (\o x -> o { oImageWidth = Just x }),
    "image-height" ~> (\o x -> o { oImageHeight = Just x }),
    "image-angle" ~> (\o x -> o { oImageAngle = Just x }),
    "image-scale" ~> (\o x -> o { oImageScale = Just x }),
    "image-page" ~> (\o x -> o { oImagePage = Just x }),
    "image-trim" ~> (\o a b c d -> o { oImageTrim = Just (a, b, c, d) }),
    "image" ~> Cmd (Just 1) C.image,

    -- an argument that is not a positive number is ignored (and reported
    -- by `warnings')
    "columns" ~> (\o x -> case readNat x of
        Just n | n >= 1 -> (o { oColumns = n },
                            when' (oColumns o > 0) "\\end{multicols}\n"
                         ++ "\\begin{multicols}{" ++ show n ++ "}\n")
        _ -> (o, "")),

    "endcolumns" ~> (\o -> ifElse (oColumns o > 0)
                        (o { oColumns = 0 }, "\\end{multicols}\n")
                        (o, "\\textcolor{orange}{endcolumns: Columns already ended.}")),

    "colbreak" ~> (\o -> when' (oColumns o > 0) "\\vfill\n\\columnbreak\n"),

    "figure" ~> (\o x -> (o { oFigure = True },
                          when' (oFigure o) "\\end{figure}\n"
                       ++ "\\begin{figure}"
                       ++ when' (x /= ["auto"])
                            (case x of { [] -> "[h!]"; (y:_) -> "[" ++ y ++ "]" })
                       ++ "\n\\centering")),

    "endfigure" ~> (\o -> ifElse (oFigure o)
                       (o { oFigure = False }, "\\end{figure}\n")
                       (o, "\\textcolor{orange}{endfigure: Figure already ended.}")),

    "caption" ~> (\o x -> when' (oFigure o)
                            ("\\caption{" ++ concat (intersperse " " x) ++ "}"))
   ]


-- | Whether a word is a command of the language (so a macro cannot have that
-- name).
isCommand :: String -> Bool
isCommand c = c `elem` knownCommands
    || c `elem` ["ignore", "image", "define", "enddefine"]
    || isJust (lookup c knownLengths)
    || isJust (lookup c specialCommands)

-- | Whether a name belongs to the language, and so cannot be the name of a
-- macro: for an inline macro (the flag is true) a symbol (@\\alpha@), for
-- any other macro a command.
isReserved :: Bool -> String -> Bool
isReserved True c = c `elem` knownSymbols || isJust (lookup c specialSymbols) || c `elem` ["cite", "nocite"]
isReserved False c = isCommand c

-- | The names of the files of @bibliography without the extension, for TeX
-- (nothing if there is a character in them that TeX would take for more
-- than a name).
bibliographyFiles :: String -> Maybe String
bibliographyFiles v
    | null names || not (all (all ok) names) = Nothing
    | otherwise = Just (intercalate "," (map strip names))
    where
        names = words (map (\c -> if c == ',' then ' ' else c) v)
        ok c = isAscii' c && (isAlphaNum' c || c `elem` "_-./")
        isAscii' c = c < '\128'
        isAlphaNum' c = c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9']
        strip n = if ".bib" `isSuffixOf` n then take (length n - 4) n else n

-- | The TeX for the command @bibliography: the style and the files that the
-- directives name.  (The list itself is made by BibTeX.)
bibliographyTeX :: Config -> String
bibliographyTeX o = case (oBibFile o >>= bibliographyFiles) of
    Nothing -> ""
    Just files -> "\\bibliographystyle{" ++ style ++ "}\n\\bibliography{" ++ files ++ "}\n"
    where
        style = case oBibStyle o of
            Just st | not (null st), all (\c -> c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` "-_") st -> st
            _ -> "unsrt"

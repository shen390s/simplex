{-# LANGUAGE Haskell2010 #-}

module Simplex.EscapeTeX (
        escapeTeX, escapeTeX', safeTeX, plainTeX
    ) where

import Simplex.Config
import Simplex.Util

import Data.List (intersperse)
import Data.Char

known w
    | w `elem` knownSymbols = Just ("\\ensuremath{\\" ++ w ++ "}")
    | otherwise             = lookup w specialSymbols


escapeTeX :: String -> String -> String

escapeTeX t xs
    | a /= "" = a ++ (if endsWord xs then keepShortcut (escapeTeX t) b else escapeTeX t b)
        where (a, b) = ensureText xs

escapeTeX t ('$':' ':xs) = '\\' : '$' : escapeTeX t xs
escapeTeX t ('$':xs) = let (m, ms) = break (== '$') xs
                       in '$' : (safeTeX m) ++ '$' : escapeTeX t (tail' ms)

escapeTeX t ('\\':' ':xs) = "\\textbackslash{}" ++ escapeTeX t xs

escapeTeX t ('\\':'^':'^':xs) = let (m, ms) = break (== '^') xs
                                    (n, ns) = break (== ' ') m
                                    url = n
                                in  "\\footnote{" ++ (
                                        if null ns then "\\url{" ++ url ++ "}"
                                                   else "\\href{" ++ url ++ "}{\\texttt{" ++ url ++ "} -- " ++ escapeTeX "}" ns
                                        ) ++ '}' : escapeTeX t (tail' ms)

escapeTeX t ('\\':'^':xs) = let (m, ms) = break (== '^') xs
                            in  "\\footnote{" ++ unverb (escapeTeX "}" m) ++ escapeTeX t (tail' ms)

escapeTeX t ('\\':'[':xs) = let (m, ms) = break (== ']') xs
                                (n, ns) = break (== ' ') m
                                url = n
                            in  (if null ns then "\\url{" ++ url ++ "}"
                                            else "\\href{" ++ url ++ "}{" ++ escapeTeX "}" ns)
                                ++ escapeTeX t (tail' ms)

escapeTeX t ('\\':'{':xs) = let (m, ms) = break (== '}') xs
                                (n, ns) = break (== ' ') m
                                url = n
                            in  (if null ns then "\\url{" ++ url ++ "}"
                                            else "\\href{" ++ url ++ "}{\\texttt{" ++ url ++ "} -- " ++ escapeTeX "}" ns)
                                ++ escapeTeX t (tail' ms)

-- a reference whose label is not closed (labels have no spaces) is printed literally
escapeTeX t ('\\':'<':xs) = let (m, ms) = break (`elem` "> \n") xs
                            in  case ms of
                                  ('>':ns) -> "\\ref{" ++ m ++ "}" ++ escapeTeX t ns
                                  _        -> "\\textbackslash{}\\textless{}" ++ escapeTeX t xs

escapeTeX t ('\\':'(':xs) = let (m, ms) = break (`elem` ") \n") xs
                            in  case ms of
                                  (')':ns) -> "\\pageref{" ++ m ++ "}" ++ escapeTeX t ns
                                  _        -> "\\textbackslash{}(" ++ escapeTeX t xs

escapeTeX t ('\\':x:xs)
    | x `elem` verbs = let (m, ms) = break (== x) xs
                       in "\\verb" ++ x : map noNewline m ++ x : escapeTeX t (tail' ms)
    where noNewline c = if c == '\n' then ' ' else c   -- \verb ends at a line end

-- a backslash before an inline marker prints the marker
escapeTeX t ('\\':x:xs)
    | x `elem` "*_$/\\" = literal x ++ escapeTeX t xs
    where literal c = case c of
              '_'  -> "\\_"
              '$'  -> "\\$"
              '\\' -> "\\textbackslash{}"
              _    -> [c]

escapeTeX t ('_':' ':xs) = '\\' : '_' : escapeTeX t xs
escapeTeX t ('_':xs) = let (m, ms) = break (== '_') xs
                       in "\\underline{" ++ unverb (escapeTeX "" m) ++ '}' : escapeTeX t (tail' ms)

escapeTeX t ('/':'/':' ':xs) = '/' : '/' : escapeTeX t xs
escapeTeX t ('/':'/':xs) = let (m, ms) = splitPair '/' xs
                       in "\\textsc{" ++ unverb (escapeTeX "" m) ++ '}' : escapeTeX t ms

escapeTeX t ('*':'*':' ':xs) = '*' : '*' : escapeTeX t xs
escapeTeX t ('*':'*':xs) = let (m, ms) = splitPair '*' xs
                       in "\\textbf{" ++ unverb (escapeTeX "" m) ++ '}' : escapeTeX t ms

escapeTeX t ('*':' ':xs) = '*' : escapeTeX t xs
escapeTeX t ('*':xs) = let (m, ms) = splitEmph xs
                       in "\\emph{" ++ unverb (escapeTeX "" m) ++ '}' : escapeTeX t ms

escapeTeX t (x:xs)
    | wordChar x, Just (lit, rest) <- protectedShortcut xs
    = escapeTeX "" [x] ++ lit ++ escapeTeX t rest

escapeTeX t _s@(x:xs)
    | x `elem` "{}%#&" = '\\' : x : escapeTeX t xs
    | x == '~' = "$\\sim$" ++ escapeTeX t xs
    | x == '|' = "\\textbar " ++ escapeTeX t xs
    | x == '^' = "\\^{}" ++ escapeTeX t xs
    | x == '\\' = "\\textbackslash " ++ escapeTeX t xs
    | x == '<' = "\\textless " ++ escapeTeX t xs
    | x == '>' = "\\textgreater " ++ escapeTeX t xs
    | x == '\n' = ' ' : escapeTeX t xs
    | otherwise = x : escapeTeX t xs
escapeTeX t [] = t

-- | Like 'ensureTeX', for running text.  The Latin letters ä ö ü Ä Ö Ü ø Ø å
-- Å æ Æ are left to the TeX engine there: the preamble sets up UTF-8 (and
-- T1 fonts) for pdflatex, and XeLaTeX and LuaLaTeX read Unicode directly, so
-- they come out like é and the other accented letters do.  In math they are
-- still converted, see 'safeTeX'.
ensureText :: String -> (String, String)
ensureText s@(c:_) | c `elem` "\228\246\252\196\214\220\248\216\229\197\230\198" = ("", s)
ensureText s = ensureTeX s

-- | \\verb is not allowed in the argument of another command; inside one,
-- the span is set with \\texttt instead.
unverb :: String -> String
unverb ('\\':'v':'e':'r':'b':d:r)
    | d `elem` verbs = let (m, rest) = break (== d) r
                       in "\\texttt{" ++ plainTeX m ++ "}" ++ unverb (drop 1 rest)
unverb (c:r) = c : unverb r
unverb []    = []

escapeTeX' :: String -> String -> String
escapeTeX' t = concat . (++ [t]) . intersperse "\\\\" . map (escapeTeX "") . lines


ensureTeX str = case str of

    ('\\':xs) -> let (w, ws) = break (not.isAlpha) xs
                      in maybe ("", xs) (\x -> (x, skipOneSpace ws)) (known w)

    ('≤':xs) -> ("\\ensuremath{\\leq}", xs)
    ('≥':xs) -> ("\\ensuremath{\\geq}", xs)

    ('.':'.':'.':xs) -> ("\\ensuremath{\\dots}", xs)

    ('(':'-':')':xs) -> ("\\ensuremath{\\ominus}", xs)
    ('(':'+':')':xs) -> ("\\ensuremath{\\oplus}", xs)
    ('(':'.':')':xs) -> ("\\ensuremath{\\odot}", xs)
    ('(':'x':')':xs) -> ("\\ensuremath{\\otimes}", xs)
    ('(':'/':')':xs) -> ("\\ensuremath{\\oslash}", xs)
    ('(':'*':')':xs) -> ("\\ensuremath{\\circledast}", xs)

    ('[':'-':']':xs) -> ("\\ensuremath{\\boxminus}", xs)
    ('[':'+':']':xs) -> ("\\ensuremath{\\boxplus}", xs)
    ('[':'.':']':xs) -> ("\\ensuremath{\\boxdot}", xs)
    ('[':'x':']':xs) -> ("\\ensuremath{\\boxtimes}", xs)

    ('|':'-':'>':xs) -> ("\\ensuremath{\\mapsto}", xs)
    ('|':'-':'-':'>':xs) -> ("\\ensuremath{\\longmapsto}", xs)
    ('|':'=':'>':xs) -> ("\\ensuremath{\\Mapsto}", xs)
    ('|':'=':'=':'>':xs) -> ("\\ensuremath{\\Longmapsto}", xs)

    ('<':'-':'|':xs) -> ("\\ensuremath{\\mapsfrom}", xs)
    ('<':'-':'-':'|':xs) -> ("\\ensuremath{\\longmapsfrom}", xs)
    ('<':'=':'|':xs) -> ("\\ensuremath{\\Mapsfrom}", xs)
    ('<':'=':'=':'|':xs) -> ("\\ensuremath{\\Longmapsfrom}", xs)

    ('_':'|':'_':xs) -> ("\\ensuremath{\\bot}", xs)
    ('|':'=':xs) -> ("\\ensuremath{\\models}", xs)

    ('<':'=':'>':xs) -> ("\\ensuremath{\\Leftrightarrow}", xs)
    ('<':'=':'=':'>':xs) -> ("\\ensuremath{\\Longleftrightarrow}", xs)
    ('=':'=':'>':xs) -> ("\\ensuremath{\\Longrightarrow}", xs)
    ('<':'=':'=':xs) -> ("\\ensuremath{\\Longleftarrow}", xs)
    ('=':'!':'>':xs) -> ("\\ensuremath{\\nRightarrow}", xs)
    ('<':'!':'=':xs) -> ("\\ensuremath{\\nLeftarrow}", xs)
    ('<':'!':'>':xs) -> ("\\ensuremath{\\nLeftrightarrow}", xs)
    ('-':'!':'>':xs) -> ("\\ensuremath{\\nrightarrow}", xs)
    ('<':'!':'-':xs) -> ("\\ensuremath{\\nleftarrow}", xs)
    ('=':'<':xs) -> ("\\ensuremath{\\leq}", xs)
    ('=':'>':xs) -> ("\\ensuremath{\\Rightarrow}", xs)
    ('>':'=':xs) -> ("\\ensuremath{\\geq}", xs)
    ('<':'=':xs) -> ("\\ensuremath{\\Leftarrow}", xs)

    ('>':'-':'>':xs) -> ("\\ensuremath{\\leftarrowtail}", xs)
    ('<':'-':'<':xs) -> ("\\ensuremath{\\rightarrowtail}", xs)
    ('~':'>':xs) -> ("\\ensuremath{\\leadsto}", xs)

    ('<':'-':'>':xs) -> ("\\ensuremath{\\leftrightarrow}", xs)
    ('<':'-':'-':'>':xs) -> ("\\ensuremath{\\longleftrightarrow}", xs)
    ('-':'-':'>':xs) -> ("\\ensuremath{\\longrightarrow}", xs)
    ('<':'-':'-':xs) -> ("\\ensuremath{\\longleftarrow}", xs)
    ('-':'>':xs) -> ("\\ensuremath{\\rightarrow}", xs)
    ('<':'-':xs) -> ("\\ensuremath{\\leftarrow}", xs)

    ('=':'=':'=':xs) -> ("\\ensuremath{\\equiv}", xs)
    ('!':'=':xs) -> ("\\ensuremath{\\neq}", xs)

    ('ä':xs) -> ("\\text{\\\"a}", xs)
    ('ö':xs) -> ("\\text{\\\"o}", xs)
    ('ü':xs) -> ("\\text{\\\"u}", xs)
    ('Ä':xs) -> ("\\text{\\\"A}", xs)
    ('Ö':xs) -> ("\\text{\\\"O}", xs)
    ('Ü':xs) -> ("\\text{\\\"U}", xs)
    ('ø':xs) -> ("\\text{\\o}", xs)
    ('Ø':xs) -> ("\\text{\\O}", xs)
    ('å':xs) -> ("\\text{\\aa}", xs)
    ('Å':xs) -> ("\\text{\\AA}", xs)
    ('æ':xs) -> ("\\text{\\ae}", xs)
    ('Æ':xs) -> ("\\text{\\AE}", xs)

    ('\913':xs) -> ("A", xs)
    ('\914':xs) -> ("B", xs)
    ('\915':xs) -> ("\\ensuremath{\\Gamma}", xs)
    ('\916':xs) -> ("\\ensuremath{\\Delta}", xs)
    ('\917':xs) -> ("E", xs)
    ('\918':xs) -> ("Z", xs)
    ('\919':xs) -> ("H", xs)
    ('\920':xs) -> ("\\ensuremath{\\Theta}", xs)
    ('\921':xs) -> ("I", xs)
    ('\922':xs) -> ("K", xs)
    ('\923':xs) -> ("\\ensuremath{\\Lambda}", xs)
    ('\924':xs) -> ("M", xs)
    ('\925':xs) -> ("N", xs)
    ('\926':xs) -> ("\\ensuremath{\\Xi}", xs)
    ('\927':xs) -> ("O", xs)
    ('\928':xs) -> ("\\ensuremath{\\Pi}", xs)
    ('\929':xs) -> ("P", xs)
-- 930 / 03A2 is reserved
    ('\931':xs) -> ("\\ensuremath{\\Sigma}", xs)
    ('\932':xs) -> ("T", xs)
    ('\933':xs) -> ("\\ensuremath{\\Upsilon}", xs)
    ('\934':xs) -> ("\\ensuremath{\\Phi}", xs)
    ('\935':xs) -> ("X", xs)
    ('\936':xs) -> ("\\ensuremath{\\Psi}", xs)
    ('\937':xs) -> ("\\ensuremath{\\Omega}", xs)

    ('\945':xs) -> ("\\ensuremath{\\alpha}", xs)
    ('\946':xs) -> ("\\ensuremath{\\beta}", xs)
    ('\947':xs) -> ("\\ensuremath{\\gamma}", xs)
    ('\948':xs) -> ("\\ensuremath{\\delta}", xs)
    ('\949':xs) -> ("\\ensuremath{\\epsilon}", xs)
    ('\950':xs) -> ("\\ensuremath{\\zeta}", xs)
    ('\951':xs) -> ("\\ensuremath{\\eta}", xs)
    ('\952':xs) -> ("\\ensuremath{\\theta}", xs)
    ('\953':xs) -> ("\\ensuremath{\\iota}", xs)
    ('\954':xs) -> ("\\ensuremath{\\kappa}", xs)
    ('\955':xs) -> ("\\ensuremath{\\lambda}", xs)
    ('\956':xs) -> ("\\ensuremath{\\mu}", xs)
    ('\957':xs) -> ("\\ensuremath{\\nu}", xs)
    ('\958':xs) -> ("\\ensuremath{\\xi}", xs)
    ('\959':xs) -> ("\\ensuremath{\\omicron}", xs)
    ('\960':xs) -> ("\\ensuremath{\\pi}", xs)
    ('\961':xs) -> ("\\ensuremath{\\rho}", xs)
    ('\963':xs) -> ("\\ensuremath{\\sigma}", xs)
    ('\964':xs) -> ("\\ensuremath{\\tau}", xs)
    ('\965':xs) -> ("\\ensuremath{\\upsilon}", xs)
    ('\966':xs) -> ("\\ensuremath{\\phi}", xs)
    ('\967':xs) -> ("\\ensuremath{\\chi}", xs)
    ('\968':xs) -> ("\\ensuremath{\\psi}", xs)
    ('\969':xs) -> ("\\ensuremath{\\omega}", xs)

    (c:xs) | Just w <- lookup c unicodeSymbols -> ("\\ensuremath{\\" ++ w ++ "}", xs)

    xs -> ("", xs)

-- | Unicode symbols that pdflatex has no glyph for, written as TeX symbols.
unicodeSymbols :: [(Char, String)]
unicodeSymbols =
    [ ('\8734', "infty"), ('\8800', "neq"), ('\8801', "equiv"), ('\8776', "approx")
    , ('\8592', "leftarrow"), ('\8594', "rightarrow"), ('\8596', "leftrightarrow")
    , ('\8656', "Leftarrow"), ('\8658', "Rightarrow"), ('\8660', "Leftrightarrow")
    , ('\8712', "in"), ('\8713', "notin"), ('\8834', "subset"), ('\8835', "supset")
    , ('\8838', "subseteq"), ('\8839', "supseteq"), ('\8745', "cap"), ('\8746', "cup")
    , ('\8743', "wedge"), ('\8744', "vee"), ('\172', "neg"), ('\8704', "forall")
    , ('\8707', "exists"), ('\8709', "emptyset"), ('\8706', "partial"), ('\8711', "nabla")
    , ('\8721', "sum"), ('\8719', "prod"), ('\8747', "int"), ('\8730', "surd")
    , ('\8804', "leq"), ('\8805', "geq"), ('\8810', "ll"), ('\8811', "gg")
    , ('\8226', "bullet"), ('\8728', "circ"), ('\8943', "cdots"), ('\8942', "vdots")
    , ('\8869', "bot"), ('\8868', "top"), ('\8741', "parallel"), ('\8764', "sim")
    ]



safeTeX s@(x:xs)
    | a /= "" = a ++ (if endsWord s then keepShortcut safeTeX b else safeTeX b)
    | wordChar x, Just (lit, rest) <- protectedShortcut xs = x : lit ++ safeTeX rest
    | otherwise = x : safeTeX xs
        where (a, b) = ensureTeX s
safeTeX [] = []

-- | Escapes text for TeX without interpreting any Simplex markup.  Used for
-- messages (unknown block names, errors of external tools) that have to
-- appear as they were written.
plainTeX :: String -> String
plainTeX = concatMap f
    where
        f c | c `elem` "{}%#&$_" = ['\\', c]
            | c == '~'  = "\\textasciitilde{}"
            | c == '^'  = "\\textasciicircum{}"
            | c == '\\' = "\\textbackslash{}"
            | c == '<'  = "\\textless{}"
            | c == '>'  = "\\textgreater{}"
            | c == '|'  = "\\textbar{}"
            | c == '\n' = " "
            | otherwise = [c]

-- | Splits text at the first pair of the given character, as in the @**@
-- that closes a bold span.  The pair is dropped.  Without a closing pair the
-- span runs to the end of the text, like an unclosed TeX group.
splitPair :: Char -> String -> (String, String)
splitPair c s = maybe (s, "") id (go s)
    where
        go (a:b:r) | a == c && b == c = Just ([], r)
        go (a:r) = fmap (\(x, y) -> (a : x, y)) (go r)
        go [] = Nothing

-- | Splits text at the single star that closes an emphasis.  A bold span
-- inside (a pair of double stars) is skipped over, so that it can be nested.
splitEmph :: String -> (String, String)
splitEmph = go
    where
        go ('*':'*':' ':r) = let (a, b) = go r in ("** " ++ a, b)
        go ('*':'*':r) = case splitPair2 r of
            Just (inner, rest) -> let (a, b) = go rest in ("**" ++ inner ++ "**" ++ a, b)
            Nothing            -> let (a, b) = go r in ("**" ++ a, b)
        go ('*':r) = ([], r)
        go (c:r)   = let (a, b) = go r in (c : a, b)
        go []      = ([], [])

        splitPair2 s = case splitPair '*' s of
            (m, r) | length m == length s -> Nothing
                   | otherwise            -> Just (m, r)

-- | Characters after which @(x)@ and @[x]@ are an ordinary argument (as in
-- @f(x)@) and not the circled-times symbol.
wordChar :: Char -> Bool
wordChar c = isAlphaNum c || c `elem` ")]}"

-- | The shortcuts made of brackets, which are easily mistaken for text.
protectedShortcut :: String -> Maybe (String, String)
protectedShortcut (a:b:c:rest)
    | [a, b, c] `elem` ["(-)", "(+)", "(.)", "(x)", "(/)", "(*)", "[-]", "[+]", "[.]", "[x]"]
    = Just ([a, b, c], rest)
protectedShortcut _ = Nothing

-- | Whether text that was just replaced by a symbol ended in a word, as in
-- the @\\alpha@ of @\\alpha(x)@.
endsWord :: String -> Bool
endsWord (c:_) = c == '\\' || isAlpha c
endsWord []    = False

-- | Continues with the rest of the text, writing a bracket shortcut at the
-- start of it literally.
keepShortcut :: (String -> String) -> String -> String
keepShortcut k b = case protectedShortcut b of
    Just (lit, rest) -> lit ++ k rest
    Nothing          -> k b



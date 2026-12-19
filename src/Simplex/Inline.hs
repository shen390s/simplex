{-# LANGUAGE Haskell2010 #-}

-- | The inline syntax of a text (emphasis, bold, math, links, references,
-- footnotes, verbatim spans and symbols) as a tree, and the tree as TeX.
--
-- Parsing never fails: a marker that is not closed runs to the end of the
-- text, like an unclosed group in TeX.  The tree records that, so that it
-- can be reported ('inlineProblems').
module Simplex.Inline (
        Inline(..), parseInline, renderInline, inlineProblems
    ) where

import Simplex.Symbols
import Simplex.Util
import Simplex.Config (verbs)

import Data.Maybe (fromMaybe)

-- | A piece of text.  The flag of a marker tells whether it was closed.
data Inline
    = Text String                          -- ^ plain text, escaped for TeX
    | Tex String                           -- ^ TeX as it is (a symbol)
    | Math String Bool                     -- ^ @$...$@, raw TeX math
    | Emph [Inline] Bool                   -- ^ @*...*@
    | Bold [Inline] Bool                   -- ^ @**...**@
    | SmallCaps [Inline] Bool              -- ^ @//...//@
    | Underline [Inline] Bool              -- ^ @_..._@
    | Verb Char String Bool                -- ^ @\\#...#@, @\\!...!@, @\\@...@@
    | Footnote [Inline] Bool               -- ^ @\\^...^@
    | FootnoteLink String (Maybe [Inline]) Bool -- ^ @\\^^url text^@
    | Link String (Maybe [Inline]) Bool    -- ^ @\\[url text]@
    | LinkCode String (Maybe [Inline]) Bool -- ^ @\\{url text}@
    | Ref String                           -- ^ @\\<label>@
    | PageRef String                       -- ^ @\\(label)@
    deriving (Eq, Show)

-- | Parses a text.
parseInline :: String -> [Inline]
parseInline [] = []

parseInline xs
    | a /= "" = Tex a : (if endsWord xs then keepShortcut' b else parseInline b)
        where (a, b) = ensureText xs

parseInline ('$':' ':xs) = Tex "\\$" : parseInline xs
parseInline ('$':xs) = let (m, ms) = break (== '$') xs
                       in Math m (closed ms) : parseInline (tail' ms)

parseInline ('\\':' ':xs) = Tex "\\textbackslash{}" : parseInline xs

parseInline ('\\':'^':'^':xs) =
    let (m, ms) = break (== '^') xs
        (url, ns) = break (== ' ') m
    in  FootnoteLink url (text ns) (closed ms) : parseInline (tail' ms)

parseInline ('\\':'^':xs) = let (m, ms) = break (== '^') xs
                            in  Footnote (parseInline m) (closed ms) : parseInline (tail' ms)

parseInline ('\\':'[':xs) =
    let (m, ms) = break (== ']') xs
        (url, ns) = break (== ' ') m
    in  Link url (text ns) (closed ms) : parseInline (tail' ms)

parseInline ('\\':'{':xs) =
    let (m, ms) = break (== '}') xs
        (url, ns) = break (== ' ') m
    in  LinkCode url (text ns) (closed ms) : parseInline (tail' ms)

-- a reference whose label is not closed (labels have no spaces) is printed literally
parseInline ('\\':'<':xs) = case break (`elem` "> \n") xs of
    (m, '>':ns) -> Ref m : parseInline ns
    _           -> Tex "\\textbackslash{}\\textless{}" : parseInline xs

parseInline ('\\':'(':xs) = case break (`elem` ") \n") xs of
    (m, ')':ns) -> PageRef m : parseInline ns
    _           -> Tex "\\textbackslash{}(" : parseInline xs

parseInline ('\\':x:xs)
    | x `elem` verbs = let (m, ms) = break (== x) xs
                       in Verb x m (closed ms) : parseInline (tail' ms)

-- a backslash before an inline marker prints the marker
parseInline ('\\':x:xs)
    | x `elem` "*_$/\\" = Tex (literal x) : parseInline xs
    where literal c = case c of
              '_'  -> "\\_"
              '$'  -> "\\$"
              '\\' -> "\\textbackslash{}"
              _    -> [c]

parseInline ('_':' ':xs) = Tex "\\_" : parseInline xs
parseInline ('_':xs) = let (m, ms) = break (== '_') xs
                       in Underline (parseInline m) (closed ms) : parseInline (tail' ms)

parseInline ('/':'/':' ':xs) = Tex "//" : parseInline xs
parseInline ('/':'/':xs) = let (m, ms) = splitPair '/' xs
                           in SmallCaps (parseInline m) (isJust' ms) : parseInline (fromMaybe "" ms)

parseInline ('*':'*':' ':xs) = Tex "**" : parseInline xs
parseInline ('*':'*':xs) = let (m, ms) = splitPair '*' xs
                           in Bold (parseInline m) (isJust' ms) : parseInline (fromMaybe "" ms)

parseInline ('*':' ':xs) = Tex "*" : parseInline xs
parseInline ('*':xs) = let (m, ms) = splitEmph xs
                       in Emph (parseInline m) (isJust' ms) : parseInline (fromMaybe "" ms)

parseInline (x:xs)
    | wordChar x, Just (lit, rest) <- protectedShortcut xs
    = Text [x] : Tex lit : parseInline rest

parseInline (x:xs) = Text [x] : parseInline xs

-- | Continues with the rest of the text, writing a bracket shortcut at the
-- start of it literally.
keepShortcut' :: String -> [Inline]
keepShortcut' b = case protectedShortcut b of
    Just (lit, rest) -> Tex lit : parseInline rest
    Nothing          -> parseInline b

-- | The text after a url, if there is any (it starts with a space).
text :: String -> Maybe [Inline]
text [] = Nothing
text ns = Just (parseInline ns)

closed :: String -> Bool
closed = not . null

isJust' :: Maybe a -> Bool
isJust' = maybe False (const True)

-- | Splits text at the first pair of the given character, as in the @**@
-- that closes a bold span.  The pair is dropped.  Without a closing pair the
-- span runs to the end of the text.
splitPair :: Char -> String -> (String, Maybe String)
splitPair c s = case go s of
    Just r  -> (fst r, Just (snd r))
    Nothing -> (s, Nothing)
    where
        go (a:b:r) | a == c && b == c = Just ([], r)
        go (a:r) = fmap (\(x, y) -> (a : x, y)) (go r)
        go [] = Nothing

-- | Splits text at the single star that closes an emphasis.  A bold span
-- inside (a pair of double stars) is skipped over, so that it can be nested.
splitEmph :: String -> (String, Maybe String)
splitEmph = go
    where
        go ('*':'*':' ':r) = let (a, b) = go r in ("** " ++ a, b)
        go ('*':'*':r) = case splitPair2 r of
            Just (inner, rest) -> let (a, b) = go rest in ("**" ++ inner ++ "**" ++ a, b)
            Nothing            -> let (a, b) = go r in ("**" ++ a, b)
        go ('*':r) = ([], Just r)
        go (c:r)   = let (a, b) = go r in (c : a, b)
        go []      = ([], Nothing)

        splitPair2 s = case splitPair '*' s of
            (m, Just r) -> Just (m, r)
            (_, Nothing) -> Nothing

-- | The tree as TeX.
renderInline :: [Inline] -> String
renderInline = render False

-- | @nested@: the text is the argument of another command, where @\\verb@ is
-- not allowed, so a verbatim span is set with @\\texttt@.
render :: Bool -> [Inline] -> String
render nested = concatMap node
    where
        node (Text s)    = concatMap char s
        node (Tex s)     = s
        node (Math m _)  = '$' : safeTeX m ++ "$"
        node (Emph is _) = "\\emph{" ++ render True is ++ "}"
        node (Bold is _) = "\\textbf{" ++ render True is ++ "}"
        node (SmallCaps is _) = "\\textsc{" ++ render True is ++ "}"
        node (Underline is _) = "\\underline{" ++ render True is ++ "}"
        node (Verb d m _)
            | nested    = "\\texttt{" ++ plainTeX m ++ "}"
            | otherwise = "\\verb" ++ d : map noNewline m ++ [d]   -- \verb ends at a line end
        node (Footnote is _) = "\\footnote{" ++ render True is ++ "}"
        node (FootnoteLink url Nothing _) = "\\footnote{\\url{" ++ url ++ "}}"
        node (FootnoteLink url (Just is) _)
            = "\\footnote{\\href{" ++ url ++ "}{\\texttt{" ++ url ++ "} -- " ++ render nested is ++ "}}"
        node (Link url Nothing _) = "\\url{" ++ url ++ "}"
        node (Link url (Just is) _) = "\\href{" ++ url ++ "}{" ++ render nested is ++ "}"
        node (LinkCode url Nothing _) = "\\url{" ++ url ++ "}"
        node (LinkCode url (Just is) _)
            = "\\href{" ++ url ++ "}{\\texttt{" ++ url ++ "} -- " ++ render nested is ++ "}"
        node (Ref l)     = "\\ref{" ++ l ++ "}"
        node (PageRef l) = "\\pageref{" ++ l ++ "}"

        noNewline c = if c == '\n' then ' ' else c

        char c
            | c `elem` "{}%#&" = ['\\', c]
            | c == '~'  = "$\\sim$"
            | c == '|'  = "\\textbar "
            | c == '^'  = "\\^{}"
            | c == '\\' = "\\textbackslash "
            | c == '<'  = "\\textless "
            | c == '>'  = "\\textgreater "
            | c == '\n' = " "
            | otherwise = [c]

-- | Problems in a text: markers that are not closed.  Each unclosed marker
-- runs to the end of the text.
inlineProblems :: [Inline] -> [String]
inlineProblems = concatMap node
    where
        node (Math _ False)         = [open "$" "is math"]
        node (Emph is c)            = unclosed c "*" "is emphasised" ++ inlineProblems is
        node (Bold is c)            = unclosed c "**" "is bold" ++ inlineProblems is
        node (SmallCaps is c)       = unclosed c "//" "is in small capitals" ++ inlineProblems is
        node (Underline is c)       = unclosed c "_" "is underlined" ++ inlineProblems is
        node (Verb d _ False)       = [open ['\\', d] "is verbatim"]
        node (Footnote is c)        = unclosed c "\\^" "is in the footnote" ++ inlineProblems is
        node (FootnoteLink _ t c)   = unclosed c "\\^^" "is in the footnote" ++ maybe [] inlineProblems t
        node (Link _ t c)           = unclosed c "\\[" "is in the link" ++ maybe [] inlineProblems t
        node (LinkCode _ t c)       = unclosed c "\\{" "is in the link" ++ maybe [] inlineProblems t
        node _                      = []

        unclosed True _ _  = []
        unclosed False m w = [open m w]
        open m w = "`" ++ m ++ "' is not closed; the rest of the text " ++ w

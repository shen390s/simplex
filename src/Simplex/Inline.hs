{-# LANGUAGE Haskell2010 #-}

-- | The inline syntax of a text (emphasis, bold, math, links, references,
-- footnotes, verbatim spans and symbols) as a tree.  The tree is written by a
-- backend (for TeX, see "Simplex.EscapeTeX").
--
-- Parsing never fails: a marker that is not closed runs to the end of the
-- text, like an unclosed group in TeX.  The tree records that, so that it
-- can be reported ('inlineProblems').
module Simplex.Inline (
        Inline(..), parseInline, inlineProblems, flatten, rewrite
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
    | NoteRef Int                          -- ^ the mark of an end note (made by a backend's driver)
    | NumRef String String String          -- ^ a reference: label, the number it stands for (may be empty), address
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

-- | All the nodes of a text, the ones inside markers too.
flatten :: [Inline] -> [Inline]
flatten = concatMap node
    where
        node n = n : case n of
            Emph is _          -> flatten is
            Bold is _          -> flatten is
            SmallCaps is _     -> flatten is
            Underline is _     -> flatten is
            Footnote is _      -> flatten is
            FootnoteLink _ t _ -> maybe [] flatten t
            Link _ t _         -> maybe [] flatten t
            LinkCode _ t _     -> maybe [] flatten t
            _                  -> []

-- | Applies a function to every node of a text, the children of a node
-- first (so the function sees the rewritten children).
rewrite :: (Inline -> Inline) -> [Inline] -> [Inline]
rewrite f = map (f . below)
    where
        below n = case n of
            Emph is c          -> Emph (rewrite f is) c
            Bold is c          -> Bold (rewrite f is) c
            SmallCaps is c     -> SmallCaps (rewrite f is) c
            Underline is c     -> Underline (rewrite f is) c
            Footnote is c      -> Footnote (rewrite f is) c
            FootnoteLink u t c -> FootnoteLink u (fmap (rewrite f) t) c
            Link u t c         -> Link u (fmap (rewrite f) t) c
            LinkCode u t c     -> LinkCode u (fmap (rewrite f) t) c
            _                  -> n

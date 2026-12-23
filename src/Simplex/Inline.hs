{-# LANGUAGE Haskell2010 #-}

-- | The inline syntax of a text (emphasis, bold, math, links, references,
-- footnotes, verbatim spans and symbols) as a tree.  The tree is written by a
-- backend (for TeX, see "Simplex.EscapeTeX").
--
-- Parsing never fails: a marker that is not closed runs to the end of the
-- text, like an unclosed group in TeX.  The tree records that, so that it
-- can be reported ('inlineProblems').
module Simplex.Inline (
        Inline(..), parseInline, inlineProblems, inlineProblemsAt, flatten, rewrite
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
    | Cite [String] (Maybe String) Bool    -- ^ @\\cite{key,key|note}@
    | NoCite [String] Bool                 -- ^ @\\nocite{key,key}@: the entries are listed, and not cited
    | CiteNum [(String, Maybe (Int, String))] (Maybe String)
                                           -- ^ a citation with the numbers of the entries and where they are (made by a backend's driver)
    | NoteRef Int                          -- ^ the mark of an end note (made by a backend's driver)
    | NumRef String String String          -- ^ a reference: label, the number it stands for (may be empty), address
    | At Int                               -- ^ where the next marker is, when it is not closed (offset in the text; no output)
    deriving (Eq, Show)

-- | Parses a text.
parseInline :: String -> [Inline]
parseInline = parseAt 0

-- | Parses a text that starts at the given offset of the text it was cut
-- from.  A marker that is not closed is preceded by an 'At' node, which says
-- where the marker is.  The offsets are worked out only when they are asked
-- for, so parsing for output does not pay for them.
parseAt :: Int -> String -> [Inline]
parseAt base str = go str
    where
        total = length str
        -- the offset of the place where the rest of the text @s@ starts
        off s = base + total - length s
        -- the 'At' node for an unclosed marker that starts at @s@
        mark s ok = if ok then [] else [At (off s)]
        -- the text that starts @n@ characters after the start of @s@
        sub s n = parseAt (off s + n)
        subMaybe _ _ [] = Nothing
        subMaybe s n ns = Just (sub s n ns)

        go [] = []

        go xs
            | a /= "" = Tex a : (if endsWord xs then keep b else go b)
            where (a, b) = ensureText xs

        go ('$':' ':xs) = Tex "\\$" : go xs
        go s@('$':xs) = let (m, ms) = break (== '$') xs
                        in  mark s (closed ms) ++ Math m (closed ms) : go (tail' ms)

        go ('\\':' ':xs) = Tex "\\textbackslash{}" : go xs

        go s@('\\':'n':'o':'c':'i':'t':'e':'{':xs) =
            let (m, ms) = break (== '}') xs
                keys = filter (not . null) (map trimBoth (splitCommas m))
            in  mark s (closed ms) ++ NoCite keys (closed ms) : go (tail' ms)

        go s@('\\':'c':'i':'t':'e':'{':xs) =
            let (m, ms) = break (== '}') xs
                (ks, note) = break (== '|') m
                keys = filter (not . null) (map trimBoth (splitCommas ks))
            in  mark s (closed ms) ++ Cite keys (if null note then Nothing else Just (trimBoth (drop 1 note))) (closed ms) : go (tail' ms)

        go s@('\\':'^':'^':xs) =
            let (m, ms) = break (== '^') xs
                (url, ns) = break (== ' ') m
            in  mark s (closed ms) ++ FootnoteLink url (subMaybe s (3 + length url) ns) (closed ms) : go (tail' ms)

        go s@('\\':'^':xs) =
            let (m, ms) = break (== '^') xs
            in  mark s (closed ms) ++ Footnote (sub s 2 m) (closed ms) : go (tail' ms)

        go s@('\\':'[':xs) =
            let (m, ms) = break (== ']') xs
                (url, ns) = break (== ' ') m
            in  mark s (closed ms) ++ Link url (subMaybe s (2 + length url) ns) (closed ms) : go (tail' ms)

        go s@('\\':'{':xs) =
            let (m, ms) = break (== '}') xs
                (url, ns) = break (== ' ') m
            in  mark s (closed ms) ++ LinkCode url (subMaybe s (2 + length url) ns) (closed ms) : go (tail' ms)

        -- a reference whose label is not closed (labels have no spaces) is printed literally
        go ('\\':'<':xs) = case break (`elem` "> \n") xs of
            (m, '>':ns) -> Ref m : go ns
            _           -> Tex "\\textbackslash{}\\textless{}" : go xs

        go ('\\':'(':xs) = case break (`elem` ") \n") xs of
            (m, ')':ns) -> PageRef m : go ns
            _           -> Tex "\\textbackslash{}(" : go xs

        -- the references of TeX: @\\ref{label}@ is @\\<label>@, and @\\eqref{label}@
        -- is the same in parentheses (a label of a formula has its tag as number)
        go ('\\':'r':'e':'f':'{':xs)
            | (m, '}':ns) <- break (`elem` "} \n") xs, not (null m) = Ref m : go ns
        go ('\\':'e':'q':'r':'e':'f':'{':xs)
            | (m, '}':ns) <- break (`elem` "} \n") xs, not (null m) = Text "(" : Ref m : Text ")" : go ns

        go s@('\\':x:xs)
            | x `elem` verbs = let (m, ms) = break (== x) xs
                               in  mark s (closed ms) ++ Verb x m (closed ms) : go (tail' ms)

        -- a backslash before an inline marker prints the marker
        go ('\\':x:xs)
            | x `elem` "*_$/\\" = Tex (literal x) : go xs
            where literal c = case c of
                      '_'  -> "\\_"
                      '$'  -> "\\$"
                      '\\' -> "\\textbackslash{}"
                      _    -> [c]

        go ('_':' ':xs) = Tex "\\_" : go xs
        go s@('_':xs) = let (m, ms) = break (== '_') xs
                        in  mark s (closed ms) ++ Underline (sub s 1 m) (closed ms) : go (tail' ms)

        go ('/':'/':' ':xs) = Tex "//" : go xs
        go s@('/':'/':xs) = let (m, ms) = splitPair '/' xs
                            in  mark s (isJust' ms) ++ SmallCaps (sub s 2 m) (isJust' ms) : go (fromMaybe "" ms)

        go ('*':'*':' ':xs) = Tex "**" : go xs
        go s@('*':'*':xs) = let (m, ms) = splitPair '*' xs
                            in  mark s (isJust' ms) ++ Bold (sub s 2 m) (isJust' ms) : go (fromMaybe "" ms)

        go ('*':' ':xs) = Tex "*" : go xs
        go s@('*':xs) = let (m, ms) = splitEmph xs
                        in  mark s (isJust' ms) ++ Emph (sub s 1 m) (isJust' ms) : go (fromMaybe "" ms)

        go (x:xs)
            | wordChar x, Just (lit, rest) <- protectedShortcut xs
            = Text [x] : Tex lit : go rest

        go (x:xs) = Text [x] : go xs

        -- continues with the rest of the text, writing a bracket shortcut at
        -- the start of it literally
        keep b = case protectedShortcut b of
            Just (lit, rest) -> Tex lit : go rest
            Nothing          -> go b

-- | A text split at the commas.
splitCommas :: String -> [String]
splitCommas s = case break (== ',') s of
    (a, ',' : r) -> a : splitCommas r
    (a, _)       -> [a]

trimBoth :: String -> String
trimBoth = f . f where f = reverse . dropWhile (`elem` " \t\n")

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
inlineProblems = map snd . inlineProblemsAt

-- | Like 'inlineProblems', with the offset in the text of each marker.
inlineProblemsAt :: [Inline] -> [(Int, String)]
inlineProblemsAt = go 0
    where
        go _ [] = []
        go _ (At k : xs) = go k xs
        go k (n : xs) = [ (k, m) | m <- own n ] ++ concatMap (go 0) (kids n) ++ go 0 xs

        own n = case n of
            Math _ False         -> [open "$" "is math"]
            Emph _ c             -> unclosed c "*" "is emphasised"
            Bold _ c             -> unclosed c "**" "is bold"
            SmallCaps _ c        -> unclosed c "//" "is in small capitals"
            Underline _ c        -> unclosed c "_" "is underlined"
            Verb d _ False       -> [open ['\\', d] "is verbatim"]
            Footnote _ c         -> unclosed c "\\^" "is in the footnote"
            FootnoteLink _ _ c   -> unclosed c "\\^^" "is in the footnote"
            Link _ _ c           -> unclosed c "\\[" "is in the link"
            Cite ks _ c          -> unclosed c "\\cite{" "is in the citation" ++ [ "\\cite{} needs a key" | null ks ]
            NoCite ks c          -> unclosed c "\\nocite{" "is in the citation" ++ [ "\\nocite{} needs a key" | null ks ]
            LinkCode _ _ c       -> unclosed c "\\{" "is in the link"
            _                    -> []

        kids n = case n of
            Emph is _            -> [is]
            Bold is _            -> [is]
            SmallCaps is _       -> [is]
            Underline is _       -> [is]
            Footnote is _        -> [is]
            FootnoteLink _ t _   -> maybe [] (: []) t
            Link _ t _           -> maybe [] (: []) t
            LinkCode _ t _       -> maybe [] (: []) t
            _                    -> []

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

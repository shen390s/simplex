{-# LANGUAGE Haskell2010 #-}

-- | Text with inline markup, as TeX.  The markup is parsed into a tree
-- ("Simplex.Inline") and the tree is written out.
module Simplex.EscapeTeX (
        escapeTeX, escapeTeX', renderInline, safeTeX, plainTeX
    ) where

import Simplex.Bib (validKey)
import Simplex.Inline
import Simplex.Symbols

import Data.Char (isSpace)
import Data.List (intersperse)

-- | A reference is tied to the word before it, so that a line cannot end
-- between them (@Section~\\ref{...}@): the space (or the end of line) before a
-- reference becomes a tie, when there is something before it to tie to.
tieRefs :: [Inline] -> [Inline]
tieRefs = go False
    where
        go _ [] = []
        go seen (Text s : r@(n : _))
            | isRef n, (before, ws) <- spanEnd isSpace s, not (null ws)
            , seen || not (null before) = Text before : Tex "~" : go True r
        go _ (n : r) = n : go True r
        isRef n = case n of { Ref _ -> True; PageRef _ -> True; _ -> False }
        -- the text without its trailing white space, and that white space
        spanEnd p s = let (ws, restRev) = span p (reverse s) in (reverse restRev, reverse ws)

-- | The tree as TeX.
renderInline :: [Inline] -> String
renderInline = render False

-- | @nested@: the text is the argument of another command, where @\\verb@ is
-- not allowed, so a verbatim span is set with @\\texttt@.
render :: Bool -> [Inline] -> String
render nested = concatMap node . tieRefs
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
        node (NumRef l _ _) = "\\ref{" ++ l ++ "}"
        node (NoteRef _) = ""
        node (Cite ks note _) = citeTeX nested ks note
        node (NoCite ks _) = case filter (\k -> k == "*" || validKey k) ks of
            []   -> ""
            good -> "\\nocite{" ++ concat (intersperse "," good) ++ "}"
        node (CiteNum items note) = citeTeX nested (map fst items) note
        node (At _) = ""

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

-- | @\\cite@ with the keys that TeX can take (a key with a character that
-- would end the argument is left out), and the note.
citeTeX :: Bool -> [String] -> Maybe String -> String
citeTeX nested ks note = case filter validKey ks of
    []   -> ""
    good -> "\\cite" ++ maybe "" (\n -> "[{" ++ render nested (parseInline n) ++ "}]") note
            ++ "{" ++ concat (intersperse "," good) ++ "}"

-- | The TeX for a text, followed by the given text.
escapeTeX :: String -> String -> String
escapeTeX t xs = renderInline (parseInline xs) ++ t

escapeTeX' :: String -> String -> String
escapeTeX' t = concat . (++ [t]) . intersperse "\\\\" . map (escapeTeX "") . lines

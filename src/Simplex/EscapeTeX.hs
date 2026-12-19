{-# LANGUAGE Haskell2010 #-}

-- | Text with inline markup, as TeX.  The markup is parsed into a tree
-- ("Simplex.Inline") and the tree is written out.
module Simplex.EscapeTeX (
        escapeTeX, escapeTeX', safeTeX, plainTeX
    ) where

import Simplex.Inline
import Simplex.Symbols

import Data.List (intersperse)

-- | The TeX for a text, followed by the given text.
escapeTeX :: String -> String -> String
escapeTeX t xs = renderInline (parseInline xs) ++ t

escapeTeX' :: String -> String -> String
escapeTeX' t = concat . (++ [t]) . intersperse "\\\\" . map (escapeTeX "") . lines

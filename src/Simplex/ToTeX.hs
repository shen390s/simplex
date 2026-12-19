{-# LANGUAGE Haskell2010 #-}

module Simplex.ToTeX (toTeX, docProps, warnings, directiveProblems, listingBlocks, verbatimNames) where

import Simplex.Parser
import Simplex.Config
import Simplex.Util
import Simplex.Inline (inlineProblems, parseInline)
import Simplex.Commands (Cmd (..))
import Simplex.Specials (Renderer (..), renderers)
import Simplex.Backend (renderDocument)
import Simplex.Backend.LaTeX

import Data.Char (isAlpha)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Maybe

import Prelude hiding (lex)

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

-- | The document as LaTeX.
toTeX :: Config -> Document -> String
toTeX = renderDocument latexBackend

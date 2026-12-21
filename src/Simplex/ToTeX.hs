{-# LANGUAGE Haskell2010 #-}

module Simplex.ToTeX (toTeX, docProps, warnings, warningsAt, warningsAtKnowing, citationProblems, directiveProblems, listingBlocks, verbatimNames) where

import Simplex.Parser
import Simplex.Config
import Simplex.Util
import Simplex.Inline (inlineProblemsAt, parseInline)
import Simplex.Table (mkAsciiTable, specColumns)
import Simplex.Commands (Cmd (..))
import Simplex.Specials (Renderer (..), renderers)
import Simplex.Backend (renderDocument, blockCites)
import Simplex.Bib (BibEntry (..), findEntry, validKey)
import Simplex.Backend.LaTeX

import Data.Char (isAlpha, isSpace)
import Data.List (elemIndex, sortBy)
import Data.Ord (comparing)
import Data.Maybe

import Prelude hiding (lex)

docProps _doc@(Document _blocks props) = props

-- | Problems found in the document, each with the index of the block it is
-- about.  They are shown on stderr.  Nothing here stops a build: like TeX,
-- Simplex goes on and makes the best of it.
warnings :: Document -> [(Int, String)]
warnings doc = [ (i, m) | (i, _, m) <- warningsAt doc ]

-- | Like 'warnings', and also tells how many lines after the start of the
-- block the problem is (when that is known: for a problem in a text of one
-- piece, like a paragraph or a heading).
warningsAt :: Document -> [(Int, Int, String)]
warningsAt = warningsAtKnowing []

-- | Like 'warningsAt', for a document that may use more names of blocks
-- (those of the commands of the user).
warningsAtKnowing :: [String] -> Document -> [(Int, Int, String)]
warningsAtKnowing known (Document blocks _) = [ (i, l, m) | (i, b) <- zip [0 ..] blocks, (l, m) <- f b ]
                                 ++ [ (i, 0, m) | (i, m) <- groups ]
    where
        plain = map ((,) 0)

        f (BAny "%" _) = []
        f (BAny t s)
            | t `elem` ["=>", "=!>", "<=", "<!=", "<=>", "<!>"] = textProblems [s]   -- arrow paragraphs
            | otherwise = plain ["unknown block: " ++ t]
        -- problems shown in the document: a missing or cyclic include, a
        -- failed diagram tool
        f (BVerbatim "error" msg) = plain [takeWhile (/= '\n') msg]
        f (BVerbatim "table" l) = tableProblems (mkAsciiTable l)
        f (BVerbatim name _)
            | name `notElem` (verbatimNames ++ known)
            = plain ["unknown block `." ++ name ++ "' is shown as plain verbatim text"
                     ++ suggest "." (verbatimNames ++ known) name]
        f (BCommand c args) = plain (commandProblems c args)
        f (BTable t) = tableProblems t
        f blk = [ (0, "empty heading") | s <- headingText blk, all isSpace s ] ++ blockProblems blk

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

-- | The text of a heading.
headingText :: Block -> [String]
headingText b = case b of
    BSection s       -> [s]
    BSubsection s    -> [s]
    BSubsubsection s -> [s]
    BChapter s       -> [s]
    BPart s          -> [s]
    _                -> []

-- | The problems with the inline markup of a block.  A block of one text
-- (a paragraph, a heading, a definition) tells the line of the problem; a
-- block of several (a list, a description) says which item.
blockProblems :: Block -> [(Int, String)]
blockProblems b = case b of
    BParagraph s     -> textProblems [s]
    BSection s       -> textProblems [s]
    BSubsection s    -> textProblems [s]
    BSubsubsection s -> textProblems [s]
    BChapter s       -> textProblems [s]
    BPart s          -> textProblems [s]
    -- the text of a definition starts on the line where its term ends
    BDefine w s      -> group [w, s]
    BRemark w s      -> group [w, s]
    BAdvise l        -> items [ [t] | t <- l ]
    BItems is        -> items [ [t] | t <- listTexts is ]
    BDescription l   -> items [ [a, c] | (a, c) <- l ]
    BDescribeItems l -> items [ [a, c] | (a, c) <- l ]
    _                -> []
    where
        -- texts that follow each other: each starts on the line where the one
        -- before ends
        group []         = []
        group (t : rest) = textProblems [t] ++ [ (l + newlines t, m) | (l, m) <- group rest ]
        -- the items of a list: a list of one item is exact, in a longer one
        -- the items are named
        items [g] = group g
        items gs  = [ (0, "item " ++ show n ++ ": " ++ m)
                    | (n, g) <- zip [1 :: Int ..] gs, (_, m) <- group g ]
        listTexts (Item x)    = [x]
        listTexts (Items _ l) = concatMap listTexts l

newlines :: String -> Int
newlines = length . filter (== '\n')

-- | The problems with the markup of a text, with the line of each, counted
-- from the first line of the text.
textProblems :: [String] -> [(Int, String)]
textProblems ts = [ (newlines (take k t), m) | t <- ts, (k, m) <- inlineProblemsAt (parseInline t) ]

-- | The problems with a table: options of cells that are not known, a column
-- specification that describes fewer columns than a row has cells, and
-- unclosed markers in the texts of the cells and the captions.  (A row with
-- fewer cells than the others is fine: the rest of it is left empty.)
tableProblems :: Table -> [(Int, String)]
tableProblems (opt, rows) =
       [ (0, m) | m <- tableIssues opt ]
    ++ [ (0, "the column specification `" ++ tableDef opt ++ "' describes " ++ show (specColumns (tableDef opt))
             ++ " columns, but a row has " ++ show width ++ " cells; the others are left-aligned")
       | not (null (tableDef opt)), specColumns (tableDef opt) < width ]
    ++ [ (0, "caption: " ++ m) | c <- maybeToList (tableCaptionTop opt) ++ maybeToList (tableCaptionBottom opt)
                               , (_, m) <- textProblems [c] ]
    ++ [ (0, "row " ++ show r ++ ", cell " ++ show c ++ ": " ++ m)
       | (r, cs) <- zip [1 :: Int ..] cellRows
       , (c, (Cell _ _ _ _ _ _ typ, t)) <- zip [1 :: Int ..] cs
       , typ `notElem` [Verb, Math]
       , (_, m) <- textProblems [t] ]
    where
        cellRows = [ cs | (_, cs) <- rows, not (null cs) ]
        width    = maximum (0 : map length cellRows)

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

-- | "; did you mean `.python'?" for a name that is close to one of the names.
suggest :: String -> [String] -> String -> String
suggest prefix names name =
    case sortBy (comparing fst) [ (d, n) | n <- names, all isAlpha n
                                         , let d = editDistance name n, d <= 2 ] of
        ((_, n) : _) -> "; did you mean `" ++ prefix ++ n ++ "'?"
        []           -> ""

-- | The number of single-character changes that turn one string into the other.
editDistance :: String -> String -> Int
editDistance s t = last (foldl row [0 .. length s] t)
    where
        row prev@(p : ps) c = scanl step (p + 1) (zip3 s prev ps)
            where step left (sc, diag, up) = minimum [up + 1, left + 1, diag + fromEnum (sc /= c)]
        row [] _ = []

-- | Problems with the citations of a document: a key that no entry of the
-- bibliography has (the entries are those of the files that @bibliography
-- names) or that BibTeX cannot use, citations without the directive, and
-- without the command that makes the list.
citationProblems :: [BibEntry] -> Document -> [(Int, Int, String)]
citationProblems entries (Document blocks props)
    | null cites && null listAt = []
    | otherwise = noFile ++ noList ++ unusable ++ unknown ++ noDirective
    where
        cites = [ (i, k) | (i, b) <- zip [0 :: Int ..] blocks, (_, k) <- blockCites b ]
        uses = [ (i, no, k) | (i, b) <- zip [0 :: Int ..] blocks, (no, k) <- blockCites b ]
        listAt = [ i | (i, BCommand "bibliography" _) <- zip [0 :: Int ..] blocks ]
        hasFile = isJust (lookup "bibliography" props)
        noFile = [ (i, 0, "citations need the directive @bibliography (the file with the entries)")
                 | not hasFile, (i, _) <- take 1 cites ]
        noList = [ (i, 0, "the document cites, but has no `bibliography' command: the references are not listed")
                 | null listAt, (i, _) <- take 1 cites ]
        noDirective = [ (i, 0, "`bibliography' needs the directive @bibliography (the file with the entries)")
                      | not hasFile, i <- take 1 listAt ]
        unusable = [ (i, 0, if k == "*" then "`*' can only be used by \\nocite" else
                                "`" ++ k ++ "' cannot be a key of a citation (letters, digits and _-:./+)")
                   | (i, no, k) <- uses, not (validKey k), not (no && k == "*") ]
                   -- (a key that is only listed may be `*')
        unknown = [ (i, 0, "no entry `" ++ k ++ "' in the bibliography")
                  | hasFile, (i, _, k) <- uses, validKey k, isNothing (findEntry k entries) ]
                  ++ [ (i, 0, m)
                     | hasFile, (i, _, k) <- uses, validKey k, Just e <- [findEntry k entries]
                     , Just p <- [lookup "crossref" (beFields e)], m <- crossref k e (trimKey p) ]
        trimKey = unwords . words
        -- BibTeX finds the entry of a crossref only when it is after the entry in the file
        crossref k e p = case findEntry p entries of
            Nothing -> [ "the entry `" ++ k ++ "' has the crossref `" ++ p ++ "', which the bibliography does not have" ]
            Just pe | before pe e -> [ "the entry `" ++ k ++ "' has the crossref `" ++ p
                                       ++ "', which is before it in the file (BibTeX needs it after)" ]
                    | otherwise   -> []
        before a b = case (elemIndex a entries, elemIndex b entries) of
            (Just x, Just y) -> x < y
            _                -> False

-- | Problems with the directives of a document (see 'directivesOf'): a value
-- that is not usable, and a directive that is given again.  Each one comes
-- with the position it is about.
directiveProblems :: [(String, String, Pos)] -> [(Pos, String)]
directiveProblems ds = invalid ++ missing ++ unknown ++ again
    where
        invalid = [ (p, "invalid value for @" ++ n ++ ": " ++ show v ++ " (ignored)")
                  | (n, v, p) <- ds, not (all isSpace v), not (maybe True ($ v) (lookup n directiveRules)) ]
        missing = [ (p, "@" ++ n ++ " needs a value")
                  | (n, v, p) <- ds, n `elem` directiveRequired, all isSpace v ]
        unknown = [ (p, "unknown directive @" ++ n ++ suggest "@" (directiveFlags ++ directiveValues) n)
                  | (n, _, p) <- ds, n `notElem` directiveFlags, n `notElem` directiveValues ]
        again = [ (p, "@" ++ n ++ " was already given at " ++ showPos q ++ "; the last one is used")
                | (i, (n, _, p)) <- zip [0 :: Int ..] ds
                , (_, _, q) : _ <- [ [ d | d@(n', _, _) <- take i ds, n' == n ] ] ]

-- | The document as LaTeX.
toTeX :: Config -> Document -> String
toTeX = renderDocument latexBackend

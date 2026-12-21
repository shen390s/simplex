{-# LANGUAGE Haskell2010 #-}

module Simplex.Parser (
        lex, parse, lexLocated, parseLocated, Pos(..), Located, showPos, directivesOf,
        Token(..), Block(..), Document (Document),
        Table, Cell(..), CellType(..), RowType(..),
        Items(..), ItemType(..), TableOpt(..),
        loadIncludes, loadIncludesFrom, loadIncludesRaw, expandMacros, collectMacros, expandMacrosWith, MacroEnv (..), Macro, loadHashbangs, newTableOpt
    ) where

import Simplex.Util

import Data.List (intercalate, intersperse, elemIndex)
import Data.Char (isAlpha, isAscii, isDigit, isLower, isSpace, isUpper)
import Data.Maybe

import Control.Exception
import System.Directory (canonicalizePath)

import Prelude hiding (lex)

data Block =
          BAny String String
        | BParagraph String
        | BSection String
        | BSubsection String
        | BSubsubsection String
        | BChapter String
        | BPart String
        | BDefine String String
        | BRemark String String
        | BVerbatim String String
        | BImport String String
        | BAdvise [String]
        | BItems Items
        | BDescription [(String, String)]
        | BDescribeItems [(String, String)]
        | BLine
        | BTable Table
        | BCommand String [String]
    deriving (Eq, Show)

data TableOpt = TableOpt {
    tableDef :: String,
    tableX :: Bool,
    tableCaptionTop :: Maybe String,
    tableCaptionBottom :: Maybe String,
    -- | problems with the options of the cells (see 'cellIssues')
    tableIssues :: [String]
} deriving (Eq, Show)

newTableOpt = TableOpt {
    tableDef = "",
    tableX = False,
    tableCaptionTop = Nothing,
    tableCaptionBottom = Nothing,
    tableIssues = []
}

type Table = (TableOpt, [(RowType, [(Cell, String)])])

data ItemType = Enumerate | Itemize
    deriving (Eq, Show)

data Items = Item String | Items ItemType [Items]
    deriving (Eq, Show)

data Cell = Cell (Maybe String) (Maybe Char) Int Int Bool Bool CellType
    deriving (Eq, Show)

data CellType = Default | Math | Verb | Head
    deriving (Eq, Show)

data RowType = NoBorder | SingleBorder | DoubleBorder
    deriving (Eq, Show)

data Document = Document [Block] [(String, String)]
    deriving (Eq, Show)

data Token = TControl String | TBlock String | TCommand String [String]
    deriving (Eq, Show)

isBlock (TBlock _) = True
isBlock _ = False

convertAlias :: String -> String
convertAlias s =
  case s of
    ".chapter" -> "!!"
    ".part" -> "!!!"
    ".section" -> "="
    ".subsection" -> "=="
    ".subsubsection" -> "==="
    _ -> s

parse :: [Token] -> Document
parse = fst . parseLocated . map (\t -> (Pos "" 0, t))

-- | Like 'parse', and also tells where each block starts: the position list
-- has one entry per block of the document.
parseLocated :: [Located] -> (Document, [Pos])
parseLocated located = (Document (map snd blocks) props, map fst blocks)
    where
        PDoc reversed props = parse' (PDoc [] []) located
        blocks = reverse reversed

-- | The parser state: the blocks so far (latest first, each with the
-- position where it began) and the directives.
data PDoc = PDoc [(Pos, Block)] [(String, String)]

-- | Blocks made of one control symbol and one block of text, by control
-- symbol.  Anything else with a text block is an unknown block ('BAny').
simpleBlocks :: [(String, String -> Block)]
simpleBlocks =
    [ (".",   BParagraph)
    , ("=",   BSection)
    , ("==",  BSubsection)
    , ("===", BSubsubsection)
    , ("!!",  BChapter)
    , ("!!!", BPart)
    , (":=",  mkDefine)
    , (":-",  mkRemark)
    ]

-- | Blocks made of a run of the same control symbol (consecutive items).
runBlocks :: [(String, [String] -> Block)]
runBlocks =
    [ (":",  BDescription . map parseItem)
    , ("::", BDescribeItems . map parseItem)
    , ("->", BAdvise)
    ]

parse' :: PDoc -> [Located] -> PDoc

parse' (PDoc blocks prop) ((_, TControl ('@':cs)) : (_, TBlock b) : xs)
    = parse' (PDoc blocks ((cs, b):prop)) xs

parse' doc ((p, TCommand cmd args) : xs)
    = upd doc p xs $ BCommand cmd args

parse' doc ((p, TControl ('.':cs@(_:_))) : xs)
    =   let (b, bs) = break (not . isBlock . snd) xs
            concat' = concat . intersperse "\n\n"
        in  upd doc p bs $ BVerbatim cs $ concat' [x | (_, TBlock x) <- b]

parse' doc s@((p, TControl ('>':_)) : _)
    =   let (t, r) = parseTable s in upd doc p r $ BTable t

-- a line of four dashes is a horizontal rule
parse' doc ((p, TControl "----") : (_, TBlock b) : xs)
    | all isSpace b = upd doc p xs BLine

-- a list item marker (*, **, +, ++, -, ...) starts a list
parse' doc s@((p, TControl c) : (_, TBlock _) : _)
    | isJust (listMarker c)
    = let (l, r) = parseItems s in upd doc p r $ BItems l

parse' doc s@((p, TControl c) : (_, TBlock b) : xs)
    | Just mk <- lookup c simpleBlocks = upd doc p xs (mk b)
    | Just mk <- lookup c runBlocks
    = let (bs, r) = takeRun c s in upd doc p r (mk bs)
    | otherwise = upd doc p xs $ BAny c b

parse' doc ((p, TBlock b) : xs)
    = upd doc p xs $ BParagraph b

-- a control token without a following block
parse' doc ((p, TControl c) : xs)
    = upd doc p xs $ BAny c ""

parse' doc []
    = doc

-- | The texts of a run of blocks that start with the same control symbol,
-- and the tokens after the run.
takeRun :: String -> [Located] -> ([String], [Located])
takeRun c ((_, TControl c') : (_, TBlock b) : xs)
    | c == c' = let (l, r) = takeRun c xs in (b : l, r)
takeRun _ xs = ([], xs)

mkDefine :: String -> Block
mkDefine xs
  = let (w, rs) = splitHead xs
    in  BDefine w rs

mkRemark :: String -> Block
mkRemark xs
  = let (w, rs) = splitHead xs
    in  BRemark w rs


splitHead [] = ("", "")
splitHead (':':xs) = ("", xs)
splitHead ('\\':':':xs) = (':':x', xs')
    where (x', xs') = splitHead xs
splitHead (x:xs) = (x:x', xs')
    where (x', xs') = splitHead xs


upd :: PDoc -> Pos -> [Located] -> Block -> PDoc
upd (PDoc blocks prop) p xs block = parse' (PDoc ((p, block):blocks) prop) xs

-- | A line of four dashes and nothing else is a horizontal rule, not an item.
isRule :: String -> String -> Bool
isRule c b = c == "----" && all isSpace b

-- | A list item marker: one or more of the same character, @*@, @+@ or @-@.
-- The number of characters is the nesting depth.  @-@ is numbered, like @+@.
listMarker :: String -> Maybe (ItemType, Int)
listMarker c@(x:_)
    | all (== x) c = case x of
        '*' -> Just (Itemize, length c)
        '+' -> Just (Enumerate, length c)
        '-' -> Just (Enumerate, length c)
        _   -> Nothing
listMarker _ = Nothing

-- | Parses a run of list items into a nested list.  A marker may go at most
-- one level deeper than the item before it (deeper jumps are clamped, so no
-- empty list is made).  A different kind of item at the first level ends the
-- list; at a deeper level it starts a new list of that kind.
parseItems :: [Located] -> (Items, [Located])
parseItems = go []
    where
        -- the open lists, innermost first, with their items in reverse
        go stack toks@((_, TControl c) : (_, TBlock b) : rest)
            | Just (t, d) <- listMarker c, not (isRule c b) = item stack toks t d b rest
        go stack toks = (finish stack, toks)

        item [] _ t _ b rest = go [(t, [Item b])] rest
        item stack toks t d b rest
            | d' > depth = go ((t, [Item b]) : stack) rest
            | otherwise  = case closeTo d' stack of
                stack'@((t', is) : up)
                    | t' == t   -> go ((t', Item b : is) : up) rest
                    | d' == 1   -> (finish stack', toks)
                    | otherwise -> go ((t, [Item b]) : close stack') rest
                [] -> go [(t, [Item b])] rest
            where
                depth = length stack
                d'    = max 1 (min d (depth + 1))

        close ((t, is) : (t2, is2) : up) = (t2, Items t (reverse is) : is2) : up
        close stack = stack

        closeTo d stack
            | length stack > d = closeTo d (close stack)
            | otherwise        = stack

        finish stack = case closeTo 1 stack of
            ((t, is) : _) -> Items t (reverse is)
            []            -> Items Itemize []


parseItem i
    | r == ""   = ("", w)
    | otherwise = (w, r)
        where (w, r) = splitHead i

parseTable :: [Located] -> (Table, [Located])
-- ^ parses Tokens as a Table, returns the Table and the remaining Tokens.
parseTable = parseTable' (newTableOpt, [(NoBorder, [])])

parseTable' :: Table -> [Located] -> (Table, [Located])

parseTable' (opt, rows) ((_, TControl ">@") : (_, TBlock b) : xs)
  = parseTable' (opt { tableDef = b }, rows) xs

parseTable' (opt, rows) ((_, TControl ">X") : (_, TBlock b) : xs)
  = parseTable' (opt { tableDef = b, tableX = True }, rows) xs

parseTable' (opt, rows) ((_, TControl ">^") : (_, TBlock b) : xs)
  = parseTable' (opt { tableCaptionTop = Just b }, rows) xs

parseTable' (opt, rows) ((_, TControl ">_") : (_, TBlock b) : xs)
  = parseTable' (opt { tableCaptionBottom = Just b }, rows) xs

parseTable' (opt, _rows@((_t,r):rs)) ((_, TControl ">-") : (_, TBlock _b) : xs)
  = parseTable' (opt, ((NoBorder, []) : (SingleBorder, r) : rs)) xs

parseTable' (opt, _rows@((_t,r):rs)) ((_, TControl ">=") : (_, TBlock _b) : xs)
  = parseTable' (opt, ((NoBorder, []) : (DoubleBorder, r) : rs)) xs

parseTable' (opt, _rows@((_t,r):rs)) ((_, TControl ">+") : (_, TBlock _b) : xs)
  = parseTable' (opt, ((NoBorder, []) : (NoBorder, r) : rs)) xs

parseTable' (opt, _rows@((t,r):rs)) ((_, TControl ('>':c)) : (_, TBlock b) : xs)
  = parseTable' (opt { tableIssues = tableIssues opt ++ cellIssues c }, ((t, (parseCell c, b):r):rs)) xs

parseTable' (opt, rows) xs
  = ((opt, map (\(t,r) -> (t, reverse r)) $ reverse rows), xs)

-- | What is wrong with the options of a cell (the @RC2red@ of @>RC2red@):
-- characters that mean nothing there, a colour that is not known, and more
-- than one alignment.  The cell is still made, without those options.
cellIssues :: String -> [String]
cellIssues c =
       [ "unknown cell option `" ++ [x] ++ "' in `>" ++ c ++ "'" | x <- c, not (known x) ]
    ++ [ "unknown colour `" ++ lower ++ "' in `>" ++ c ++ "' (red, yellow, blue, green or gray)"
       | not (null lower), lower `notElem` ["red", "yellow", "blue", "green", "gray"] ]
    ++ [ "more than one alignment in `>" ++ c ++ "' (use one of L, R or C)"
       | length (filter (`elem` "LRC") c) > 1 ]
    where
        known x = isDigit x || isLower x || x `elem` "LRC,$#!|"
        lower   = filter isLower c

parseCell c
  = let
        digits = filter isDigit c
        upper  = filter isUpper c
        lower  = filter isLower c
        comma  = elemIndex ',' c

        split  = splitAt (fromJust comma) c
        left   = filter isDigit $ fst split
        right  = filter isDigit $ snd split

        pos x
            | x < 1 = 1
            | otherwise = x

        colSpan
            | isJust comma && left /= [] = pos $ fromMaybe 1 (readNat left)
            | isNothing comma && digits /= [] = pos $ fromMaybe 1 (readNat digits)
            | otherwise    = 1

        rowSpan
            | isJust comma && right /= [] = fromMaybe 1 (readNat right)
            | otherwise    = 1

        color = case lower of
            "red" -> Just "red"
            "yellow" -> Just "yellow"
            "blue" -> Just "blue"
            "green" -> Just "green"
            "gray" -> Just "gray"
            _ -> Nothing

        align = case upper of
            "L" -> Just 'l'
            "R" -> Just 'r'
            "C" -> Just 'c'
            _ -> Nothing

        typ
            | '$' `elem` c = Math
            | '#' `elem` c = Verb
            | '!' `elem` c = Head
            | otherwise    = Default

    in  Cell color align colSpan rowSpan (take 1 c == "|") (take 1 (reverse c) == "|") typ

lex :: String -> [Token]
-- ^ Lexes a String into Tokens.
lex = map snd . lexLocated ""

-- | Where a token came from: a file name (empty if unknown) and a line.
data Pos = Pos FilePath Int
    deriving (Eq, Show)

type Located = (Pos, Token)

-- | A position as @file:line@.
showPos :: Pos -> String
showPos (Pos f l) = (if null f then "" else f ++ ":") ++ show l

-- | The directives (@name and its value) of a document, with the position of
-- each.  They are not blocks, so they are not in the position list of
-- 'parseLocated'.
directivesOf :: [Located] -> [(String, String, Pos)]
directivesOf ((p, TControl ('@':n)) : (_, TBlock b) : xs) = (n, b, p) : directivesOf xs
directivesOf (_ : xs) = directivesOf xs
directivesOf [] = []

lexLocated :: FilePath -> String -> [Located]
-- ^ Lexes a String into Tokens that know the line they start on.
lexLocated file xs =
    [ (Pos file l, t) | (l, t) <- lexLines 1 Nothing (normalizeNewlines xs ++ "\n\n") ]

-- | Makes every kind of line ending (CR LF, CR or LF) a plain LF, as TeX
-- treats them all as the end of a line.
normalizeNewlines :: String -> String
normalizeNewlines ('\r':'\n':xs) = '\n' : normalizeNewlines xs
normalizeNewlines ('\r':xs)      = '\n' : normalizeNewlines xs
normalizeNewlines (x:xs)         = x : normalizeNewlines xs
normalizeNewlines []             = []

-- | The text block that is being read: the line it began on and its text so
-- far.  A line is one of
--
--   * blank: it ends the block;
--   * a command (it starts with an ASCII letter): a command and its arguments;
--   * a control line (it starts with another ASCII character): a control
--     symbol, then the text of the block;
--   * text (indented, or starting with a non-ASCII character): it belongs to
--     the block being read, or starts a paragraph.
--
-- A command or control line also ends the block that is being read.
type Pending = Maybe (Int, String)

lexLines :: Int -> Pending -> String -> [(Int, Token)]
lexLines _ _ [] = []
lexLines l pend s = case line of
    []                           -> flush pend ++ next Nothing
    (c:cs)
        | c == ' '               -> spaces
        | c == '\t'              -> next (addText cs)
        | isAscii c && isAlpha c -> flush pend ++ command ++ next Nothing
        | not (isAscii c)        -> next (addText line)
        | pend == Nothing, c == '\\', cs ^= "begin{code}" -> literate
        | otherwise              -> flush pend ++ control
  where
    (line, rest) = break (== '\n') s
    next p       = lexLines (l + 1) p (drop 1 rest)

    -- a line of text goes to the block being read
    addText t = case pend of
        Nothing         -> Just (l, t)
        Just (b, acc)   -> Just (b, acc ++ "\n" ++ t)

    -- at most four columns of indentation are not part of the text
    spaces
        | null r    = flush' ++ next Nothing
        | otherwise = next (addText (case r of ('\t':t) -> t; _ -> r))
        where r = dropIndent line
              flush' = case pend of
                  Nothing -> [(l, TBlock "")]
                  _       -> flush pend

    command =
        let (w, after) = break (`elem` " \t") line
        in  [(l, TCommand w (filter (/= "") (splitOn " \t" after)))]

    control =
        let (sym, after) = break (`elem` " \t") line
            ctl          = (l, TControl (convertAlias sym))
            len          = length sym
        in  ctl : case after of
                [] -> next (Just (l, ""))
                ('\t':r) -> next (Just (l, r))
                (_:r)
                    | len < 4   -> next (Just (l, dropSpaces (4 - (len + 1)) r))
                    | otherwise -> next (Just (l, r))

    -- a code block of a literate Haskell file, up to the line @\end{code}@
    literate =
        let xs'                = drop 13 s
            split ('\n':'\\':ys)
                | ys ^= "end{code}" = ("", drop 9 ys)
            split (y:ys) = let (r, rs) = split ys in (y:r, rs)
            split [] = ("", [])
            (haskell, simplex) = split xs'
            l'                 = l + length (filter (== '\n') (take (length s - length simplex) s))
            toks               = [(l, TControl ".haskell"), (l, TBlock haskell), (l, TControl ".")]
            (r, rest')         = break (== '\n') simplex
        in  toks ++ case () of
                _ | null simplex -> []
                  | null r       -> (l', TBlock "") : lexLines (l' + 1) Nothing (drop 1 rest')
                  | otherwise    -> lexLines (l' + 1) (Just (l', case r of ('\t':t) -> t; _ -> r)) (drop 1 rest')

flush :: Pending -> [(Int, Token)]
flush Nothing        = []
flush (Just (b, acc)) = [(b, mkBlock' acc)]

-- | Drops the first four columns of indentation, if they are spaces.
dropIndent :: String -> String
dropIndent line = replicate (max 0 (length sp - 4)) ' ' ++ body
    where (sp, body) = span (== ' ') line

-- | Drops at most @n@ leading spaces.
dropSpaces :: Int -> String -> String
dropSpaces n (' ' : r) | n > 0 = dropSpaces (n - 1) r
dropSpaces _ r = r

-- | Splits at any of the given characters.
splitOn :: String -> String -> [String]
splitOn seps s = case break (`elem` seps) s of
    (a, [])     -> [a]
    (a, _:rest) -> a : splitOn seps rest

mkBlock' :: String -> Token
mkBlock' = TBlock . dropWhile (== '\n')



loadHashbangs :: [Located] -> IO [Located]
-- ^ Loads includes (those lines starting with a hashbang)
loadHashbangs ((p, TControl ('#':c@(_:_))) : (_, TBlock b) : xs) = do
    (c', block) <- loadHashbang c b
    rest        <- loadHashbangs xs
    return $ (p, TControl ('.':c')) : (p, TBlock block) : rest

loadHashbangs (x:xs) = loadHashbangs xs >>= return . (x :)
loadHashbangs _ = return []


-- | Strips spaces, quotes and angle brackets around a file reference.
trimReference :: String -> FilePath
trimReference = f . f
    where f = reverse . dropWhile (`elem` " \t\n\r\"<>")


loadHashbang :: String -> String -> IO (String, String)
-- ^ Loads a single hashbang reference
loadHashbang c b = do
    try (readFile (trimReference b)) >>= return . either
        (\e -> ("error", show (e :: IOException)))
        (\d -> (c, normalizeNewlines d))


loadIncludes :: MacroEnv -> Bool -> [Located] -> IO [Located]
-- ^ load other simplex files included via `#include`
loadIncludes env inc toks = fmap (expandMacros env) (includes [] inc toks)

-- | Like 'loadIncludes', for tokens that come from the given file, so that an
-- include leading back to that file is recognised.
loadIncludesFrom :: MacroEnv -> FilePath -> [Located] -> IO [Located]
loadIncludesFrom env file toks = fmap (expandMacros env) (loadIncludesRaw file toks)

-- | Like 'loadIncludesFrom', and the macros are not replaced yet (see
-- 'expandMacros', 'collectMacros' and 'expandMacrosWith').
loadIncludesRaw :: FilePath -> [Located] -> IO [Located]
loadIncludesRaw file toks = do
    chain <- if null file then return [] else fmap (: []) (canonical file)
    includes chain True toks

-- | The files being included are kept (the innermost first): an include of
-- one of them would never end, so it is replaced by an error block.  The
-- depth is limited too.
includes :: [FilePath] -> Bool -> [Located] -> IO [Located]
includes chain inc ((p, TControl "#include") : (_, TBlock b) : xs) = do
    let file = trimReference b
    c <- canonical file

    tok <- if c `elem` chain
        then return (errorTokens p ("include cycle: "
                                    ++ intercalate " -> " (reverse (c : chain))))
        else if length chain >= maxIncludeDepth
            then return (errorTokens p ("includes nested more than "
                                        ++ show maxIncludeDepth ++ " deep: " ++ file))
            else try (readFile file) >>= either
                (\e -> return (errorTokens p (show (e :: IOException))))
                (includes (c : chain) False . lexLocated file)
    rest <- includes chain inc xs
    return $ tok ++ rest

includes chain inc ((p, TControl "#image") : (_, TBlock b) : xs) = do
    rest <- includes chain inc xs
    return ((p, TCommand "image" [trimReference b]) : rest)

includes chain inc ((_, TCommand "ignore" _) : xs) = do
    let f (_, TCommand "endignore" _) = False
        f _ = True

    includes chain inc $ tail' $ dropWhile f xs

includes chain False ((_, TCommand "noinclude" _) : xs) = do
    let f (_, TCommand "endnoinclude" _) = False
        f _ = True

    includes chain False $ tail' $ dropWhile f xs

includes chain inc (x:xs) = includes chain inc xs >>= return . (x :)
includes _ _ _ = return []

maxIncludeDepth :: Int
maxIncludeDepth = 64

-- | The tokens of a block that shows a problem in the document.
errorTokens :: Pos -> String -> [Located]
errorTokens p msg = [(p, TControl ".error"), (p, TBlock msg)]

-- | What the expansion of macros needs to know: which names belong to the
-- language (for a macro of blocks, or an inline one: the flag is true for
-- the latter), and the backend that the document is written for (@latex@ or
-- @html@), as a macro can have text for one of them.
data MacroEnv = MacroEnv {
        meReserved :: Bool -> String -> Bool,
        meBackend  :: String
    }

-- | A macro: its kind (inline or not), its name, the backend its text is for
-- (none: any) and its text (the lines of the definition).
type Macro = ((Bool, String, Maybe String), String)

-- | The text of a macro for the backend of the document: the one for that
-- backend, or else the one for any.
findMacro :: MacroEnv -> [Macro] -> Bool -> String -> Maybe String
findMacro env defs inline name =
    case lookup (inline, name, Just (meBackend env)) defs of
        Nothing -> lookup (inline, name, Nothing) defs
        found   -> found

-- | Whether a macro of that name is defined, for any backend.
isMacro :: [Macro] -> Bool -> String -> Bool
isMacro defs inline name = or [ i == inline && n == name | ((i, n, _), _) <- defs ]

-- | The backends a macro can have text for.
macroBackends :: [String]
macroBackends = ["latex", "html", "typst"]

-- | User-defined macros.  A definition is the command @define@ and the name
-- of the macro, and the text of the macro on the indented lines that follow
-- it:
--
-- >   define note
-- >       .   *Note:* %1 (%2)
--
-- (the lines of the text are indented as the text of any block is; the
-- text is Simplex, as it would stand at the left margin).  An empty line
-- ends the definition.  The macro is used like a command, with the
-- arguments after the name, separated by @|@:
--
-- >   note Do not panic. | page 3
--
-- @%1@ to @%9@ in the text are replaced by the arguments (@%%@ is a percent
-- sign), and the result is read as if it stood in the document.  Macros
-- only substitute text: nothing is run.  A macro can use other macros, up to
-- 'maxMacroDepth' deep.  Problems become error blocks at the place of use.
-- The name of a command of the language cannot be used for a macro: the
-- function tells which names those are.
expandMacros :: MacroEnv -> [Located] -> [Located]
expandMacros env = expandWith env 0 []

expandWith :: MacroEnv -> Int -> [Macro] -> [Located] -> [Located]
expandWith env depth defs ((p, TCommand "define" ws) : xs) =
    case definitionAt env p ws xs of
        (Left msg, rest) -> errorTokens p msg ++ expandWith env depth defs rest
        (Right m, rest)  -> expandWith env depth (m : filter ((/= fst m) . fst) defs) rest
expandWith env depth defs ((p, TCommand "enddefine" _) : xs) =
    errorTokens p "enddefine without a define before it" ++ expandWith env depth defs xs
expandWith env depth defs ((p, TCommand name args) : xs)
    | isMacro defs False name
    = callMacro env depth defs p name (splitArgs (unwords args))
        ++ expandWith env depth defs xs
-- the text of a block that is code, or a file name, is not touched
expandWith env depth defs (x@(_, TControl c) : xs)
    | c /= "." && (take 1 c == "." || take 1 c == "#")
    = x : kept ++ expandWith env depth defs rest
    where (kept, rest) = span (isBlock . snd) xs
-- the text of any other block may use inline macros
expandWith env depth defs ((p, TControl c) : (q, TBlock b) : xs) =
    errs ++ (p, TControl c) : (q, TBlock b') : expandWith env depth defs xs
    where (b', errs) = inlineMacros env depth defs q b
expandWith env depth defs ((q, TBlock b) : xs) =
    errs ++ (q, TBlock b') : expandWith env depth defs xs
    where (b', errs) = inlineMacros env depth defs q b
expandWith env depth defs (x : xs) = x : expandWith env depth defs xs
expandWith _ _ _ [] = []

maxMacroDepth :: Int
maxMacroDepth = 16

-- | The definition that starts with the command @define@ (at @p@, with the
-- words @ws@ after it) and the tokens after it, and the tokens after the
-- definition.
definitionAt :: MacroEnv -> Pos -> [String] -> [Located] -> (Either String Macro, [Located])
definitionAt env p ws xs = (defineMacro env ws body, rest)
    where
        -- Blocks of indented text that are followed by @enddefine@ are the
        -- text of the macro (with the empty lines between them).  Without
        -- it the text is the one block that starts on the line after the
        -- command.
        (chunks, afterChunks) = span (isBlock . snd) xs
        (body, rest) = case afterChunks of
            (_, TCommand "enddefine" _) : r
                -> (intercalate "\n\n" [ c | (_, TBlock c) <- chunks ], r)
            _ -> case xs of
                (Pos f l, TBlock b) : r | Pos f (l - 1) == p -> (b, r)
                _                                            -> ("", xs)

-- | The macros that the tokens define (the last definition of a name for a
-- backend counts), as the text that a command of the user makes can use all
-- of them.
collectMacros :: MacroEnv -> [Located] -> [Macro]
collectMacros env = go []
    where
        go defs ((p, TCommand "define" ws) : xs) = case definitionAt env p ws xs of
            (Right m, rest) -> go (m : filter ((/= fst m) . fst) defs) rest
            (Left _, rest)  -> go defs rest
        go defs (_ : xs) = go defs xs
        go defs [] = defs

-- | Replaces the uses of macros that are already defined (see 'collectMacros').
expandMacrosWith :: MacroEnv -> [Macro] -> [Located] -> [Located]
expandMacrosWith env = expandWith env 0

-- | A definition: the words after @define@ (the name, then @inline@ and the
-- name of a backend, in any order) and the text of the macro.
defineMacro :: MacroEnv -> [String] -> String -> Either String Macro
defineMacro env ws body = case ws of
    []       -> Left "define needs the name of the macro"
    (name:_) | not (all macroChar name)
             -> Left ("`" ++ name ++ "' cannot be the name of a macro "
                      ++ "(letters, digits, - and _)")
    (name:ks)
        | (w:_) <- [ k | k <- ks, k `notElem` ("inline" : macroBackends) ]
        -> Left ("define: unexpected `" ++ w ++ "' after the name of the macro "
                 ++ "(expected " ++ listOr ("inline" : macroBackends) ++ ")")
        | length (filter (== "inline") ks) > 1 || length backends > 1
        -> Left ("define: `" ++ name ++ "' is given the same kind of word twice")
        | inline && not (all inlineChar name)
        -> Left ("`" ++ name ++ "' cannot be the name of an inline macro (letters only)")
        | inline && meReserved env True name
        -> Left ("`" ++ name ++ "' is a symbol of simplex and cannot be an inline macro")
        | not inline && (meReserved env False name || name == "define")
        -> Left ("`" ++ name ++ "' is a command of simplex and cannot be a macro")
        | otherwise
        -> Right ((inline, name, case backends of { [b] -> Just b; _ -> Nothing }),
                  if inline then joinLines body else body)
        where inline   = "inline" `elem` ks
              backends = [ k | k <- ks, k `elem` macroBackends ]
  where joinLines = intercalate " " . filter (not . null) . map trimSpace . lines
        trimSpace = f . f where f = reverse . dropWhile isSpace

-- | Words as a list: @a, b or c@.
listOr :: [String] -> String
listOr ws = case reverse ws of
    (l : r@(_ : _)) -> intercalate ", " (reverse r) ++ " or " ++ l
    _               -> concat ws

-- | The characters of the name of an inline macro: the letters of a symbol.
inlineChar :: Char -> Bool
inlineChar c = isAscii c && isAlpha c

macroChar :: Char -> Bool
macroChar c = isAscii c && (isAlpha c || isDigit c || c `elem` "-_")

-- | The arguments of a use, split at @|@ (@\\|@ is a bar of the text).
splitArgs :: String -> [String]
splitArgs b
    | all isSpace b = []
    | otherwise     = map trim (go "" b)
    where
        go acc ('\\':'|':r) = go ('|' : acc) r
        go acc ('|':r)      = reverse acc : go "" r
        go acc (c:r)        = go (c : acc) r
        go acc []           = [reverse acc]
        trim = f . f where f = reverse . dropWhile isSpace

callMacro :: MacroEnv -> Int -> [Macro] -> Pos -> String -> [String] -> [Located]
callMacro env depth defs p name args = case findMacro env defs False name of
    Nothing -> errorTokens p ("macro `" ++ name ++ "' has no text for " ++ meBackend env)
    Just text
        | depth >= maxMacroDepth
            -> errorTokens p ("macros nested more than " ++ show maxMacroDepth
                              ++ " deep: " ++ name)
        | length args /= need
            -> errorTokens p ("macro `" ++ name ++ "' takes " ++ show need
                              ++ " argument" ++ (if need == 1 then "" else "s")
                              ++ ", but is given " ++ show (length args))
        | otherwise
            -> expandWith env (depth + 1) defs
                  [ (p, t) | (_, t) <- lexLocated "" (substitute args text) ]
        where need = argumentsUsed text

-- | The number of arguments a text asks for: the highest @%n@ in it.
argumentsUsed :: String -> Int
argumentsUsed ('%':'%':r) = argumentsUsed r
argumentsUsed ('%':d:r)
    | d `elem` ['1'..'9'] = max (fromEnum d - fromEnum '0') (argumentsUsed r)
argumentsUsed (_:r) = argumentsUsed r
argumentsUsed [] = 0

substitute :: [String] -> String -> String
substitute args = go
    where
        go ('%':'%':r) = '%' : go r
        go ('%':d:r)
            | d `elem` ['1'..'9'] = (args !! (fromEnum d - fromEnum '1')) ++ go r
        go (c:r) = c : go r
        go [] = []

-- | Replaces the uses of inline macros in a text: @\\name{arg1|arg2}@ (the
-- braces can be left out when there are no arguments and no letter follows).
-- An inline macro is defined with @define name inline@, and its name is not
-- one of the symbols (@\\alpha@, @\\break@, ...).  Code
-- (@\\#...#@, @\\!...!@, @\\\@...\@@) is left alone.  Gives the new text and
-- the problems found, as error blocks.
inlineMacros :: MacroEnv -> Int -> [Macro] -> Pos -> String -> (String, [Located])
inlineMacros env depth defs p text
    | null [ () | ((True, _, _), _) <- defs ] || not ('\\' `elem` text) = (text, [])
    | otherwise = (result, [ e | m <- problems, e <- errorTokens p m ])
    where
        (result, problems) = go text

        -- a backslash and letters: the use of a macro if there is one of
        -- that name, otherwise a symbol (which is left to the translator)
        go ('\\':r@(c:_))
            | inlineChar c, (name, r1) <- span inlineChar r
            , isMacro defs True name =
                case r1 of
                    '{':r2 -> case closing 0 "" r2 of
                        Just (inner, r3) -> use name (splitInline inner) r3
                        Nothing -> let (t, ps) = go r2
                                   in  (t, ("the arguments of macro `" ++ name
                                             ++ "' are not closed (missing })") : ps)
                    _ -> use name [] r1
        go ('\\':x:r)
            | x `elem` "#!@" = let (m, ms) = break (== x) r
                               in  cons ('\\' : x : m ++ take 1 ms) (go (drop 1 ms))
            | otherwise      = cons ['\\', x] (go r)
        go (c:r) = cons [c] (go r)
        go [] = ([], [])

        cons s (t, ps) = (s ++ t, ps)

        -- the use of a macro that is defined
        use name args rest = case findMacro env defs True name of
            Nothing -> fail' ("macro `" ++ name ++ "' has no text for " ++ meBackend env) rest
            Just body
                | depth >= maxMacroDepth
                    -> fail' ("macros nested more than " ++ show maxMacroDepth
                              ++ " deep: " ++ name) rest
                | length args /= need
                    -> fail' ("macro `" ++ name ++ "' takes " ++ show need
                              ++ " argument" ++ (if need == 1 then "" else "s")
                              ++ ", but is given " ++ show (length args)) rest
                | otherwise
                    -> let (t, ps) = go' (substitute args body)
                           (t', ps') = go rest
                       in  (t ++ t', ps ++ ps')
                where need = argumentsUsed body

        -- a macro that does not work is dropped, and the text goes on
        fail' msg rest = let (t, ps) = go rest in (t, msg : ps)

        -- the text a macro gives is searched for macros too, one level deeper
        go' s = let (t, es) = inlineMacros env (depth + 1) defs p s
                in  (t, [ m | (_, TBlock m) <- es ])

        -- the text up to the brace that closes the one before it
        closing :: Int -> String -> String -> Maybe (String, String)
        closing _ _ [] = Nothing
        closing n acc (c:r)
            | c == '}' && n == 0 = Just (reverse acc, r)
            | c == '}'           = closing (n - 1) (c : acc) r
            | c == '{'           = closing (n + 1) (c : acc) r
            | otherwise          = closing n (c : acc) r

-- | The arguments of an inline macro: split at the bars that are not inside
-- braces (@\\|@ is a bar of the text).
splitInline :: String -> [String]
splitInline s
    | all isSpace s = []
    | otherwise     = map trim (go (0 :: Int) "" s)
    where
        go n acc ('\\':'|':r) = go n ('|' : acc) r
        go n acc ('|':r) | n == 0 = reverse acc : go n "" r
        go n acc (c:r)
            | c == '{'  = go (n + 1) (c : acc) r
            | c == '}'  = go (max 0 (n - 1)) (c : acc) r
            | otherwise = go n (c : acc) r
        go _ acc [] = [reverse acc]
        trim = f . f where f = reverse . dropWhile isSpace

-- | The absolute form of a path, or the path itself when that is not possible.
canonical :: FilePath -> IO FilePath
canonical file = canonicalizePath file `catch` \e -> const (return file) (e :: IOException)

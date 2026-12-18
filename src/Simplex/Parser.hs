{-# LANGUAGE Haskell2010 #-}

module Simplex.Parser (
        lex, parse, lexLocated, parseLocated, Pos(..), Located, showPos, directivesOf,
        Token(..), Block(..), Document (Document),
        Table, Cell(..), CellType(..), RowType(..),
        Items(..), ItemType(..), TableOpt(..),
        loadIncludes, loadIncludesFrom, loadHashbangs, newTableOpt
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
    tableCaptionBottom :: Maybe String
} deriving (Eq, Show)

newTableOpt = TableOpt {
    tableDef = "",
    tableX = False,
    tableCaptionTop = Nothing,
    tableCaptionBottom = Nothing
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

data State = SStart | SNewline | SControl | SControlAfter | SSymbol | SSpace | SCommand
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
-- has one entry per block of the document.  The positions are computed on
-- demand, so asking for none of them costs nothing.
parseLocated :: [Located] -> (Document, [Pos])
parseLocated located = (Document (map snd blocks) props, map position blocks)
    where
        tokens = map snd located
        total  = length tokens
        PDoc reversed props _ = parse' (PDoc [] [] total) tokens
        blocks = reverse reversed
        -- @n@ is how many tokens were left when the block began
        position (n, _) = fst (located !! (total - n))

-- | The parser state: the blocks so far (latest first, each with the number
-- of tokens that were left before it), the directives, and the number of
-- tokens left now.
data PDoc = PDoc [(Int, Block)] [(String, String)] Int

parse' :: PDoc -> [Token] -> PDoc

parse' (PDoc blocks prop _) _s@(TControl ('@':cs) : TBlock b : xs)
    = parse' (PDoc blocks ((cs, b):prop) (length xs)) xs

parse' doc _s@(TCommand cmd args : xs)
    = upd doc xs $ BCommand cmd args

parse' doc _s@(TControl ('.':cs@(_:_)) : xs)
    =   let (b, bs) = break (not.isBlock) xs
            concat' = concat . intersperse "\n\n"
        in  upd doc bs $ BVerbatim cs $ concat' [x | TBlock x <- b]

parse' doc s@(TControl _c@('>':_) : _xs)
    =   let (t, r) = parseTable s in upd doc r $ BTable t

-- a line of four dashes is a horizontal rule
parse' doc (TControl "----" : TBlock b : xs)
    | all isSpace b = upd doc xs BLine

-- a list item marker (*, **, +, ++, -, ...) starts a list
parse' doc s@(TControl c : TBlock _ : _)
    | isJust (listMarker c)
    = let (l, r) = parseItems s in upd doc r $ BItems l

parse' doc s@(TControl c : TBlock b : xs)
    =   case c of
            "."   -> upd doc xs $ BParagraph b
            "="   -> upd doc xs $ BSection b
            "=="  -> upd doc xs $ BSubsection b
            "===" -> upd doc xs $ BSubsubsection b

            "!!"  -> upd doc xs $ BChapter b
            "!!!" -> upd doc xs $ BPart b

            ":="  -> upd doc xs $ mkDefine b
            ":-"  -> upd doc xs $ mkRemark b

            ":"   -> let (l, r) = parseDescription s in upd doc r $ BDescription l
            "::"  -> let (l, r) = parseDescribeItems s in upd doc r $ BDescribeItems l
            "->"  -> let (l, r) = parseAdvise s in upd doc r $ BAdvise l

            _ -> upd doc xs $ BAny c b

parse' doc (TBlock b : xs)
    = upd doc xs $ BParagraph b

-- a control token without a following block
parse' doc (TControl c : xs)
    = upd doc xs $ BAny c ""

parse' doc []
    = doc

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


upd :: PDoc -> [Token] -> Block -> PDoc
upd (PDoc blocks prop before) xs block = parse' (PDoc ((before, block):blocks) prop (length xs)) xs

parseAdvise :: [Token] -> ([String], [Token])
parseAdvise (TControl "->" : TBlock b : xs)
  = let (l, r) = parseAdvise xs
    in  (b:l, r)
parseAdvise xs = ([], xs)

parseDescription :: [Token] -> ([(String, String)], [Token])
parseDescription (TControl ":" : TBlock b : xs)
  = let (l, r) = parseDescription xs
    in  ((parseItem b):l, r)
parseDescription xs = ([], xs)

parseDescribeItems :: [Token] -> ([(String, String)], [Token])
parseDescribeItems (TControl "::" : TBlock b : xs)
  = let (l, r) = parseDescribeItems xs
    in  ((parseItem b):l, r)
parseDescribeItems xs = ([], xs)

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
parseItems :: [Token] -> (Items, [Token])
parseItems = go []
    where
        -- the open lists, innermost first, with their items in reverse
        go stack toks@(TControl c : TBlock b : rest)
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

parseTable :: [Token] -> (Table, [Token])
-- ^ parses Tokens as a Table, returns the Table and the remaining Tokens.
parseTable = parseTable' (newTableOpt, [(NoBorder, [])])

parseTable' :: Table -> [Token] -> (Table, [Token])

parseTable' (opt, rows) (TControl ">@" : TBlock b : xs)
  = parseTable' (opt { tableDef = b }, rows) xs

parseTable' (opt, rows) (TControl ">X" : TBlock b : xs)
  = parseTable' (opt { tableDef = b, tableX = True }, rows) xs

parseTable' (opt, rows) (TControl ">^" : TBlock b : xs)
  = parseTable' (opt { tableCaptionTop = Just b }, rows) xs

parseTable' (opt, rows) (TControl ">_" : TBlock b : xs)
  = parseTable' (opt { tableCaptionBottom = Just b }, rows) xs

parseTable' (opt, _rows@((_t,r):rs)) (TControl ">-" : TBlock _b : xs)
  = parseTable' (opt, ((NoBorder, []) : (SingleBorder, r) : rs)) xs

parseTable' (opt, _rows@((_t,r):rs)) (TControl ">=" : TBlock _b : xs)
  = parseTable' (opt, ((NoBorder, []) : (DoubleBorder, r) : rs)) xs

parseTable' (opt, _rows@((_t,r):rs)) (TControl ">+" : TBlock _b : xs)
  = parseTable' (opt, ((NoBorder, []) : (NoBorder, r) : rs)) xs

parseTable' (opt, _rows@((t,r):rs)) (TControl ('>':c) : TBlock b : xs)
  = parseTable' (opt, ((t, (parseCell c, b):r):rs)) xs

parseTable' (opt, rows) xs
  = ((opt, map (\(t,r) -> (t, reverse r)) $ reverse rows), xs)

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
-- ^ Lexes a String into Tokens that know the line they start on.  The line
-- of a paragraph is the line that ends it.
lexLocated file xs =
    [ (Pos file l, t) | (l, t) <- lex' 1 0 [] SStart (normalizeNewlines xs ++ "\n\n") ]

-- | Makes every kind of line ending (CR LF, CR or LF) a plain LF, as TeX
-- treats them all as the end of a line.
normalizeNewlines :: String -> String
normalizeNewlines ('\r':'\n':xs) = '\n' : normalizeNewlines xs
normalizeNewlines ('\r':xs)      = '\n' : normalizeNewlines xs
normalizeNewlines (x:xs)         = x : normalizeNewlines xs
normalizeNewlines []             = []

lex' :: Int -> Int -> String -> State -> String -> [(Int, Token)]
lex' _ _ _ _ [] = []

lex' l c _m SStart _s@(x:xs)
    | x == ' '          = lex' l (c+1) []  SSpace xs
    | x == '\n'         = lex' (l+1) 0 []  SStart xs
    | x == '\t'         = lex' l (c+1) []  SSymbol xs
    | isAscii x && isAlpha x = lex' l (c+1) [x] SCommand xs
    -- text that is not indented but starts with a non-ASCII character
    -- (Chinese, accented letters, quotation marks) is text, not a command
    | not (isAscii x)   = lex' l (c+1) [x] SSymbol xs
    | x == '\\' && xs ^= "begin{code}"
      = let (haskell, simplex) = split xs'
            xs'                = drop 12 xs
            split ('\n':'\\':xs)
                | xs ^= "end{code}" = ("", drop 9 xs)
            split (x:xs) = let (r, rs) = split xs in (x:r, rs)
            split [] = ("", [])
        in  (l, TControl ".haskell") : (l, TBlock haskell) : (l, TControl ".") : lex' (l+1) 11 "" SSpace simplex
    | otherwise         = lex' l (c+1) [x] SControl xs

lex' l c m SNewline _s@(x:xs)
    | x == '\n'         = (l, mkBlock m) : lex' (l+1) 0 [] SStart xs
    | x == ' '          = lex' l (c+1) m SSpace xs
    | x == '\t'         = lex' l (c+1) ('\n':m) SSymbol xs
    | isAscii x && isAlpha x = (l, mkBlock m) : lex' l (c+1) [x] SCommand xs
    | not (isAscii x)   = lex' l (c+1) (x:'\n':m) SSymbol xs
    | otherwise         = (l, mkBlock m) : lex' l (c+1) [x] SControl xs

lex' l c m SCommand _s@(x:xs)
    | x == '\n'         = (l, TCommand (reverse m) []) : lex' (l+1) 0 [] SStart xs
    | x == ' '          = lexCommand l (c+1) (reverse m) "" [] xs
    | x == '\t'         = lexCommand l (c+1) (reverse m) "" [] xs
    | otherwise         = lex' l (c+1) (x:m) SCommand xs

lex' l c m SControl _s@(x:xs)
    | x == ' ' && c < 4 = (l, TControl (convertAlias (reverse m))) : lex' l (c+1) [] SControlAfter xs
    | x == ' '          = (l, TControl (convertAlias (reverse m))) : lex' l (c+1) [] SSymbol xs
    | x == '\t'         = (l, TControl (convertAlias (reverse m))) : lex' l (c+1) [] SSymbol xs
    | x == '\n'         = (l, TControl (convertAlias (reverse m))) : lex' (l+1) 0 [] SNewline xs
    | otherwise         = lex' l (c+1) (x:m) SControl xs

lex' l c _m SControlAfter _s@(x:xs)
    | x == '\n'         = lex' (l+1) 0 [] SNewline xs
    | x == ' ' && c < 4 = lex' l (c+1) [] SControlAfter xs
    | otherwise         = lex' l (c+1) [x] SSymbol xs

lex' l c m SSymbol _s@(x:xs)
    | x == '\n'         = lex' (l+1) 0 m SNewline xs
    | otherwise         = lex' l (c+1) (x:m) SSymbol xs

lex' l c m SSpace _s@(x:xs)
    | x == '\n'         = (l, mkBlock m) : lex' (l+1) 0 m SStart xs
    | x == ' ' && c < 4 = lex' l (c+1) m SSpace xs
    | x == '\t'         = lex' l (c+1) ('\n':m) SSymbol xs
    | otherwise         = lex' l (c+1) (x:'\n':m) SSymbol xs

lexCommand l c cmd b a _s@(x:xs)
    | x == ' '          = lexCommand l (c+1) cmd "" (reverse b : a) xs
    | x == '\t'         = lexCommand l (c+1) cmd "" (reverse b : a) xs
    | x == '\n'         = (l, TCommand cmd (reverse $ filter (/= "") (reverse b : a))) : lex' (l+1) 0 [] SStart xs
    | otherwise         = lexCommand l (c+1) cmd (x:b) a xs
lexCommand l _ cmd b a []
    = [(l, TCommand cmd (reverse $ filter (/= "") (reverse b : a)))]

mkBlock = TBlock . dropWhile (== '\n') . reverse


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


loadIncludes :: Bool -> [Located] -> IO [Located]
-- ^ load other simplex files included via `#include`
loadIncludes = includes []

-- | Like 'loadIncludes', for tokens that come from the given file, so that an
-- include leading back to that file is recognised.
loadIncludesFrom :: FilePath -> [Located] -> IO [Located]
loadIncludesFrom file toks = do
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

-- | The absolute form of a path, or the path itself when that is not possible.
canonical :: FilePath -> IO FilePath
canonical file = canonicalizePath file `catch` \e -> const (return file) (e :: IOException)

{-# LANGUAGE Haskell2010 #-}

-- | Style templates: @\@template name@ in a document loads a set of
-- directives (a preamble, the size of the type, the margins, ...) that the
-- document would otherwise have to write itself.
--
-- A style is a list of directives.  It comes from
--
--   * the styles of simplex ('styles'),
--   * a file @NAME.style@ in the folder @styles@ of the configuration of
--     simplex (@~/.config/simplex/styles@), or
--   * a file, when the name has a dot or a slash (@\@template ./paper.style@).
--
-- The directives of a style are defaults: those of the document win, and when
-- both have a @\@preamble@ the preamble of the style comes first.  A style
-- may use @\@template@ itself.  A style can only have directives (and
-- comments); the rest of it is reported.
module Simplex.Styles (
        Style (..), styles, styleNames, applyStyles, userStyles, listStyles
    ) where

import Simplex.Parser

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Control.Monad (filterM)
import Data.List (intercalate, isSuffixOf, nub, sort)
import System.Directory (XdgDirectory (..), doesDirectoryExist, doesFileExist, getDirectoryContents, getXdgDirectory)
import System.FilePath ((</>))

data Style = Style {
        styleName        :: String
    ,   styleDescription :: String
    ,   styleText        :: String
        -- ^ the directives, as they would be written in a document
    }

-- | The styles that come with simplex.
styles :: [Style]
styles = [
        Style "compact" "10 pt text and narrow margins" $ unlines [
            "@fontsize 10pt"
        ,   "@margins 2cm 2cm 2cm 2cm"
        ,   "@htmlstyle"
        ,   "    body { max-width: 56em; font-size: 0.9em; line-height: 1.35; }"
        ,   "    @page { margin: 2cm; }"
        ,   "    @media print { body { font-size: 10pt; } }"
        ]
    ,   Style "manuscript" "12 pt text, double spacing and wide margins" $ unlines [
            "@fontsize 12pt"
        ,   "@margins 2.5cm 2.5cm 2.5cm 2.5cm"
        ,   "@doublespacing"
        ,   "@htmlstyle"
        ,   "    body { max-width: 40em; font-size: 1.1em; line-height: 2; }"
        ,   "    @page { margin: 2.5cm; }"
        ,   "    @media print { body { font-size: 12pt; line-height: 2; } }"
        ]
    ,   Style "sans" "a sans serif font for the whole document" $ unlines [
            "@preamble"
        ,   "    \\usepackage[scaled=.92]{helvet}"
        ,   "    \\renewcommand{\\familydefault}{\\sfdefault}"
        ,   "@htmlstyle"
        ,   "    body, ul.advise { font-family: sans-serif; }"
        ]
    ,   Style "palatino" "11 pt Palatino text, with matching math" $ unlines [
            "@fontsize 11pt"
        ,   "@preamble"
        ,   "    \\usepackage{mathpazo}"
        ,   "@htmlstyle"
        ,   "    body { font-family: \"Palatino Linotype\", Palatino, \"Book Antiqua\", serif; }"
        ]
    ,   Style "spacious" "11 pt text with one and a half line spacing" $ unlines [
            "@fontsize 11pt"
        ,   "@preamble"
        ,   "    \\usepackage{setspace}"
        ,   "    \\onehalfspacing"
        ,   "@htmlstyle"
        ,   "    body { line-height: 1.7; }"
        ,   "    @media print { body { line-height: 1.5; } }"
        ]
    ,   Style "landscape" "pages turned to landscape, with narrow margins" $ unlines [
            "@landscape"
        ,   "@margins 1.5cm 1.5cm 1.5cm 1.5cm"
        ,   "@htmlstyle"
        ,   "    @page { size: landscape; margin: 1.5cm; }"
        ]
    ]

styleNames :: [String]
styleNames = map styleName styles

-- | The folder with the styles of the user, and those that are in it: the
-- name and a description (the text of the first comment of the file, if it
-- has one).
userStyles :: IO (FilePath, [(String, String)])
userStyles = do
    base <- getXdgDirectory XdgConfig "simplex"
    let folder = base </> "styles"
    there <- doesDirectoryExist folder
    names <- if not there then return [] else do
        all' <- fmap (either (const []) id) (try (getDirectoryContents folder) :: IO (Either IOException [FilePath]))
        filterM (doesFileExist . (folder </>)) (sort [ n | n <- all', ".style" `isSuffixOf` n, n /= ".style" ])
    described <- mapM (\n -> do
        r <- try (readFile (folder </> n) >>= \s -> length s `seq` return s)
        return (take (length n - length ".style") n,
                either (\e -> const "" (e :: IOException)) firstComment r)) names
    return (folder, described)
    where
        firstComment text = case [ trim (drop 1 l) | l <- lines text, take 1 l == "%" ] of
            (c : _) -> c
            []      -> ""

-- | The text of the list that @--list-styles@ shows.
listStyles :: IO String
listStyles = do
    (folder, mine) <- userStyles
    let table rows = [ "  " ++ (if null d then n else pad n ++ "  " ++ d) | (n, d) <- rows ]
        width = maximum (0 : map (length . fst) (builtin ++ mine))
        pad n = n ++ replicate (width - length n) ' '
        builtin = [ (styleName s, styleDescription s) | s <- styles ]
    return $ unlines $
        ["Styles of simplex (use them with @template NAME):"] ++ table builtin
        ++ ["", "Your styles (" ++ folder ++ "):"]
        ++ (if null mine then ["  none: a style is a file NAME.style that has directives"] else table mine)

-- | Replaces the @\@template@ directives of a document by the directives of
-- the styles.  A style that cannot be found, or that has more than
-- directives in it, gives an error block at the line of the @\@template@.
applyStyles :: [Located] -> IO [Located]
applyStyles toks = case uses of
    [] -> return toks
    ((firstPos, _) : _) -> do
        loaded <- mapM (\(p, name) -> loadStyle 0 [] p name) uses
        let styleToks = concat loaded
        let merged = foldl (\r n -> mergeDirective firstPos n (nub (collect n styleToks)) r) rest joined
        return (defaults (documentDirectives rest) (without joined styleToks) ++ merged)
    where
        (uses, rest) = takeUses toks
        takeUses ((p, TControl "@template") : (_, TBlock b) : xs) =
            let (us, r) = takeUses xs in ((p, trim b) : us, r)
        takeUses (x : xs) = let (us, r) = takeUses xs in (us, x : r)
        takeUses [] = ([], [])

-- | The tokens (directives) of a style, and the problems with it.
loadStyle :: Int -> [String] -> Pos -> String -> IO [Located]
loadStyle depth chain p name
    | null name = return (problem "@template needs the name of a style")
    | name `elem` chain = return (problem ("the style `" ++ name ++ "' uses itself"))
    | depth >= 4 = return (problem ("styles are nested more than 4 deep: " ++ name))
    | otherwise = do
        found <- findStyle name
        case found of
            Left msg -> return (problem msg)
            Right (source, text) -> do
                let toks = lexLocated source text
                inner <- expandInner toks
                return (inner ++ strays toks)
    where
        problem msg = [(p, TControl ".error"), (p, TBlock msg)]
        -- directives are kept, other styles are loaded, comments are dropped
        expandInner ((q, TControl "@template") : (_, TBlock b) : xs) = do
            this <- loadStyle (depth + 1) (name : chain) q (trim b)
            more <- expandInner xs
            return (this ++ more)
        expandInner (x@(_, TControl ('@' : _)) : y@(_, TBlock _) : xs) = fmap (\r -> x : y : r) (expandInner xs)
        expandInner (_ : xs) = expandInner xs
        expandInner [] = return []
        -- what is not a directive or a comment
        strays ((_, TControl ('@' : _)) : (_, TBlock _) : xs) = strays xs
        strays ((_, TControl "%") : (_, TBlock _) : xs) = strays xs
        strays ((_, TBlock b) : xs) | all isSpace b = strays xs
        strays ((q, _) : _) = [(q, TControl ".error"), (q, TBlock ("a style can only have directives: " ++ name))]
        strays [] = []

-- | Where a style is: its source name (for messages) and its text.
findStyle :: String -> IO (Either String (String, String))
findStyle name = case lookup name [ (styleName s, s) | s <- styles ] of
    Just s -> return (Right ("style " ++ name, styleText s))
    Nothing
        | any (`elem` "./") name -> fromFile name
        | otherwise -> do
            base <- getXdgDirectory XdgConfig "simplex"
            let file = base </> "styles" </> (name ++ ".style")
            there <- doesFileExist file
            if there then fromFile file
                else return (Left ("unknown style `" ++ name ++ "' (the styles of simplex are "
                                   ++ unwords styleNames ++ "; yours are files " ++ base </> "styles" </> "NAME.style" ++ ")"))
    where
        fromFile file = do
            r <- try (readFile file >>= \s -> length s `seq` return s)
            return $ case r of
                Left e  -> Left (file ++ ": " ++ show (e :: IOException))
                Right s -> Right (file, s)

-- | The names of the directives that a document gives.
documentDirectives :: [Located] -> [String]
documentDirectives toks = [ n | (_, TControl ('@' : n)) <- toks ]

-- | The directives of the styles that count: not those that the document
-- gives itself, and of those that are given twice the last one.  (So the
-- translator does not complain about a directive that is given twice.)
defaults :: [String] -> [Located] -> [Located]
defaults given = go
    where
        go (x@(_, TControl ('@' : n)) : y : xs)
            | n `elem` given || n `elem` [ m | (_, TControl ('@' : m)) <- xs ] = go xs
            | otherwise = x : y : go xs
        go (x : y : xs) = x : y : go xs
        go xs = xs

-- | The directives whose values of a style and of the document are put
-- together (the style first), and not replaced: the TeX preamble and the CSS
-- rules of a page.
joined :: [String]
joined = ["preamble", "htmlstyle"]

-- | The values of the directive with that name in the style tokens.
collect :: String -> [Located] -> [String]
collect n ((_, TControl ('@' : m)) : (_, TBlock b) : xs) | m == n = b : collect n xs
collect n (_ : xs) = collect n xs
collect _ [] = []

-- | The tokens without the directives with these names.
without :: [String] -> [Located] -> [Located]
without ns ((_, TControl ('@' : m)) : (_, TBlock _) : xs) | m `elem` ns = without ns xs
without ns (x : xs) = x : without ns xs
without _ [] = []

-- | Puts the values of the styles for a directive in front of the value in
-- the document (the last one, which is the one that counts), or makes them
-- the value when the document has none.
mergeDirective :: Pos -> String -> [String] -> [Located] -> [Located]
mergeDirective _ _ [] toks = toks
mergeDirective p name pre toks = case lastOne of
    Just i  -> [ if j == i + 1 then (q, TBlock (styleText' ++ "\n" ++ b)) else t
               | (j, t@(q, tk)) <- zip [0 :: Int ..] toks, let b = blockText tk ]
    Nothing -> (p, TControl ('@' : name)) : (p, TBlock styleText') : toks
    where
        styleText' = intercalate "\n" pre
        lastOne = case [ i | (i, (_, TControl ('@' : m))) <- zip [0 :: Int ..] toks, m == name ] of
            [] -> Nothing
            is -> Just (last is)
        blockText (TBlock b) = b
        blockText _ = ""

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

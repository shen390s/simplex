{-# LANGUAGE Haskell2010 #-}

-- | BibTeX files, for the output that is not made by TeX: reading the
-- entries of a @.bib@ file and setting an entry as a line of a list of
-- references.  (For PDF the references are made by BibTeX itself.)
--
-- Only what the common entries need is understood: the types and fields
-- below, values in braces or quotes, numbers, @\@string@ names and @#@.  The
-- accents of TeX are converted for a few letters (umlauts, acutes, graves
-- and the sharp s); other TeX commands are left out of the text.
module Simplex.Bib (
        BibEntry (..), BibPiece (..),
        parseBib, findEntry, validKey, entryPieces, entryPiecesIn, resolveCrossref, plainValue, bibFileNames
    ) where

import Data.Char (isAlphaNum, isAscii, isSpace, toLower)
import Data.List (intercalate, isPrefixOf)

-- | An entry: its type (@article@), its key, and its fields (names in
-- lower case, values as they were written, without the outer braces).
data BibEntry = BibEntry {
        beType   :: String
    ,   beKey    :: String
    ,   beFields :: [(String, String)]
    }
    deriving (Eq, Show)

-- | A piece of a reference: plain text, text in italics, an address.
data BibPiece = BText String | BEmph String | BUrl String
    deriving (Eq, Show)

-- | The names in the value of @\@bibliography@: the files, with the
-- extension @.bib@ when there is none.
bibFileNames :: String -> [FilePath]
bibFileNames v = [ if ".bib" `isSuffixOfS` f then f else f ++ ".bib" | f <- words (map comma v) ]
    where
        comma c = if c == ',' then ' ' else c
        isSuffixOfS a b = reverse a `isPrefixOf` reverse b

-- | Whether a citation key can be passed on to TeX: ASCII letters, digits
-- and a few signs that BibTeX keys use.
validKey :: String -> Bool
validKey k = not (null k) && all (\c -> isAscii c && (isAlphaNum c || c `elem` "_-:./+")) k

-- | The entry with this key.  Like BibTeX, it does not tell capitals apart.
findEntry :: String -> [BibEntry] -> Maybe BibEntry
findEntry k es = case [ e | e <- es, map toLower (beKey e) == map toLower k ] of
    (e : _) -> Just e
    []      -> Nothing

-- | Reads the entries of a file, and tells what was wrong with it.
parseBib :: String -> ([String], [BibEntry])
parseBib = go [] [] []
    where
        go macros errs acc s = case dropWhile (/= '@') s of
            [] -> (reverse errs, reverse acc)
            (_ : r) ->
                let (ty, r1) = span (\c -> isAlphaNum c || c == '_') (dropWhile isSpace r)
                    ty' = map toLower ty
                in  case dropWhile isSpace r1 of
                        (o : body) | o `elem` "{(" ->
                            let (inner, rest, ok) = balanced (if o == '{' then '}' else ')') body
                                errs' = [ "an entry is not closed: @" ++ ty ++ take 30 (o : inner) | not ok ] ++ errs
                            in  case ty' of
                                  "string"   -> go (stringDef macros inner) errs' acc rest
                                  "comment"  -> go macros errs' acc rest
                                  "preamble" -> go macros errs' acc rest
                                  _          -> go macros errs' (entry macros ty' inner : acc) rest
                        _ -> go macros errs acc r1

        -- an entry: the key, then fields separated by commas
        entry macros ty inner =
            let (key, fs) = break (== ',') inner
            in  BibEntry ty (trim key) (fields macros (drop 1 fs))

        fields macros s = case dropWhile (\c -> isSpace c || c == ',') s of
            [] -> []
            s' -> let (name, r) = span (\c -> not (isSpace c) && c /= '=' && c /= ',') s'
                  in  case dropWhile isSpace r of
                        ('=' : r2) -> let (v, r3) = value macros (dropWhile isSpace r2)
                                      in  (map toLower name, v) : fields macros r3
                        r2 -> fields macros (dropWhile (/= ',') r2)

        -- a value: parts joined by @#@
        value macros s =
            let (p, r) = part macros s
            in  case dropWhile isSpace r of
                    ('#' : r2) -> let (q, r3) = value macros (dropWhile isSpace r2) in (p ++ q, r3)
                    r2         -> (p, r2)

        part macros s = case s of
            ('{' : r) -> let (inner, rest, _) = balanced '}' r in (inner, rest)
            ('"' : r) -> quoted 0 "" r
            _         -> let (w, rest) = span (\c -> not (isSpace c) && c `notElem` ",#}") s
                         in  (maybe w id (lookup (map toLower w) macros), rest)

        -- a quoted value ends at a quote outside of braces
        quoted :: Int -> String -> String -> (String, String)
        quoted _ acc [] = (reverse acc, [])
        quoted n acc (c : r)
            | c == '"' && n == 0 = (reverse acc, r)
            | c == '{' = quoted (n + 1) (c : acc) r
            | c == '}' = quoted (max 0 (n - 1)) (c : acc) r
            | otherwise = quoted n (c : acc) r

        stringDef macros inner = case break (== '=') inner of
            (name, '=' : v) -> (map toLower (trim name), fst (value macros (dropWhile isSpace v))) : macros
            _ -> macros

-- | The text up to the closing character that is not inside braces, the
-- text after it, and whether it was there.
balanced :: Char -> String -> (String, String, Bool)
balanced close = go (0 :: Int) ""
    where
        go _ acc [] = (reverse acc, [], False)
        go n acc (c : r)
            | c == close && n == 0 = (reverse acc, r, True)
            | c == '{' = go (n + 1) (c : acc) r
            | c == '}' = go (max 0 (n - 1)) (c : acc) r
            | otherwise = go n (c : acc) r

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

-- | A value as plain text: the braces of BibTeX left out, white space
-- made a single space, @--@ a dash, a few accents of TeX converted.
plainValue :: String -> String
plainValue = unwords . words . dashes . tex
    where
        tex [] = []
        tex ('\\' : '"' : c : r) | Just u <- lookup c umlauts = u : tex r
        tex ('\\' : '\'' : c : r) | Just u <- lookup c acutes = u : tex r
        tex ('\\' : '`' : c : r) | Just u <- lookup c graves = u : tex r
        tex ('\\' : '{' : r) = tex ('\\' : r)
        tex ('\\' : 's' : 's' : r) | not (startsLetter r) = '\223' : tex r
        tex ('\\' : c : r) | c `elem` "&%$#_{}" = c : tex r
        tex ('\\' : r) = let (w, rest) = span (\c -> isAlphaNum c && isAscii c) r
                          in  (if w `elem` ["LaTeX", "TeX"] then w else "") ++ tex rest
        tex ('~' : r) = ' ' : tex r
        tex (c : r) | c `elem` "{}" = tex r
                    | otherwise = c : tex r
        startsLetter (c : _) = isAlphaNum c
        startsLetter [] = False
        dashes ('-' : '-' : '-' : r) = '\8212' : dashes r
        dashes ('-' : '-' : r) = '\8211' : dashes r
        dashes (c : r) = c : dashes r
        dashes [] = []
        umlauts = zip "aouAOUeiE" "\228\246\252\196\214\220\235\239\203"
        acutes  = zip "aeiouAEIOUy" "\225\233\237\243\250\193\201\205\211\218\253"
        graves  = zip "aeiouAEIOU" "\224\232\236\242\249\192\200\204\210\217"

-- | The names of a field of authors or editors, as @First Last@ separated
-- by commas and an @and@.
names :: String -> String
names v = case map name (splitAnd v) of
    [] -> ""
    ns -> case reverse ns of
        [n] -> n
        (l : rest) | l == "others" -> intercalate ", " (reverse rest) ++ " et al."
                   | otherwise -> intercalate ", " (reverse rest) ++ " and " ++ l
        [] -> ""
    where
        name n = case break (== ',') (plainValue n) of
            (l, ',' : f) -> unwords (words f ++ words l)
            (l, _)       -> l

splitAnd :: String -> [String]
splitAnd s = case ws of
    [] -> []
    _  -> map unwords (go ws [])
    where
        ws = words s
        go [] cur = [reverse cur | not (null cur)]
        go (w : rest) cur
            | w == "and" = reverse cur : go rest []
            | otherwise  = go rest (w : cur)

-- | An entry that has a @crossref@ takes the fields it does not have from
-- the entry that it names (the title of that one is the @booktitle@ of an
-- article in a collection or in proceedings).  The author of the parent is
-- taken only by a part of a book; the pages, notes and addresses of the
-- parent are not taken.
resolveCrossref :: [BibEntry] -> BibEntry -> BibEntry
resolveCrossref entries e = case lookup "crossref" (beFields e) >>= \k -> findEntry (unwords (words k)) entries of
    Nothing -> e
    Just p  -> e { beFields = beFields e ++ [ (n', v) | (n, v) <- beFields p, Just n' <- [rename n]
                                                      , n' `notElem` map fst (beFields e) ] }
    where
        part = beType e `elem` ["inproceedings", "conference", "incollection", "inbook"]
        rename n
            | n == "title" = if part then Just "booktitle" else Nothing
            | n == "author" = if beType e == "inbook" then Just "author" else Nothing
            | n `elem` ["crossref", "pages", "chapter", "type", "key", "note", "annote", "abstract",
                        "keywords", "url", "doi", "booktitle", "number"] = Nothing
            | otherwise = Just n

-- | An entry as the line of a list of references.
entryPieces :: BibEntry -> [BibPiece]
entryPieces = entryPiecesIn []

-- | Like 'entryPieces', for an entry of a bibliography: the fields that it
-- gets by @crossref@ are there.
entryPiecesIn :: [BibEntry] -> BibEntry -> [BibPiece]
entryPiecesIn entries e0 = sentence (filter (not . null) groups) ++ link
    where
        e = resolveCrossref entries e0
        f n = plainValue (maybe "" id (lookup n (beFields e)))
        has n = not (null (f n))
        t = beType e
        who | has "author" = names (maybe "" id (lookup "author" (beFields e)))
            | has "editor" = names (maybe "" id (lookup "editor" (beFields e))) ++ " (ed.)"
            | otherwise    = ""
        year = f "year"
        title = f "title"
        text s = [ BText s | not (null s) ]
        pages = f "pages"
        groups = case t of
            "article" ->
                [ text who, text title
                , let journal = [ BEmph (f "journal") | has "journal" ]
                                ++ text (concat [ " " ++ f "volume" | has "volume" ]
                                         ++ concat [ "(" ++ f "number" ++ ")" | has "number" ]
                                         ++ concat [ ":" ++ pages | not (null pages) ])
                  in  if null journal then text year else journal ++ text (prefix ", " year) ]
            "book" ->
                [ text who, [ BEmph title | has "title" ], text (commaJoin [f "publisher", f "address", year]) ]
            _ | t `elem` ["inproceedings", "conference", "incollection", "inbook"] ->
                [ text who, text title
                , text "In " ++ [ BEmph (f "booktitle") | has "booktitle" ]
                    ++ text (prefix ", " (commaJoin [pages, f "publisher", year])) ]
            _ | t `elem` ["phdthesis", "mastersthesis"] ->
                [ text who, [ BEmph title | has "title" ]
                , text (commaJoin [if t == "phdthesis" then "PhD thesis" else "Master's thesis", f "school", year]) ]
            "techreport" ->
                [ text who, text title
                , text (commaJoin ["Technical Report" ++ concat [ " " ++ f "number" | has "number" ], f "institution", year]) ]
            _ -> [ text who, text title, text (f "howpublished"), text year ]
        commaJoin = intercalate ", " . filter (not . null)
        prefix p s = if null s then "" else p ++ s
        link = case (f "doi", f "url") of
            (d, _) | not (null d) -> [BText " ", BUrl ("https://doi.org/" ++ d)]
            (_, u) | not (null u) -> [BText " ", BUrl u]
            _ -> []
        -- the groups end with a full stop, and a title or name that has one
        sentence gs = concat (zipWith (\i g -> (if i > (0 :: Int) then [BText " "] else []) ++ end g) [0 ..] gs)
        end g = case reverse g of
            (BText s : r) | not (null s), last s `elem` ".?!" -> reverse (BText s : r)
            (BEmph s : r) | not (null s), last s `elem` ".?!" -> reverse (BEmph s : r)
            _ -> g ++ [BText "."]

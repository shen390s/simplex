{-# LANGUAGE Haskell2010 #-}
-- | Generated-input tests for the pure pipeline (lex -> parse -> toTeX).
--
-- Property: no input, however odd, makes the pipeline throw or hang.  The
-- generator mixes the control symbols of the language with punctuation that
-- the inline syntax treats specially, so it reaches rarely used paths.
--
-- Environment: @FUZZ_CASES@ (default 3000) and @FUZZ_SEED@ (default 1).
-- A failing input is shrunk line by line and printed.
module Main (main) where

import Prelude hiding (lex)

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Data.List (intercalate)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO
import System.Random
import System.Timeout (timeout)

import Simplex.ConfigData (defaultConfig, Config (..))
import Simplex.Parser (directivesOf, lex, lexLocated, parse)
import Simplex.ToTeX (directiveProblems, toTeX, warnings)

-- generator ------------------------------------------------------------

pick :: [a] -> StdGen -> (a, StdGen)
pick xs g = let (i, g') = randomR (0, length xs - 1) g in (xs !! i, g')

-- | The symbols that start a line and give it a meaning.
controls :: [String]
controls =
    [ "=", "==", "===", "!!", "!!!", ".", ":=", ":-", "*", "**", "+", "++", "-"
    , ":", "::", "->", ">", ">#", ">+", ">-", ">=", ">@", ">X", ">^", ">_", ">L2"
    , ".code", ".haskell", ".python", ".verbatim", ".table", ".math", ".latex"
    , ".comment", ".error", ".digraph", ".unknownblock", ".#", ".@", ".%", ".$", ".!"
    , "#include", "#image", "#code", "@title", "@cjk", "@fontsize", "@pagestyle"
    , "@language", "@css", "@filedepth", "@letter", "@preamble", "?", "~", "|", "%"
    ]

-- | Command words, which start a line without a symbol.
commands :: [String]
commands =
    [ "newpage", "vfill", "tableofcontents", "label", "image", "figure", "caption"
    , "columns", "endcolumns", "colbreak", "lipsum", "pagestyle", "ignore", "endignore"
    , "noinclude", "endnoinclude", "foo", "bold", "italic", "center", "reset"
    , "endfigure", "pagenumbering", "parindent", "parskip", "endnotes", "figures" ]

fragments :: [String]
fragments =
    [ "word", "text", "lorem", "ä", "ö", "中文", "x", "1", "2.5", "10pt", "http://a.b/c"
    , "*", "**", "_", "__", "$", "$$", "\\", "\\\\", "\\*", "\\_", "//", "///", "#", "##"
    , "@", "<", ">", "\\<", "\\(", "\\[", "\\{", "[", "]", "{", "}", "(", ")"
    , "%", "&", "~", "^", "|", "`", "'", "\"", "--", "---", "...", "\\-", "\\@", "\\#"
    , "!", "!#", "#!", "\t", "  ", "=>", "->", "<-", "::", ":=", "red", "L", "R", "C"
    , "\\ensuremath", "\\alpha", "alpha", "infty", "leq", "\\#bold#", "[http://x y]"
    , "\\<sec:a>", "\\(sec:a)", "{url text}", "$x^2_{i}$", "$", "^^", "_|_", "-->"
    ]

genFragments :: Int -> StdGen -> (String, StdGen)
genFragments 0 g = ("", g)
genFragments n g =
    let (f, g1) = pick fragments g
        (sep, g2) = pick ["", " ", " ", "  "] g1
        (rest, g3) = genFragments (n - 1) g2
    in (f ++ sep ++ rest, g3)

genLine :: StdGen -> (String, StdGen)
genLine g0 =
    let (kind, g1) = randomR (0 :: Int, 9) g0
    in case kind of
        0 -> ("", g1)                                   -- blank line
        1 -> let (c, g2) = pick commands g1
                 (n, g3) = randomR (0, 3) g2
                 (t, g4) = genFragments n g3
             in (c ++ " " ++ t, g4)
        2 -> let (c, g2) = pick controls g1             -- control with no text
             in (c, g2)
        3 -> let (n, g2) = randomR (1, 6) g1            -- continuation / indented
                 (t, g3) = genFragments n g2
             in ("    " ++ t, g3)
        4 -> let (n, g2) = randomR (1, 4) g1            -- no prefix: may start with
                 (t, g3) = genFragments n g2            -- a non-ASCII character
             in (t, g3)
        _ -> let (c, g2) = pick controls g1
                 (n, g3) = randomR (0, 6) g2
                 (t, g4) = genFragments n g3
                 (sp, g5) = pick [" ", "  ", "   ", "\t", ""] g4
             in (c ++ sp ++ t, g5)

genDoc :: StdGen -> String
genDoc g0 =
    let (n, g1) = randomR (1, 14) g0
        go 0 _ = []
        go k g = let (l, g') = genLine g in l : go (k - 1 :: Int) g'
        ls = go n g1
        (eol, _) = pick ["\n", "\n", "\r\n"] g0
    in intercalate eol ls ++ (if n `mod` 3 == 0 then "" else "\n")

-- checking -------------------------------------------------------------

-- | Runs the whole pure pipeline and forces everything it produces.
pipeline :: Config -> String -> Int
pipeline cfg s =
    let doc = parse (lex s)
        out = toTeX cfg doc
    in length out + length (show (warnings doc))
       + length (show (directiveProblems (directivesOf (lexLocated "" s))))

data Verdict = Fine | Threw String | Hung
    deriving (Eq, Show)

check :: Config -> String -> IO Verdict
check cfg s = do
    r <- timeout 3000000 (try (evaluate (pipeline cfg s)))
    return $ case r of
        Nothing                          -> Hung
        Just (Left e)                    -> Threw (firstLine (show (e :: SomeException)))
        Just (Right _)                   -> Fine
  where firstLine = takeWhile (/= '\n')

bad :: Verdict -> Bool
bad Fine = False
bad _    = True

-- | Drops lines (and then characters of the remaining lines) while the input
-- keeps failing in the same way.
shrink :: Config -> Verdict -> String -> IO String
shrink cfg v s = do
    let ls = lines s
        candidates = [ unlines (take i ls ++ drop (i + 1) ls) | i <- [0 .. length ls - 1] ]
    firstBad candidates
  where
    firstBad [] = return s
    firstBad (c:cs) = do
        v' <- check cfg c
        if v' == v && not (null c) then shrink cfg v c else firstBad cs

main :: IO ()
main = do
    hSetEncoding stdout utf8
    cases <- fmap (maybe 3000 read) (lookupEnv "FUZZ_CASES")
    seed  <- fmap (maybe 1 read) (lookupEnv "FUZZ_SEED")
    let gens = take cases (iterate (snd . split) (mkStdGen seed))
        configs = [defaultConfig, defaultConfig { oHtml = True }]
    failures <- fmap concat $ mapM (\(i, g) -> do
            let doc = genDoc g
                cfg = configs !! (i `mod` length configs)
            v <- check cfg doc
            if bad v then do
                small <- shrink cfg v doc
                return [(i, v, small)]
            else return []) (zip [0 :: Int ..] gens)
    putStrLn ("fuzz: " ++ show cases ++ " documents, seed " ++ show seed
              ++ ", " ++ show (length failures) ++ " failing")
    -- report each distinct failure once
    let distinct = dedupe [] failures
        dedupe _ [] = []
        dedupe seen ((i, v, s):rest)
            | v `elem` seen = dedupe seen rest
            | otherwise     = (i, v, s) : dedupe (v : seen) rest
    mapM_ (\(i, v, s) -> do
              putStrLn ("--- case " ++ show i ++ ": " ++ show v)
              putStrLn (show s)) distinct
    unless (null failures) exitFailure

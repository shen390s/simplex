{-# LANGUAGE Haskell2010 #-}
-- | Generated-input tests for the pure pipeline (lex -> parse -> toTeX).
--
-- Property: no input, however odd, makes the pipeline throw or hang.  The
-- generator mixes the control symbols of the language with punctuation that
-- the inline syntax treats specially, so it reaches rarely used paths.
--
-- Three more parts go beyond the pure pipeline:
--
-- * the include loader on random file trees (missing files, cycles, deep
--   chains, @ignore@ / @noinclude@ regions);
-- * the ASCII table converter on random input;
-- * the diagram renderers when the external tool is missing, fails, prints
--   junk, or produces nothing.
--
-- Environment: @FUZZ_CASES@ (default 3000) and @FUZZ_SEED@ (default 1).
-- A failing input of the pipeline part is shrunk line by line and printed.
module Main (main) where

import Prelude hiding (lex)

import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (forM, forM_, unless)
import Data.List (intercalate)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO
import System.Random
import System.Timeout (timeout)

import Simplex.CmdLineOpts (Opts (..), defOpts)
import Simplex.Config (isReserved)
import Simplex.ConfigData (defaultConfig, Config (..))
import Simplex.Parser
import Simplex.Specials (processSpecials, newSpec)
import Simplex.Table (mkAsciiTable, mkTable)
import Simplex.ToTeX (directiveProblems, toTeX, warnings)
import Simplex.Backend (renderDocument)
import Simplex.Backend.HTML (htmlBackend)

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
        html = renderDocument htmlBackend cfg doc
    in length out + length html + length (show (warnings doc))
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

pipelineMain :: Int -> Int -> IO Bool
pipelineMain cases seed = do
    let gens = take cases (iterate (snd . split) (mkStdGen seed))
        configs = [defaultConfig, defaultConfig { oLwarp = True }]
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
    return (null failures)

-- shared ---------------------------------------------------------------

report :: Show a => String -> Int -> [(a, String)] -> IO Bool
report name cases bads = do
    putStrLn ("fuzz " ++ name ++ ": " ++ show cases ++ " cases, "
              ++ show (length bads) ++ " failing")
    mapM_ (\(i, why) -> putStrLn ("--- " ++ why ++ "\n" ++ show i)) (take 3 bads)
    return (null bads)

-- | Runs the action with a time limit and turns an exception or a timeout
-- into a message.
guarded :: IO a -> IO (Maybe String)
guarded act = do
    r <- timeout 10000000 (try (act >>= evaluate))
    return $ case r of
        Nothing -> Just "hang"
        Just (Left e) -> Just (takeWhile (/= '\n') (show (e :: SomeException)))
        Just (Right _) -> Nothing

-- | A fresh scratch directory, removed afterwards.
withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch name act = do
    tmp <- getTemporaryDirectory
    let dir = tmp ++ "/simplex-fuzz-" ++ name
    bracket (clean dir >> createDirectoryIfMissing True dir >> return dir) clean act
  where
    clean d = do
        e <- doesDirectoryExist d
        if e then removeDirectoryRecursive d else return ()

-- ASCII tables ---------------------------------------------------------

tableChars :: String
tableChars = "+-=|| |  \t\\&%_#abc1\228\20013"

genTableText :: StdGen -> String
genTableText g0 =
    let (n, g1) = randomR (0 :: Int, 8) g0
        go 0 _ = []
        go k g = let (len, g') = randomR (0 :: Int, 14) g
                     (l, g'') = chars len g'
                 in l : go (k - 1 :: Int) g''
        chars 0 g = ("", g)
        chars k g = let (c, g') = pick tableChars g
                        (r, g'') = chars (k - 1 :: Int) g'
                    in (c : r, g'')
    in intercalate "\n" (go n g1)

checkTables :: Int -> StdGen -> IO Bool
checkTables cases g0 = do
    let gens = take cases (iterate (snd . split) g0)
    bads <- fmap concat $ forM gens $ \g -> do
        let t = genTableText g
        why <- guarded (return $! length (mkTable (mkAsciiTable t)))
        return [ (t, w) | Just w <- [why] ]
    report "tables" cases bads

-- include trees --------------------------------------------------------

-- | A random set of files @f0.simplex .. f(n-1).simplex@ (odd ones in a
-- subdirectory) whose lines include each other, some of them missing.  The
-- first file is the root.
genTree :: FilePath -> StdGen -> [(FilePath, String)]
genTree dir g0 =
    let (n, g1) = randomR (1 :: Int, 6) g0
        nameOf i = dir ++ (if odd i then "/sub/" else "/") ++ "f" ++ show i ++ ".simplex"
        target g = let (k, g') = randomR (0 :: Int, n + 1) g   -- n, n+1 do not exist
                   in (nameOf k, g')
        line g = let (k, g') = randomR (0 :: Int, 9) g
                     withTarget f = let (t, g'') = target g' in (f t, g'')
                 in case k of
                     0 -> withTarget ("#include " ++)
                     1 -> withTarget (\t -> "#include <" ++ t ++ ">")
                     2 -> withTarget (\t -> "#include \"" ++ t ++ "\"  ")
                     3 -> ("noinclude", g')
                     4 -> ("endnoinclude", g')
                     5 -> ("ignore", g')
                     6 -> ("endignore", g')
                     7 -> withTarget ("#image " ++)
                     8 -> ("#include", g')
                     _ -> ("some text", g')
        lines' 0 g = ([], g)
        lines' j g = let (l, g') = line g
                         (r, g'') = lines' (j - 1 :: Int) g'
                     in (l : r, g'')
        file g = let (m, g') = randomR (0 :: Int, 6) g
                     (ls, g'') = lines' m g'
                 in (intercalate "\n\n" ls ++ "\n", g'')
        build [] _ = []
        build (i:is) g = let (c, g') = file g in (nameOf i, c) : build is g'
    in build [0 .. n - 1] g1

checkIncludes :: Config -> Int -> StdGen -> IO Bool
checkIncludes cfg cases g0 = withScratch "include" $ \dir -> do
    createDirectoryIfMissing True (dir ++ "/sub")
    let gens = take cases (iterate (snd . split) g0)
    bads <- fmap concat $ forM gens $ \g -> do
        let tree = genTree dir g
            root = dir ++ "/f0.simplex"
        forM_ tree $ \(f, c) -> writeFile f c
        why <- guarded $ do
            src <- readFile root
            toks <- loadIncludesFrom (MacroEnv isReserved "latex") root (lexLocated root src)
            let (doc, _) = parseLocated toks
            return $! length (toTeX cfg doc)
        return [ (tree, w) | Just w <- [why] ]
    report "includes" cases bads

-- diagram tools --------------------------------------------------------

blockNames :: [String]
blockNames = [ "digraph", "graph", "neato", "dot", "gnuplot", "mermaid", "ditaa", "plantuml" ]

-- | Fake tools: absent, an empty command, one that fails, one that fails
-- noisily with binary output, one that succeeds and produces nothing.
fakeTools :: FilePath -> IO [String]
fakeTools dir = do
    let mk name body = do
            let f = dir ++ "/" ++ name
            writeFile f ("#!/bin/sh\n" ++ body ++ "\n")
            p <- getPermissions f
            setPermissions f (setOwnerExecutable True p)
            return f
    failing <- mk "fail" "exit 1"
    noisy <- mk "noisy" "echo junk; echo more >&2; head -c 3000 /dev/urandom; exit 3"
    quiet <- mk "quiet" "exit 0"
    return [ dir ++ "/does-not-exist", "", failing, noisy, quiet ]

-- | Whatever the tool does, the block is replaced by exactly one block and
-- nothing is thrown.
checkSpecials :: Int -> StdGen -> IO Bool
checkSpecials cases g0 = withScratch "specials" $ \dir -> do
    tools <- fakeTools dir
    old <- getCurrentDirectory
    setCurrentDirectory dir
    let gens = take cases (iterate (snd . split) g0)
    bads <- fmap concat $ forM gens $ \g -> do
        let (b, g1) = pick blockNames g
            (t, g2) = pick tools g1
            (text, _) = genFragments 4 g2
            opts = defOpts { optGraphviz = t, optJava = t, optGnuplot = t
                           , optMermaid = t, optDitaa = t, optPlantUML = t }
            doc = Document [BParagraph "a", BVerbatim b text, BParagraph "z"] []
        why <- guarded $ do
            (_, Document bs _) <- processSpecials opts newSpec doc
            return $! if length bs == 3 then 0 else error "block count changed"
        return [ ((b, t, text), w) | Just w <- [why] ]
    setCurrentDirectory old
    report "specials" cases bads

main :: IO ()
main = do
    hSetEncoding stdout utf8
    cases <- fmap (maybe 3000 read) (lookupEnv "FUZZ_CASES")
    seed  <- fmap (maybe 1 read) (lookupEnv "FUZZ_SEED")
    let (g1, rest) = split (mkStdGen (seed + 1000))
        (g2, g3) = split rest
    ok1 <- pipelineMain cases seed
    ok2 <- checkTables cases g1
    ok3 <- checkIncludes defaultConfig (max 1 (cases `div` 10)) g2
    ok4 <- checkSpecials (max 1 (cases `div` 30)) g3
    unless (and [ok1, ok2, ok3, ok4]) exitFailure

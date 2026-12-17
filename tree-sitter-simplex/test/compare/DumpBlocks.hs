{-# LANGUAGE Haskell2010 #-}
-- | Prints the top-level blocks of Simplex files as the Haskell parser sees
-- them, one per line: @file:line kind@.  Includes are not loaded, so the
-- parser sees exactly the text of the file.  The tree-sitter grammar is
-- compared against this output by @compare.py@.
--
-- Build and run from the repository root:
--
-- > ghc -isrc -outputdir /tmp/dump -o /tmp/dump/DumpBlocks \
-- >     tree-sitter-simplex/test/compare/DumpBlocks.hs
-- > /tmp/dump/DumpBlocks file.simplex ...
module Main (main) where

import Prelude hiding (lex)

import System.Environment (getArgs)
import System.IO

import Simplex.Parser

-- | The kind of a block, named like the tree-sitter node that should match it.
kind :: Block -> String
kind b = case b of
    BParagraph _      -> "paragraph"
    BSection _        -> "heading"
    BSubsection _     -> "heading"
    BSubsubsection _  -> "heading"
    BChapter _        -> "heading"
    BPart _           -> "heading"
    BDefine _ _       -> "define"
    BRemark _ _       -> "remark"
    BVerbatim _ _     -> "verbatim"
    BImport _ _       -> "include"
    BAdvise _         -> "advise"
    BItems (Items Itemize _)   -> "itemize"
    BItems (Items Enumerate _) -> "enumerate"
    BItems (Item _)   -> "itemize"
    BDescription _    -> "description"
    BDescribeItems _  -> "describe_items"
    BLine             -> "rule"
    BTable _          -> "table"
    BCommand _ _      -> "command"
    BAny c _
        | c `elem` ["=>", "<=", "<=>", "=!>", "<!=", "<!>"] -> "arrow"
        | c == "%"                                          -> "comment"
        | take 1 c == "#"                                   -> "include"
        | otherwise                                         -> "unknown"

dump :: FilePath -> IO ()
dump file = do
    h <- openFile file ReadMode
    hSetEncoding h utf8
    s <- hGetContents h
    let (Document blocks _props, positions) = parseLocated (lexLocated file s)
    mapM_ (\(Pos _ l, b) -> putStrLn (file ++ ":" ++ show l ++ " " ++ kind b))
          (zip positions blocks)
    hClose h

main :: IO ()
main = do
    hSetEncoding stdout utf8
    getArgs >>= mapM_ dump

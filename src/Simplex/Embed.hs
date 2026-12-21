{-# LANGUAGE Haskell2010 #-}

-- | Images in HTML output: checking that the files are there and, when the
-- document asks for it (@embedimages), putting them into the page as
-- @data:@ addresses, so that the HTML is one file that can be moved around.
module Simplex.Embed (
        embedImages, dataUri, base64
    ) where

import Simplex.Parser

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import Control.Exception (IOException, try)
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)

-- | Goes through the blocks of a document: replaces the file name of every
-- @image@ command by an address with the contents of the file (when asked
-- to), and tells which images are not there or cannot be embedded.
-- The problems come with the index of the block.  Names that are addresses
-- (@http://...@) are left alone.
embedImages :: Bool -> [Block] -> IO ([Block], [(Int, String)])
embedImages embed blocks = do
    rs <- mapM one (zip [0 ..] blocks)
    return (map fst rs, concatMap snd rs)
    where
        one (i, b@(BCommand "image" (p : rest)))
            | isAddress p = return (b, [])
            | not embed = do
                there <- doesFileExist p
                return (b, [ (i, missing p) | not there ])
            | otherwise = do
                r <- try (B.readFile p) :: IO (Either IOException B.ByteString)
                return $ case r of
                    Left _   -> (b, [(i, missing p)])
                    Right bs -> case dataUri p bs of
                        Just u  -> (BCommand "image" (u : rest), [])
                        Nothing -> (b, [(i, "image `" ++ p ++ "' cannot be embedded (only png, jpg, gif, svg and webp can); it is linked")])
        one (_, b) = return (b, [])

        missing p = "image `" ++ p ++ "' not found"
        isAddress p = any (`isPrefixOf` p) ["http://", "https://", "data:"]

-- | The @data:@ address of a file with the given name and contents, if it is
-- a kind of image a page can show.
dataUri :: FilePath -> B.ByteString -> Maybe String
dataUri name bytes = fmap (\mime -> "data:" ++ mime ++ ";base64," ++ base64 bytes) mime'
    where
        mime' = lookup (map toLower (drop 1 (takeExtension name)))
            [ ("png", "image/png"), ("jpg", "image/jpeg"), ("jpeg", "image/jpeg")
            , ("gif", "image/gif"), ("svg", "image/svg+xml"), ("webp", "image/webp") ]

-- | The bytes in Base64 (RFC 4648), with padding.
base64 :: B.ByteString -> String
base64 = go . B.unpack
    where
        go (a : b : c : rest) =
            let n = w a `shiftL` 16 .|. w b `shiftL` 8 .|. w c
            in  [ch (n `shiftR` 18), ch (n `shiftR` 12), ch (n `shiftR` 6), ch n] ++ go rest
        go [a, b] =
            let n = w a `shiftL` 16 .|. w b `shiftL` 8
            in  [ch (n `shiftR` 18), ch (n `shiftR` 12), ch (n `shiftR` 6), '=']
        go [a] =
            let n = w a `shiftL` 16
            in  [ch (n `shiftR` 18), ch (n `shiftR` 12), '=', '=']
        go [] = []

        w :: Word8 -> Int
        w = fromIntegral
        ch n = BC.index alphabet (n .&. 63)
        alphabet = BC.pack (['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "+/")

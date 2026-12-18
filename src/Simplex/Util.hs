{-# LANGUAGE Haskell2010 #-}

module Simplex.Util (
    when', ifElse, tail', tail'',
    skipOneSpace, (^=), units, isValidLength, readNat,
    removeIfExists, isLeft, isRight,
    getModificationTime', exec) where

import Data.Char (isDigit)
import Data.List (stripPrefix)
import Data.Maybe

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.DeepSeq (rnf)
import Control.Exception
import Control.Monad
import Data.Time
import System.Directory
import System.Exit
import System.IO
import System.Process

--  common tex units

units :: [String]
units = ["pt", "mm", "cm", "in", "ex", "em",
         "bp", "pc", "dd", "cc", "sp"]


--  numbers

-- | Reads a whole number written in decimal digits (at most 9, no sign, no
-- spaces).  Unlike @read@ it never fails with an exception.
readNat :: String -> Maybe Int
readNat s
    | not (null s) && length s <= 9 && all isDigit s = Just (read s)
    | otherwise = Nothing

--  tex lengths

-- | Whether a string is a TeX length such as @1.5em@ or a rubber length such
-- as @1pt plus 2pt minus 3pt@.  Only the units in 'units' are accepted.
isValidLength :: String -> Bool
isValidLength s = case unit s of
    Nothing -> False
    Just r  -> spaces r || maybe False spaces (rubber r)
    where
        spaces = all (== ' ')

        rubber r = do
            r1 <- keyword "plus" r
            r2 <- unit r1
            r3 <- keyword "minus" r2
            unit r3

        -- at least one space, the keyword, at least one space
        keyword w r =
            let r1 = dropWhile (== ' ') r
            in  if length r1 == length r then Nothing else do
                    r2 <- stripPrefix w r1
                    let r3 = dropWhile (== ' ') r2
                    if length r3 == length r2 then Nothing else Just r3

        unit r = number r >>= \r1 -> listToMaybe (mapMaybe (`stripPrefix` r1) units)

        number r = case span isDigit r of
            ([], '.':r1) -> digits r1
            ([], _)      -> Nothing
            (_, '.':r1)  -> Just (maybe ('.':r1) id (digits r1))
            (_, r1)      -> Just r1

        digits r = case span isDigit r of
            ([], _) -> Nothing
            (_, r1) -> Just r1

(^=) :: String -> String -> Bool
_s ^= [] = True
(s:ss) ^= (x:xs)
    | s == x = ss ^= xs
_ ^= _ = False


--  control flow

when' :: Bool -> [a] -> [a]
when' True x = x
when' False _ = []

ifElse :: Bool -> a -> a -> a
ifElse True x _ = x
ifElse _    _ y = y

--  convenience functions for list processing

-- | like @tail@, but returns the empty list for the empty list.
tail' :: [a] -> [a]
tail' [] = []
tail' (_:xs) = xs

-- | same as `tail' . tail'`
tail'' :: [a] -> [a]
tail'' [] = []
tail'' xs = tail' $ tail' xs

skipOneSpace :: String -> String
skipOneSpace (' ':xs) = xs
skipOneSpace s = s

--  file handling

removeIfExists :: String -> IO ()
removeIfExists file = do
    exists <- doesFileExist file
    when exists (removeFile file)

getModificationTime' :: FilePath -> IO UTCTime
getModificationTime' file = do
    exists <- doesFileExist file
    if exists then getModificationTime file
              else return $ UTCTime (ModifiedJulianDay 0) (secondsToDiffTime 0)

--  process execution

exec :: Bool -> String -> [String]
     -> IO (Either (Int, String) String)

exec True cmd args = do
    r <- try $ rawSystem cmd args
    return $ either (\e -> Left (127, show (e :: IOException))) handle r
        where
            handle (ExitFailure 127) = Left  (127, cmd ++ ": command not found")
            handle (ExitFailure exc) = Left  (exc, "")
            handle ExitSuccess       = Right ""

exec _ cmd args = do
    r <- try $ readProcessRobust cmd args
    return $ either (\e -> Left (127, show (e :: IOException))) handle r
        where
            handle (ExitFailure 127, _out, _err) = Left  (127, cmd ++ ": command not found")
            handle (ExitFailure exc, out, err) = Left  (exc, out ++ err)
            handle (ExitSuccess,     out, err) = Right $ out ++ err

-- | Like @readProcessWithExitCode@, but decodes the child's stdout/stderr with
-- a UTF-8 decoder that ignores (rather than crashes on) invalid byte
-- sequences.  External tools such as @pdflatex@/@xelatex@ and the diagram
-- renderers may emit log output that is not valid UTF-8 (especially with
-- @\@cjk@ documents); the default lazy @hGetContents@ used by
-- @readProcessWithExitCode@ throws
-- "hGetContents: invalid argument (cannot decode byte sequence ...)" on such
-- output.  Reading the pipes with a non-failing encoding avoids that.
readProcessRobust :: String -> [String] -> IO (ExitCode, String, String)
readProcessRobust cmd args = do
    -- "UTF-8//IGNORE" drops undecodable bytes instead of raising an error.
    enc <- mkTextEncoding "UTF-8//IGNORE"
    (mIn, Just hOut, Just hErr, ph) <- createProcess (proc cmd args)
        { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
    -- Nothing is ever sent to the child.  Closing its stdin makes a tool that
    -- stops to ask a question (LaTeX does this after an error unless it runs
    -- in nonstop mode) fail at once instead of waiting forever.
    maybe (return ()) hClose mIn
    hSetEncoding hOut enc
    hSetEncoding hErr enc
    outVar <- newEmptyMVar
    errVar <- newEmptyMVar
    let slurp h var = forkIO $ do
            s <- hGetContents h
            _ <- evaluate (rnf s)
            putMVar var s
    _ <- slurp hOut outVar
    _ <- slurp hErr errVar
    out <- takeMVar outVar
    err <- takeMVar errVar
    ec  <- waitForProcess ph
    return (ec, out, err)

--  either utilities

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False


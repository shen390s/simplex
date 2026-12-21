{-# LANGUAGE Haskell2010 #-}

-- | Commands of the user: names of verbatim blocks (@.name@) that are
-- rendered to an image by an external program.  They are listed in a file of
-- the user (not in the document), so a document can only use the programs
-- that its reader has chosen to allow.  The programs are run directly, never
-- through a shell, and the text of the block only reaches the program as the
-- content of a file.
--
-- A command makes an image (@out=png@, @jpg@, @jpeg@ or @pdf@) or text:
-- @out=simplex@ gives text that is read as part of the document in place of
-- the block, @out=verbatim@ text that is shown as it is.
--
-- One command per line (empty lines and lines that start with @#@ are
-- ignored):
--
-- > name [out=png] [src=txt] [cache=yes] program argument...
--
-- @{in}@ in an argument is the file with the text of the block, @{out}@ the
-- file that the program makes.  Both must be used.  Arguments can be put in
-- single or double quotes.
module Simplex.UserCommands (
        UserCommand (..), UserOutput (..), parseUserCommands, loadUserCommands, defaultCommandsFile,
        outputFormats
    ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM)
import Data.Char (isAlphaNum, isAscii, isDigit, isLower, isSpace)
import Data.List (isInfixOf, sort)
import System.Directory (XdgDirectory (..), doesDirectoryExist, doesFileExist, getDirectoryContents, getXdgDirectory)
import System.FilePath ((</>))

-- | What a command makes.
data UserOutput = ImageOut | SimplexOut | VerbatimOut
    deriving (Eq, Show)

data UserCommand = UserCommand {
        ucName   :: String
        -- ^ the name of the block
    ,   ucSrcExt :: String
        -- ^ extension of the file with the text, with the dot
    ,   ucOutExt :: String
        -- ^ extension of the file that the program makes, with the dot
    ,   ucOutput :: UserOutput
        -- ^ whether that is an image or text
    ,   ucCache  :: Bool
        -- ^ whether the image depends on the text alone
    ,   ucArgv   :: [String]
        -- ^ the program and its arguments, with @{in}@ and @{out}@
    }
    deriving (Eq, Show)

-- | The formats that a command can make: images, and text (read as part of
-- the document, or shown as it is).
outputFormats :: [String]
outputFormats = ["png", "jpg", "jpeg", "pdf", "simplex", "verbatim"]

-- | Where the commands of the user are: @commands@ in the folder of the
-- configuration of simplex (@~/.config/simplex@ unless @XDG_CONFIG_HOME@ says
-- otherwise).
defaultCommandsFile :: IO FilePath
defaultCommandsFile = fmap (</> "commands") (getXdgDirectory XdgConfig "simplex")

-- | Reads the commands from the given file or folder, or else from the
-- default ones: the file @commands@ and the folder @commands.d@ of the
-- configuration folder (which need not exist).  The files of a folder are
-- read in the order of their names, except those that start with a dot or
-- end with a tilde.  Gives the problems found, as lines to show, and the
-- commands that are right.  A name that is defined twice (also in two files)
-- is used as it is in the first place.  The first argument tells which names
-- cannot be used (those of blocks that exist).
loadUserCommands :: (String -> Bool) -> Maybe FilePath -> IO ([String], [UserCommand])
loadUserCommands reserved given = do
    (missing, files) <- case given of
        Just path -> do
            fs <- filesAt path
            return ([ path ++ ": no such file or folder" | null fs ], fs)
        Nothing -> do
            base <- getXdgDirectory XdgConfig "simplex"
            fs <- mapM (filesAt . (base </>)) ["commands", "commands.d"]
            return ([], concat fs)
    parts <- mapM readOne files
    let (errs, cmds) = merge [] parts
    return (missing ++ errs, cmds)
    where
        -- the files that a path stands for: itself, or those in it
        filesAt path = do
            isDir <- doesDirectoryExist path
            isFile <- doesFileExist path
            if isDir
                then do names <- fmap (either (const []) id)
                                      (try (getDirectoryContents path) :: IO (Either IOException [FilePath]))
                        let wanted n = take 1 n /= "." && take 1 (reverse n) /= "~"
                        keep <- filterM (doesFileExist . (path </>)) (sort (filter wanted names))
                        return (map (path </>) keep)
                else return [ path | isFile ]
        readOne file = do
            r <- try (readFile file >>= \s -> length s `seq` return s)
            return $ case r of
                Left e  -> (file, ([file ++ ": " ++ show (e :: IOException)], []))
                Right s -> let (errs, cmds) = parseUserCommands reserved s
                           in  (file, ([ file ++ ":" ++ e | e <- errs ], cmds))
        -- a name that an earlier file defined is not defined again
        merge _ [] = ([], [])
        merge seen ((file, (errs, cmds)) : rest) =
            let (old, new) = partitionBy seen cmds
                dups = [ file ++ ": `" ++ ucName c ++ "' is already defined in " ++ f | (c, f) <- old ]
                seen' = seen ++ [ (ucName c, file) | c <- new ]
                (errs', cmds') = merge seen' rest
            in  (errs ++ dups ++ errs', new ++ cmds')
        partitionBy seen cmds =
            ( [ (c, f) | c <- cmds, Just f <- [lookup (ucName c) seen] ]
            , [ c | c <- cmds, lookup (ucName c) seen == Nothing ] )

-- | Parses the text of a file of commands.  A problem is a line number and
-- a message (@"3: ..."@); the lines with a problem are left out.
parseUserCommands :: (String -> Bool) -> String -> ([String], [UserCommand])
parseUserCommands reserved text = (errs, cmds)
    where
        results = [ (n, parseLine l) | (n, l) <- zip [1 :: Int ..] (lines text), significant l ]
        significant l = not (all isSpace l) && take 1 (dropWhile isSpace l) /= "#"
        parseLine l = splitWords l >>= command
        -- a name is used once: the first line that has it counts
        checked = go [] results
        go _ [] = []
        go seen ((n, Right c) : rest)
            | ucName c `elem` seen = (n, Left ("`" ++ ucName c ++ "' is defined twice")) : go seen rest
            | otherwise            = (n, Right c) : go (ucName c : seen) rest
        go seen ((n, Left e) : rest) = (n, Left e) : go seen rest
        errs = [ show n ++ ": " ++ e | (n, Left e) <- checked ]
        cmds = [ c | (_, Right c) <- checked ]

        command [] = Left "empty"
        command (name : rest)
            | not (validName name)
                = Left ("`" ++ name ++ "' cannot be the name of a command (lowercase letters, digits and -)")
            | reserved name
                = Left ("`" ++ name ++ "' is the name of a block of simplex")
            | otherwise = do
                let (options, argv) = span isOption rest
                opts <- mapM option options
                let out   = lastOr "png" [ v | ("out", v) <- opts ]
                    src   = lastOr "txt" [ v | ("src", v) <- opts ]
                    cache = lastOr "yes" [ v | ("cache", v) <- opts ]
                case () of
                    _ | out `notElem` outputFormats
                          -> Left ("out=" ++ out ++ ": expected one of " ++ unwords outputFormats)
                      | null src || not (all isAlphaNum src)
                          -> Left ("src=" ++ src ++ ": expected letters and digits")
                      | cache `notElem` ["yes", "no"]
                          -> Left ("cache=" ++ cache ++ ": expected yes or no")
                      | null argv
                          -> Left ("`" ++ name ++ "' has no program")
                      | any (`isInfixOf` concat (take 1 argv)) ["{in}", "{out}"]
                          -> Left "the program itself cannot be {in} or {out}"
                      | not (any ("{in}" `isInfixOf`) (drop 1 argv))
                          -> Left "no argument has {in} (the file with the text of the block)"
                      | not (any ("{out}" `isInfixOf`) (drop 1 argv))
                          -> Left "no argument has {out} (the file that the program makes)"
                      | otherwise
                          -> Right (UserCommand name ('.' : src) (outExt out) (outputOf out) (cache == "yes") argv)

        outputOf o = case o of { "simplex" -> SimplexOut; "verbatim" -> VerbatimOut; _ -> ImageOut }
        outExt o = if outputOf o == ImageOut then '.' : o else ".out"

        validName n = case n of
            (c : cs) -> isLower c && isAscii c && all (\x -> isAscii x && (isLower x || isDigit x || x == '-')) cs
            []       -> False
        -- the options that come before the program
        isOption w = takeWhile (/= '=') w `elem` ["out", "src", "cache"] && '=' `elem` w
        option w = let (k, v) = break (== '=') w in Right (k, drop 1 v)
        lastOr d xs = if null xs then d else last xs

-- | Splits a line into words.  Single quotes keep everything, double quotes
-- keep everything but @\\\"@ and @\\\\@.
splitWords :: String -> Either String [String]
splitWords = go
    where
        go s = case dropWhile isSpace s of
            []  -> Right []
            s'  -> do (w, rest) <- word s' ""
                      ws <- go rest
                      return (w : ws)
        word [] acc = Right (reverse acc, [])
        word (c : cs) acc
            | isSpace c = Right (reverse acc, c : cs)
            | c == '\'' = let (q, rest) = break (== '\'') cs
                          in case rest of
                               [] -> Left "a quote is not closed"
                               (_ : r) -> word r (reverse q ++ acc)
            | c == '"'  = dq cs acc
            | otherwise = word cs (c : acc)
        dq [] _ = Left "a quote is not closed"
        dq ('"' : r) acc = word r acc
        dq ('\\' : x : r) acc | x `elem` "\"\\" = dq r (x : acc)
        dq (x : r) acc = dq r (x : acc)

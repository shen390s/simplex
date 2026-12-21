{-# LANGUAGE Haskell2010 #-}

-- | Rendering of diagram and plot blocks (@.digraph@, @.gnuplot@, ...) by
-- external tools.  Each supported block is described by a 'Renderer'; adding
-- a new tool means adding one entry to 'renderers'.
--
-- The images are kept in a cache directory under a name that depends on the
-- tool and the text of the block, so a block that did not change is not
-- rendered again (which is what makes @--watch@ quick).
module Simplex.Specials (
        processSpecials,
        newSpec, Spec(..),
        Renderer(..), Plan(..), renderers, rendererFor, rendererIn, renderersIn, userRenderer, plan, stemFor,
        processTextCommands, processTextCommandsWith,
        pruneCache, cacheMaxAgeDays
    ) where

import Simplex.CmdLineOpts
import Simplex.Parser
import Simplex.UserCommands (UserCommand (..), UserOutput (..))
import Simplex.Util

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Bits (xor)
import Data.List (intercalate, isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist,
                         getDirectoryContents, getModificationTime, removeFile, renameFile,
                         setModificationTime)
import System.FilePath ((</>), normalise, takeFileName)

data Spec = Spec {
        sRemoveFiles :: [String]
    }

newSpec = Spec {
        sRemoveFiles = []
    }

-- | How to turn the text of a verbatim block into an image.
data Renderer = Renderer {
        rBlock   :: String
        -- ^ name of the block, as in @.digraph@
    ,   rLabel   :: String
        -- ^ tool name used in error messages
    ,   rSrcExt  :: String
        -- ^ extension of the file handed to the tool
    ,   rOutExt  :: String
        -- ^ extension of the image the tool produces
    ,   rCacheable :: Bool
        -- ^ whether the image depends on the text of the block alone.  A
        -- gnuplot script can read data files, which the text does not tell.
    ,   rText    :: Maybe UserOutput
        -- ^ for a command of the user that makes text: what the text is
    ,   rKey     :: String
        -- ^ what else the image depends on (for a command of the user: the
        -- command), so that the image is made again when that changes.  Empty
        -- for the tools of simplex.
    ,   rSource  :: String -> String -> String
        -- ^ @rSource base text@ is the content of the source file
    ,   rCommand :: Opts -> FilePath -> FilePath -> (String, [String])
        -- ^ @rCommand opts src out@ is the executable and its arguments
    }

-- | Everything needed to render one block, without doing any I/O.
data Plan = Plan {
        planSource  :: (FilePath, String)
    ,   planCommand :: (String, [String])
    ,   planOutput  :: FilePath
    }
    deriving (Eq, Show)

graphviz :: String -> String -> String -> Renderer
graphviz block engine kind = Renderer {
        rBlock   = block
    ,   rLabel   = "Graphviz"
    ,   rSrcExt  = ".dot"
    ,   rOutExt  = ".jpeg"
    ,   rCacheable = True
    ,   rText    = Nothing
    ,   rKey     = ""
    ,   rSource  = \_ c -> if null kind then c else kind ++ " G {\n" ++ c ++ "\n}\n"
    ,   rCommand = \o src out ->
            (optGraphviz o, ["-Tjpeg", "-K" ++ engine, src, "-o" ++ out])
    }

renderers :: [Renderer]
renderers = [
        graphviz "digraph" "dot"   "digraph"
    ,   graphviz "graph"   "neato" "graph"
    ,   graphviz "neato"   "neato" ""
    ,   graphviz "dot"     "dot"   ""

    ,   Renderer {
            rBlock   = "gnuplot"
        ,   rLabel   = "Gnuplot"
        ,   rSrcExt  = ".gp"
        ,   rOutExt  = ".jpeg"
        ,   rCacheable = False
        ,   rText    = Nothing
        ,   rKey     = ""
        ,   rSource  = \base c ->
                "set terminal jpeg\n" ++ "set output \"" ++ base ++ ".jpeg\"\n" ++ c ++ "\n"
        ,   rCommand = \o src _ -> (optGnuplot o, [src])
        }

    ,   Renderer {
            rBlock   = "mermaid"
        ,   rLabel   = "Mermaid"
        ,   rSrcExt  = ".mmd"
        ,   rOutExt  = ".png"
        ,   rCacheable = True
        ,   rText    = Nothing
        ,   rKey     = ""
        ,   rSource  = \_ c -> c ++ "\n"
        ,   rCommand = \o src out -> (optMermaid o, ["-i", src, "-o", out])
        }

    ,   Renderer {
            rBlock   = "ditaa"
        ,   rLabel   = "ditaa"
        ,   rSrcExt  = ".ditaa"
        ,   rOutExt  = ".png"
        ,   rCacheable = True
        ,   rText    = Nothing
        ,   rKey     = ""
        ,   rSource  = \_ c -> c ++ "\n"
        ,   rCommand = \o src out -> (optJava o, ["-jar", optDitaa o, src, out])
        }

    ,   Renderer {
            rBlock   = "plantuml"
        ,   rLabel   = "plantuml"
        ,   rSrcExt  = ".plantuml"
        ,   rOutExt  = ".png"
        ,   rCacheable = True
        ,   rText    = Nothing
        ,   rKey     = ""
        ,   rSource  = \_ c -> "@startuml\n" ++ c ++ "\n@enduml\n"
        ,   rCommand = \o src _ -> (optJava o, ["-jar", optPlantUML o, src])
        }
    ]

rendererFor :: String -> Maybe Renderer
rendererFor name = lookup name [ (rBlock r, r) | r <- renderers ]

-- | The renderers that are in use: those of simplex and the commands of the
-- user (see "Simplex.UserCommands").
renderersIn :: Opts -> [Renderer]
renderersIn opts = renderers ++ map userRenderer (optUserCommands opts)

rendererIn :: Opts -> String -> Maybe Renderer
rendererIn opts name = lookup name [ (rBlock r, r) | r <- renderersIn opts ]

-- | A command of the user as a renderer.  The program is run with the
-- arguments of the command, @{in}@ and @{out}@ replaced by the file names.
userRenderer :: UserCommand -> Renderer
userRenderer c = Renderer {
        rBlock   = ucName c
    ,   rLabel   = ucName c
    ,   rSrcExt  = ucSrcExt c
    ,   rOutExt  = ucOutExt c
    ,   rCacheable = ucCache c
    ,   rText    = if ucOutput c == ImageOut then Nothing else Just (ucOutput c)
    ,   rKey     = unwords (ucArgv c) ++ "\0" ++ ucOutExt c
    ,   rSource  = \_ t -> t ++ "\n"
    ,   rCommand = \_ src out -> case ucArgv c of
            (program : args) -> (program, map (fill src out) args)
            []               -> ("", [])
    }
    where
        fill src out = replace "{in}" src . replace "{out}" out
        replace from to s = case s of
            [] -> []
            _ | from `isPrefixOf` s -> to ++ replace from to (drop (length from) s)
            (x : xs) -> x : replace from to xs

-- | Plan the rendering of @text@ using @base@ as the file name stem.
plan :: Opts -> Renderer -> String -> String -> Plan
plan opts r base text = Plan {
        planSource  = (src, rSource r base text)
    ,   planCommand = rCommand r opts src out
    ,   planOutput  = out
    }
    where
        src = base ++ rSrcExt r
        out = base ++ rOutExt r


processSpecials :: Opts -> Spec -> Document -> IO (Spec, Document)

processSpecials o s (Document b m) = do
    when (any isDiagram b) $ pruneCache (optCacheDir o)
    (s', b') <- processSpecials' o s b
    return (s', Document b' m)
    where
        isDiagram (BVerbatim name _) = isJustRenderer name
        isDiagram _                  = False
        isJustRenderer name = name `elem` [ rBlock r | r <- renderersIn o, isNothing (rText r) ]

processSpecials' :: Opts -> Spec -> [Block] -> IO (Spec, [Block])

processSpecials' opts spec (BVerbatim name text : xs)
    | Just r <- rendererIn opts name, isNothing (rText r) = do
        (spec', result) <- render opts spec r text
        (spec'', rest)  <- processSpecials' opts spec' xs
        return (spec'', either (failure r) (\img -> BCommand "image" [img]) result : rest)

processSpecials' opts spec (x : xs) = do
    (spec', rest) <- processSpecials' opts spec xs
    return (spec', x : rest)

processSpecials' _ spec [] = return (spec, [])


-- | Runs the commands of the user that make text, on the tokens of the
-- document (before it is parsed): a block @.name@ of such a command is
-- replaced by what the program prints.  For @out=simplex@ that is read as
-- part of the document (and the commands in it run too), for @out=verbatim@
-- it is a verbatim block.  A program that fails gives an error block.
processTextCommands :: Opts -> [Located] -> IO [Located]
processTextCommands = processTextCommandsWith id

-- | How many commands can make the text for each other, one inside the
-- other.
maxTextDepth :: Int
maxTextDepth = 8

-- | Like 'processTextCommands'; the function is applied to the tokens that
-- an @out=simplex@ command makes (to replace the macros in them).  A command
-- that gets a block it is already working on (the same command and text), or
-- that is nested more than 'maxTextDepth' deep, gives an error block instead
-- of going on for ever.
processTextCommandsWith :: ([Located] -> [Located]) -> Opts -> [Located] -> IO [Located]
processTextCommandsWith expand opts toks
    | null texts = return toks
    | otherwise  = go [] toks
    where
        texts = [ r | r <- renderersIn opts, isJust (rText r) ]
        -- the commands (and their texts) that the text being read comes from
        go chain ((p, TControl ('.' : name)) : xs)
            | Just r <- lookup name [ (rBlock r, r) | r <- texts ] = do
                let (chunks, rest) = span (isTextBlock . snd) xs
                    text = intercalate "\n\n" [ b | (_, TBlock b) <- chunks ]
                made <- if (name, text) `elem` chain
                    then return (errorTokens' p (rLabel r ++ " ." ++ name ++ " makes itself: the same block is its own text"))
                    else if length chain >= maxTextDepth
                    then return (errorTokens' p ("commands are nested more than " ++ show maxTextDepth ++ " deep: ." ++ name))
                    else run chain p r (name, text)
                more <- go chain rest
                return (made ++ more)
        go chain (x : xs) = fmap (x :) (go chain xs)
        go _ [] = return []

        run chain p r key@(_, text) = do
            (_, result) <- render opts newSpec r text
            case result of
                Left msg   -> return (errorTokens' p (failureText r msg))
                Right file -> do
                    out <- try (readFile file >>= \s -> length s `seq` return s)
                    case out of
                        Left e  -> return (errorTokens' p (rLabel r ++ " ." ++ rBlock r ++ " failed: "
                                                           ++ show (e :: IOException)))
                        Right s | rText r == Just VerbatimOut -> return [(p, TControl ".verbatim"), (p, TBlock s)]
                                | otherwise -> go (chain ++ [key]) (expand [ (p, t) | (_, t) <- lexLocated "" s ])

        isTextBlock (TBlock _) = True
        isTextBlock _          = False
        errorTokens' p msg = [(p, TControl ".error"), (p, TBlock msg)]

-- | The error block shown in the document when a renderer fails, including
-- the tool's own output (when it was captured) so the cause is visible.
failure :: Renderer -> String -> Block
failure r msg = BVerbatim "error" (failureText r msg)

failureText :: Renderer -> String -> String
failureText r msg = rLabel r ++ " ." ++ rBlock r ++ " failed" ++ detail
    where
        detail = case take 10 (lines msg) of
                    [] -> ""
                    ls -> ": " ++ unwords ls

-- | Gives the image of a block: the one in the cache, or else the one the
-- tool makes, which is put there.  The result is the image file to use in the
-- document, or the tool's output on failure.
--
-- The tool works under a temporary name, and the image gets its real name
-- only when the tool has succeeded, so a run that is stopped halfway cannot
-- leave an image that looks finished.  For HTML the image is also copied next
-- to the page, where the page links to it.
render :: Opts -> Spec -> Renderer -> String -> IO (Spec, Either String FilePath)
render opts spec r text = do
    result <- try $ do
        createDirectoryIfMissing True dir
        cached <- if rCacheable r && not (optNoCache opts) then doesFileExist final else return False
        found <- if cached
            then do
                -- using an image keeps it from being pruned
                now <- getCurrentTime
                void (try (setModificationTime final now) :: IO (Either IOException ()))
                return (Right final)
            else make
        either (return . Left) (fmap Right . forDocument) found
    return (spec, either (Left . show) id (result :: Either IOException (Either String FilePath)))
    where
        stem  = stemFor r text
        dir   = optCacheDir opts
        final = dir </> (stem ++ rOutExt r)
        p     = plan opts r (dir </> (stem ++ ".tmp")) text
        (cmd, args) = planCommand p
        (srcFile, srcText) = planSource p

        make = do
            writeFile srcFile srcText
            res <- exec (optVerbose opts) cmd args
            made <- doesFileExist (planOutput p)
            removeIfExists srcFile
            case res of
                Left (_, out) -> removeIfExists (planOutput p) >> return (Left out)
                Right _ | made      -> renameFile (planOutput p) final >> return (Right final)
                        | otherwise -> return (Left "the tool did not make an image")

        forDocument f
            | isJust (rText r) = return f
            | optType opts `elem` [HTML, Lwarp] = do
                let here = takeFileName f
                -- with --cache-dir=. the image already is where the page wants it
                unless (normalise f == here) (copyFile f here)
                return here
            | otherwise = return f

-- | How many days an image stays in the cache without being used.
cacheMaxAgeDays :: Int
cacheMaxAgeDays = 30

-- | Removes what the cache holds that was not used for 'cacheMaxAgeDays'
-- days (an image that is used is touched).  Only files that simplex made
-- (@simplex-...@) are looked at, so a cache directory that is shared with
-- other files stays safe.
pruneCache :: FilePath -> IO ()
pruneCache dir = do
    there <- doesDirectoryExist dir
    when there $ do
        now   <- getCurrentTime
        names <- fmap (either (const []) id) (try (getDirectoryContents dir) :: IO (Either IOException [FilePath]))
        forM_ (filter ("simplex-" `isPrefixOf`) names) $ \name -> do
            let f = dir </> name
            t <- try (getModificationTime f) :: IO (Either IOException UTCTime)
            case t of
                Right modified | diffUTCTime now modified > fromIntegral (cacheMaxAgeDays * 86400) ->
                    void (try (removeFile f) :: IO (Either IOException ()))
                _ -> return ()

-- | The file name stem for a block: it depends only on the tool and the text
-- of the block, so translating the same document twice gives the same TeX
-- (the name is part of the @\\includegraphics@ line) and the image can be
-- found again.  Two blocks with the same text share the stem, and so the same
-- image.  The @1@ is the version of how the images are made: it changes when
-- the way a tool is called does, so that old images are not used.
stemFor :: Renderer -> String -> String
stemFor r text = "simplex-" ++ rBlock r ++ "-" ++ pad (showHex (fnv1a ("1\0" ++ rBlock r ++ "\0" ++ key ++ text)) "")
    where pad s = replicate (16 - length s) '0' ++ s
          key = if null (rKey r) then "" else rKey r ++ "\0"

-- | 64 bit FNV-1a hash of the characters of a string.
fnv1a :: String -> Word64
fnv1a = foldl (\h c -> (h `xor` fromIntegral (fromEnum c)) * 1099511628211) 14695981039346656037

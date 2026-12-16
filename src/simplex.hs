module Main (main) where

import Prelude hiding (lex)

import Simplex.Config
import Simplex.CmdLineOpts
import Simplex.Parser
import Simplex.Specials
import Simplex.ToTeX
import Simplex.Util

import Text.Printf

import Data.List (sort)
import Data.Maybe
import Data.Time
import Data.List.Utils (replace)

import System.Console.GetOpt (usageInfo)
import System.Directory
import System.FilePath
import System.Environment (getProgName)
import System.IO
import GHC.IO.Encoding (setLocaleEncoding)

import Control.Concurrent
import Control.Exception
import Control.Monad
import Control.Monad.Cont
import Control.Monad.IO.Class (liftIO)

versionInfo = "Simplex -- Simple LaTeX -- v0.4.0 by Julian Fleischer"

dirtyExts = [".toc", ".aux", ".log", ".tex", ".out", ".lof", ".ent"]

simplexExts = [".simple", ".lhs", ".smplx", ".simplex"]

isSimplexFile = flip elem simplexExts . takeExtension


gatherChangedFiles :: String -> FilePath -> IO [(FilePath, UTCTime)]
gatherChangedFiles ext dir = do
    files'  <- getDirectoryContents dir
    let files = filter isSimplexFile files'
    mtimes1 <- mapM getModificationTime files
    mtimes2 <- mapM (getModificationTime' . flip addExtension ext . dropExtension) files
    let files' = zip3 files mtimes1 mtimes2
    return $ map (\(f, t, _) -> (f, t)) $ filter (\(_, t, t') -> t > t') files'


main :: IO ()
main = do
    -- Force UTF-8 for all default-encoded handles (files opened without an
    -- explicit encoding and, crucially, subprocess pipes read via
    -- readProcessWithExitCode).  Without this, running under a non-UTF-8
    -- locale (e.g. the C locale) makes hGetContents crash with
    -- "invalid argument (cannot decode byte sequence ...)" as soon as a
    -- tool's output or an included file contains non-ASCII bytes (such as
    -- CJK text handled via @cjk).
    setLocaleEncoding utf8
    parseArgs >>= either (uncurry simplex) (mapM_ putStr)


simplex :: Opts -> [String] -> IO ()
-- ^ The "start up sequence" of the simplex tool
simplex opts files
    | optHelp opts = do
        cmd <- getProgName
        putStrLn (usageInfo (printf "%s\nUsage: %s [options] [files...]\n" versionInfo cmd) cmdOpts)

    | optVersion opts = putStrLn versionInfo

    | isJust $ optListSymbols opts = do
        let prints f str = case f of
                ('%':'s':xs) -> str ++ prints xs str
                (x:xs) -> x : prints xs str
                _ -> ""
        mapM_ (putStr . prints (fromJust (optListSymbols opts))) (sort knownSymbols)

    | isJust $ optWatch opts = do
        getCurrentTime >>= watch opts "." (fromJust $ optWatch opts)

    | null files && optForce opts = do
        files' <- getDirectoryContents "."
        simplex' opts $ filter isSimplexFile files'

    | null files = do
        files' <- gatherChangedFiles (optType opts) "."
        if null files' then putStrLn "All files up-to-date, nothing to do."
                       else simplex' opts $ map fst files'

    | otherwise = simplex' opts files


simplex' :: Opts -> [String] -> IO ()
-- ^ This part delegates the list of files to @process@
simplex' opts files = do
    mapM_ (flip runContT return . callCC . process opts) files


watch :: Opts -> FilePath -> Int -> UTCTime -> IO ()
-- ^ Polls the list of changed files and runs @simplex'@ periodically
watch opts dir int time = do
    files <- gatherChangedFiles (optType opts) dir
    max <- if null files then return time else do
            let max = maximum $ map snd files
            simplex' opts $ map fst $ filter ((> time) . snd) files
            return max
    threadDelay (int * 1000)
    watch opts dir int max


data Result = Exc IOException
            | Str String
            | Err String
            | Ok
    deriving Show


process :: Opts -> FilePath
        -> (Result -> ContT Result IO Result)
        -> ContT Result IO Result
-- | ^ Does the actual processing of a simplex file.
process opts file exit = do

    let filename = takeBaseName file
        prepend  = zipWith (++) (repeat filename)
        filetype = optType opts
        verbose  = optVerbose opts
        pdflatex = optPdflatex opts
        pdfcrop  = optPdfcrop opts
        convert  = optConvert opts
        lwarpmk  = replace "pdflatex" "lwarpmk" pdflatex
        latexmk  = replace "pdflatex" "latexmk" pdflatex

        pdfopts  = ["-interaction=nonstopmode", "-file-line-error"]

        print x   = liftIO (putStr   x >> hFlush stdout)
        println x = liftIO (putStrLn x >> hFlush stdout)
        print' x  = unless (optPrint opts) (print x)
        throw' s x = do
            liftIO $ mapM_ removeIfExists (sRemoveFiles s)
            throw x
        throw x   = println " Splat!" >> error x >> exit x
          where
            error (Exc e) = print "-> " >> println (show e)
            error (Str s) = print "-> " >> println s
            error Ok = return ()
            error (Err e)
                | length lns <= 2 = mapM_ (error . Str) (lines e)
                | otherwise       = mapM_ (error . Str) (filter isErr (lines e))
                    where lns = lines e
            isErr = (~= "^[^ ]+:[0-9]+: ")

    print' $ "Processing " ++ file

    h <- liftIO $ openFile file ReadMode
    liftIO $ hSetEncoding h utf8

    f <- liftIO $ try (hGetContents h)
    (Str c) <- either (throw . Exc) (return . Str) f

    tok <- liftIO $ loadIncludes True (lex c) >>= loadHashbangs

    print' "."
    let cfg = defaultConfig { oStandalone = optType opts == "png" }

    (spec, tok') <- liftIO $ if   (optDryRun opts)
                             then (return $ (newSpec, parse tok))
                             else (processSpecials opts newSpec $ parse tok)

    let tex = toTeX cfg tok'

    let ws = warnings tok'
    unless (null ws) $ liftIO $ hPutStrLn stderr ""
    liftIO $ mapM_ (\w -> hPutStrLn stderr (file ++ ": warning: " ++ w)) ws
    let latexopt = maybe
                   "-latex"
                   (\_x -> "-xelatex")
                   (lookup "cjk" (docProps tok'))
    let latex = maybe
                pdflatex
                (\_x -> "xelatex")
                (lookup "cjk" (docProps tok'))
    print' "."

    when (optType opts == "tex" || optType opts == "html" || not (optDryRun opts)) $ do
        -- write tex-file
        r <- liftIO $ try (writeFile (filename ++ ".tex") tex)
        _ <- either (throw . Exc) (return . const Ok) r
        print' "."

        when ( optType opts == "html" ) $ do
           r <- liftIO $ exec verbose latexmk ["-pdf", latexopt, filename ++ ".tex"] 
           _ <- either (throw' spec . Err . snd) (return . const Ok) r
           print' "."

           r <- liftIO $ exec verbose lwarpmk ["html1"]
           _ <- either (throw' spec . Err . snd) (return . const Ok) r
           print' "."

        unless ( optType opts == "tex" || optType opts == "html" ) $ do
          -- run pdflatex/xelatex
          r <- liftIO $ exec verbose latex (pdfopts ++ [filename ++ ".tex"])
          _ <- either (throw' spec . Err . snd) (return . const Ok) r
          print' "."
  
          -- run pdflatex/xelatex a second time
          _ <- liftIO $ exec verbose latex (pdfopts ++ [filename ++ ".tex"])
          print' "."

          -- run pdflatex/xelatex a third time if desired
          when (optThreeTimes opts) $ do { liftIO $ exec verbose latex (pdfopts ++ [filename ++ ".tex"])
                                         ; print' "." }

        -- clean files
        unless (optNoClean opts) (liftIO $ do { mapM_ removeIfExists (prepend dirtyExts)
                                              ; mapM_ removeIfExists (sRemoveFiles spec) } )

        when (optCrop opts) $ do
            r <- liftIO $ exec verbose pdfcrop [filename ++ ".pdf", filename ++ "-crop.pdf"]
            _ <- either (throw . Err . snd) (return . const Ok) r

            r <- liftIO $ try $ renameFile (filename ++ "-crop.pdf") (filename ++ ".pdf")
            _ <- either (throw . Exc) (return . const Ok) r

            print' "."

        when (elem filetype ["png", "jpg", "gif"]) $ do
            print' "."

            r <- liftIO $ exec verbose convert ["-density", show $ optDensity opts, filename ++ ".pdf",
                                                "-quality", show $ optQuality opts, filename ++ "." ++ filetype]
            _ <- either (throw . Err . snd) (return . const Ok) r
            return ()

        when (filetype == "html") $ do
            return ()

    print' " OK\n"

    when (optPrint opts) $ do
        print tex

    return Ok


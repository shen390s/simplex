{-# LANGUAGE Haskell2010 #-}

module Main (main) where

import Prelude hiding (lex)

import Simplex.Build
import Simplex.Config
import Simplex.CmdLineOpts
import Simplex.Parser
import Simplex.Specials
import Simplex.Bib (BibEntry, bibFileNames, parseBib)
import Simplex.Styles (applyStyles, listStyles)
import Simplex.ToTeX
import Simplex.Backend (renderDocument, renderPages)
import Simplex.Embed (embedImages)
import Simplex.Templates (initFile)
import Simplex.UserCommands (UserCommand (..), loadUserCommands)
import Simplex.Watch (Watcher, awaitChange, openWatcher)
import Simplex.Backend.HTML (htmlBackend, htmlPageFile, mathmlPages)
import Simplex.Backend.Typst (typstBackend)
import Simplex.Util

import Text.Printf

import Data.List (sort)
import Data.Maybe
import Data.Time

import System.Console.GetOpt (usageInfo)
import System.Directory
import System.Exit
import System.FilePath
import System.Environment (getProgName)
import System.IO
import GHC.IO.Encoding (setLocaleEncoding)

import Control.Exception
import Control.Monad

versionInfo = "Simplex -- Simple LaTeX -- v0.5.0 by Julian Fleischer"

simplexExts = [".simple", ".lhs", ".smplx", ".simplex"]

isSimplexFile = flip elem simplexExts . takeExtension


gatherChangedFiles :: OutType -> FilePath -> IO [(FilePath, UTCTime)]
gatherChangedFiles typ dir = do
    files'  <- getDirectoryContents dir
    let files = filter isSimplexFile files'
    mtimes1 <- mapM getModificationTime files
    mtimes2 <- mapM (getModificationTime' . flip addExtension (outExt typ) . dropExtension) files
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
    parseArgs >>= either run usage
    where
        run (opts, files) = do
            opts' <- withUserCommands opts
            ok <- simplex opts' files
            unless ok (exitWith (ExitFailure 1))
        usage errs = do
            hPutStr stderr (concat errs)
            hPutStrLn stderr "Try --help for more information."
            exitWith (ExitFailure 2)


-- | Reads the files that the directive @bibliography names (nothing when
-- the document has none).  Gives what was wrong with them, and the entries.
loadBibliography :: FilePath -> Maybe String -> IO ([String], [BibEntry])
loadBibliography _ Nothing = return ([], [])
loadBibliography _ (Just names) = do
    parts <- mapM readOne (bibFileNames names)
    return (concatMap fst parts, concatMap snd parts)
    where
        readOne f = do
            r <- try (readFile f >>= \s -> length s `seq` return s)
            return $ case r of
                Left e  -> ([f ++ ": " ++ show (e :: IOException)], [])
                Right s -> let (errs, es) = parseBib s in ([ f ++ ": " ++ m | m <- errs ], es)

-- | Reads the commands of the user (see "Simplex.UserCommands"), unless they
-- are switched off or nothing is built.  Problems in the file are shown, and
-- the lines that are right are used.
withUserCommands :: Opts -> IO Opts
withUserCommands opts
    | optCommandsFile opts == Just ""
      || optHelp opts || optVersion opts || isJust (optInit opts) || isJust (optListSymbols opts) || optListStyles opts
    = return opts
    | otherwise = do
        (problems, cmds) <- loadUserCommands (`elem` verbatimNames) (optCommandsFile opts)
        mapM_ (hPutStrLn stderr . ("simplex: commands of the user: " ++)) problems
        return opts { optUserCommands = cmds }

-- | @simplex --init template [file]@ (see 'initFile').
initDocument :: Opts -> String -> [FilePath] -> IO Bool
initDocument opts name files = do
    r <- initFile (optForce opts) name files
    case r of
        Left msg     -> hPutStrLn stderr ("simplex: --init: " ++ msg) >> return False
        Right target -> do
            let shown = if ' ' `elem` target then "\"" ++ target ++ "\"" else target
            putStrLn ("Created " ++ target ++ " from the " ++ name ++ " template.  Build it with: simplex " ++ shown)
            return True

simplex :: Opts -> [String] -> IO Bool
-- ^ The "start up sequence" of the simplex tool.  The result tells whether
-- everything that was asked for worked.
simplex opts files
    | optHelp opts = do
        cmd <- getProgName
        putStrLn (usageInfo (printf "%s\nUsage: %s [options] [files...]\n" versionInfo cmd) cmdOpts)
        return True

    | optVersion opts = putStrLn versionInfo >> return True

    | optListStyles opts = listStyles >>= putStr >> return True

    | Just format <- optListSymbols opts = do
        let prints f str = case f of
                ('%':'s':xs) -> str ++ prints xs str
                (x:xs) -> x : prints xs str
                _ -> ""
        mapM_ (putStr . prints format) (sort knownSymbols)
        return True

    | Just name <- optInit opts = initDocument opts name files

    | Just interval <- optWatch opts = do
        w <- openWatcher "."
        getCurrentTime >>= watch opts w "." interval
        return True

    | null files && optForce opts = do
        files' <- getDirectoryContents "."
        simplex' opts $ filter isSimplexFile files'

    | null files = do
        files' <- gatherChangedFiles (optType opts) "."
        if null files' then putStrLn "All files up-to-date, nothing to do." >> return True
                       else simplex' opts $ map fst files'

    | otherwise = simplex' opts files


simplex' :: Opts -> [String] -> IO Bool
-- ^ This part delegates the list of files to @process@
simplex' opts files = do
    results <- mapM (process opts) files
    return (and results)


watch :: Opts -> Watcher -> FilePath -> Int -> UTCTime -> IO ()
-- ^ Looks for changed files and runs @simplex'@ on them, each time the
-- operating system reports a change in the folder (or every @int@ ms where
-- it cannot tell)
watch opts w dir int time = do
    files <- gatherChangedFiles (optType opts) dir
    max <- if null files then return time else do
            let max = maximum $ map snd files
            _ <- simplex' opts $ map fst $ filter ((> time) . snd) files
            return max
    awaitChange w int
    watch opts w dir int max


-- | Why building a file stopped: the lines to show, and the files to remove.
data Failure = Failure [String] [FilePath]
    deriving Show

instance Exception Failure

-- | Turns an IO error into a 'Failure'.
io :: [FilePath] -> IO a -> IO a
io cleanup act = act `catch` \e -> throwIO (Failure [show (e :: IOException)] cleanup)

-- | Runs an external command.  A failing fatal step stops the build.
runStep :: Opts -> [FilePath] -> Step -> IO ()
runStep opts cleanup step = do
    r <- exec (optVerbose opts) (stepCmd step) (stepArgs step)
    case r of
        Left (_, out) | stepFatal step -> throwIO (Failure (errorLines out) cleanup)
        _ -> return ()


process :: Opts -> FilePath -> IO Bool
-- ^ Does the actual processing of a simplex file.  Returns whether it worked.
process opts file = (build opts file >> return True) `catch` report
    where
        report (Failure msgs cleanup) = do
            mapM_ removeIfExists cleanup
            putStrLn " Splat!"
            mapM_ (\m -> putStrLn ("-> " ++ m)) msgs
            hFlush stdout
            return False


build :: Opts -> FilePath -> IO ()
build opts file = do
    let base = takeBaseName file
        say x   = putStr x >> hFlush stdout
        say' x  = unless (optPrint opts) (say x)
        -- the output is only written for a dry run if it is TeX or HTML
        writesOutput = optType opts `elem` [TeX, HTML, Lwarp, Typst] || not (optDryRun opts)
        isTypst = optType opts `elem` [Typst, TypstPDF]

    say' $ "Processing " ++ file

    h <- io [] $ openFile file ReadMode
    hSetEncoding h utf8
    c <- io [] $ do { s <- hGetContents h; _ <- evaluate (length s); hClose h; return s }

    let menv = MacroEnv isReserved (case optType opts of { HTML -> "html"; Typst -> "typst"; TypstPDF -> "typst"; _ -> "latex" })
    raw <- loadIncludesRaw file (lexLocated file c) >>= applyStyles
    tok0 <- loadHashbangs (expandMacros menv raw)
    -- the commands of the user that make text run before the document is read;
    -- the macros of the document are replaced in the text they make
    tok <- if optDryRun opts then return tok0 else processTextCommandsWith (expandMacrosWith menv (collectMacros menv raw)) opts tok0

    say' "."
    today <- fmap (formatTime defaultTimeLocale "%B %-d, %Y") getZonedTime
    let (parsed, positions) = parseLocated tok
    -- the entries of the bibliography are read for every output: the HTML
    -- writes the list itself, and the citations are checked against it
    (bibProblems, bibEntries) <- loadBibliography file (lookup "bibliography" (docProps parsed))
    let cfg = defaultConfig { oStandalone = optType opts == PNG, oLwarp = optType opts == Lwarp
                            , oLuaOnly = not (null (optRetex opts)) && usesPasses (optType opts)
                            , oBase = base, oToday = today, oBib = bibEntries }

    (spec, doc0) <- if optDryRun opts
                     then return (newSpec, parsed)
                     else processSpecials opts newSpec parsed

    -- for HTML the images are checked, and put into the page when asked
    (doc, imageWarnings) <- case doc0 of
        Document bs ps | optType opts == HTML && not (optDryRun opts) -> do
            (bs', w) <- embedImages (isJust (lookup "embedimages" ps)) bs
            return (Document bs' ps, w)
        _ -> return (doc0, [])

    let htmlPages = (if isJust (lookup "mathml" (docProps doc)) then mathmlPages (docProps doc) else id)
                        (renderPages htmlBackend cfg doc)
        tex | optType opts == HTML = concat htmlPages
            | isTypst              = renderDocument typstBackend cfg doc
            | otherwise            = toTeX cfg doc
        -- the specials replace each block by exactly one block, so the
        -- positions of the parsed document still line up
        where' i extra = maybe file (showPos . down extra) (lookup i (zip [0 :: Int ..] positions))
        down extra (Pos f l) = Pos f (l + extra)
        ws  = [ where' i extra ++ ": warning: " ++ m | (i, extra, m) <- warningsAtKnowing (map ucName (optUserCommands opts)) doc ]
              ++ [ showPos p ++ ": warning: " ++ m | (p, m) <- directiveProblems (directivesOf tok) ]
              ++ [ where' i 0 ++ ": warning: " ++ m | (i, m) <- imageWarnings ]
              ++ [ where' i extra ++ ": warning: " ++ m | (i, extra, m) <- citationProblems bibEntries doc ]
              ++ [ file ++ ": warning: " ++ m | m <- bibProblems ]
        cjk = isJust (lookup "cjk" (docProps doc))
        -- what BibTeX leaves behind
        bibFiles = [ base ++ e | isJust (lookup "bibliography" (docProps doc))
                   , optType opts `elem` [PDF, PNG, JPG, GIF, Lwarp], e <- [".bbl", ".blg"] ]
        generated = sRemoveFiles spec

    unless (null ws) $ hPutStrLn stderr ""
    mapM_ (hPutStrLn stderr) ws

    -- --strict: a document that has warnings is not built (the files made for
    -- it so far are removed, as for any other failure)
    when (optStrict opts && not (null ws)) $
        throwIO (Failure [ show (length ws) ++ (if length ws == 1 then " warning" else " warnings")
                           ++ " (--strict): nothing was built" ] generated)
    say' "."

    when (writesOutput && optType opts == HTML) $ do
        forM_ (zip [0 :: Int ..] htmlPages) $ \(n, text) -> do
            io [] $ withFile (htmlPageFile base n) WriteMode $ \hOut -> hSetEncoding hOut utf8 >> hPutStr hOut text
            say' "."

    -- Typst: the source, and the PDF that Typst makes of it
    when (writesOutput && isTypst) $ do
        io [] $ writeFile (base ++ ".typ") tex
        say' "."
        when (optType opts == TypstPDF) $ do
            runStep opts generated (typstStep opts base)
            say' "."
            unless (optNoClean opts) $ mapM_ removeIfExists ((base ++ ".typ") : generated)

    when (writesOutput && optType opts /= HTML && not isTypst) $ do
        io [] $ writeFile (base ++ ".tex") tex
        say' "."

        -- run the TeX engine as often as the document needs, or latexmk and
        -- lwarp for lwarp output
        when (usesPasses (optType opts)) $ do
            settled <- texPasses opts cjk base (\step -> runStep opts generated step >> say' ".")
            unless settled $ hPutStrLn stderr $
                base ++ ": warning: the TeX engine still asked for another run after the last (the references or the contents may be wrong)"
        forM_ (latexSteps opts cjk base) $ \step -> do
            runStep opts generated step
            say' "."

        -- clean files
        unless (optNoClean opts) $
            mapM_ removeIfExists (cleanFiles opts base ++ bibFiles ++ generated)

        when (optCrop opts) $ do
            runStep opts [] (cropStep opts base)
            io [] $ renameFile (base ++ "-crop.pdf") (base ++ ".pdf")
            say' "."

        forM_ (convertStep opts base) $ \step -> do
            say' "."
            runStep opts [] step

    say' " OK\n"

    when (optPrint opts) $ say tex

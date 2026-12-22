{-# LANGUAGE Haskell2010 #-}

module Simplex.CmdLineOpts (
        Opts (..), Flag (..), OutType (..), defOpts, cmdOpts,
        parseOutType, outExt, isImageType,
        parseArgs, parseFlags
    ) where

import System.Console.GetOpt
import System.Environment (getArgs)

import Data.Maybe

import Simplex.Templates (templateFor, templateNames)
import Simplex.UserCommands (UserCommand)
import Simplex.Util (readNat)

-- | The kinds of output simplex can produce.
data OutType = TeX | PDF | PNG | JPG | GIF | HTML | Lwarp | Typst | TypstPDF
    deriving (Eq, Show)

outTypes :: [(String, OutType)]
outTypes = [("tex", TeX), ("pdf", PDF), ("png", PNG), ("jpg", JPG), ("gif", GIF), ("html", HTML), ("html5", HTML), ("lwarp", Lwarp)
           , ("typst", Typst), ("typst-pdf", TypstPDF)]

parseOutType :: String -> Maybe OutType
parseOutType = flip lookup outTypes

-- | File extension (without the dot) of the final output.
outExt :: OutType -> String
outExt t = case t of
    TeX -> "tex"
    PDF -> "pdf"
    PNG -> "png"
    JPG -> "jpg"
    GIF -> "gif"
    HTML -> "html"
    Lwarp -> "html"
    Typst -> "typ"
    TypstPDF -> "pdf"

isImageType :: OutType -> Bool
isImageType t = t `elem` [PNG, JPG, GIF]

data Flag = Help | Verbose | Print | NoClean
          | Pdflatex String | Pdfcrop String
          | Graphviz String | Gnuplot String
          | Ditaa String | PlantUML String
          | Mermaid String | Java String
          | Watch String | DryRun | Type String
          | Density String | Quality String | Crop
          | Convert String | Force | Version | TypstPath String | RetexPath String
          | ListSymbols String | ThreeTimes | Strict | ListStyles
          | NoCache | CacheDir String | Init String
          | CommandsFile String | NoUserCommands
    deriving (Show, Eq)

data Opts = Opts {
    optOnlyTeX  :: Bool,
    optHelp     :: Bool,
    optVersion  :: Bool,
    optVerbose  :: Bool,
    optNoClean  :: Bool,
    optPrint    :: Bool,
    optDryRun   :: Bool,
    optCrop     :: Bool,
    optForce    :: Bool,
    optThreeTimes :: Bool,
    optStrict   :: Bool,
    optNoCache  :: Bool,
    optCacheDir :: FilePath,
    optInit     :: Maybe String,
    optCommandsFile :: Maybe FilePath,
    optUserCommands :: [UserCommand],
    optListSymbols :: Maybe String,
    optListStyles :: Bool,
    optWatch    :: Maybe Int,
    optDensity  :: Int,
    optQuality  :: Int,
    optType     :: OutType,
    optPdflatex :: String,
    optPdfcrop  :: String,
    optGraphviz :: String,
    optJava     :: String,
    optGnuplot  :: String,
    optDitaa    :: String,
    optPlantUML :: String,
    optMermaid  :: String,
    optConvert  :: String,
    optTypst    :: String,
    optRetex    :: String
  }

defOpts = Opts {
    optOnlyTeX  = False,
    optHelp     = False,
    optVersion  = False,
    optVerbose  = False,
    optNoClean  = False,
    optPrint    = False,
    optDryRun   = False,
    optCrop     = False,
    optForce    = False,
    optThreeTimes = False,
    optStrict   = False,
    optNoCache  = False,
    optCacheDir = ".simplex-cache",
    optInit     = Nothing,
    optCommandsFile = Nothing,
    optUserCommands = [],
    optListSymbols = Nothing,
    optListStyles = False,
    optWatch    = Nothing,
    optDensity  = 150,
    optQuality  = 90,
    optType     = PDF,
    optPdflatex = "pdflatex",
    optPdfcrop  = "pdfcrop",
    optGraphviz = "dot",
    optGnuplot  = "gnuplot",
    optJava     = "java",
    optDitaa    = "ditaa.jar",
    optPlantUML = "plantuml.jar",
    optMermaid  = "mmdc",
    optConvert  = "convert",
    optTypst    = "typst",
    optRetex    = ""
  }

cmdOpts = [
        Option "h" ["help"]     (NoArg Help)          "Print this help text.",
        Option "V" ["version"]  (NoArg Version)       "Print version information.",
        Option "v" ["verbose"]  (NoArg Verbose)       "Verbose output.",
        Option "d" ["dry-run"]  (NoArg DryRun)        "Dry run (do not create any files).",
        Option "n" ["no-clean"] (NoArg NoClean)       "Do not clean up after building.",
        Option "p" ["print"]    (NoArg Print)         "Print processed tex to stdout.",
        Option "c" ["crop"]     (NoArg Crop)          "Crops the document so that no margins are left.",
        Option "f" ["force"]    (NoArg Force)         "Forces the creation of output files.",
        Option "tT" ["type"]    (ReqArg Type      "") "Specify type of output (pdf, png, tex, html, lwarp, typst, typst-pdf)",
        Option "x" ["pdflatex"] (ReqArg Pdflatex  "") "Path to `pdflatex' executable",
        Option "k" ["pdfcrop"]  (ReqArg Pdfcrop   "") "Path to `pdfcrop'",
        Option "z" ["graphviz"] (ReqArg Graphviz  "") "Path to `dot' (graphviz)",
        Option "g" ["gnuplot"]  (ReqArg Gnuplot   "") "Path to `gnuplot'",
        Option "m" ["convert"]  (ReqArg Convert   "") "Path to `convert' (ImageMagick)",
        Option ""  ["typst"]    (ReqArg TypstPath "") "Path to `typst' (for --type=typst-pdf)",
        Option ""  ["retex"]    (ReqArg RetexPath "") "Use `retex' (a LuaLaTeX-compatible engine) instead of pdflatex",
        Option ""  ["java"]     (ReqArg Java     "")  "Path to `java'",
        Option ""  ["mmdc"]     (ReqArg Mermaid  "")  "Path to `mmdc'",
        Option ""  ["ditaa"]    (ReqArg Ditaa    "")  "Path to ditaai.jar",
        Option ""  ["plantuml"] (ReqArg PlantUML  "")  "Path to plantuml.jar",
        Option "w" ["watch"]    (OptArg (Watch . fromMaybe "2000") "") "Watch files or folder (optionally amount of time in ms)",
        Option "3" ["three-times"] (NoArg ThreeTimes) "Run the TeX engine at least three times (it is run as often as the document needs, up to four).",
        Option ""  ["strict"]   (NoArg Strict)        "Treat warnings as errors: a document with warnings is not built.",
        Option ""  ["no-cache"] (NoArg NoCache)      "Render diagrams again, even when an image of them is cached.",
        Option ""  ["cache-dir"] (ReqArg CacheDir "") "Where rendered diagrams are kept (default .simplex-cache).",
        Option ""  ["commands"] (ReqArg CommandsFile "FILE") "The file (or folder of files) with the commands of the user (default ~/.config/simplex/commands and commands.d): names of blocks that external programs make images or text of.",
        Option ""  ["no-user-commands"] (NoArg NoUserCommands) "Do not read the commands of the user.",
        Option ""  ["init"]     (ReqArg Init "TEMPLATE") ("Create a document from a template (" ++ unwords templateNames ++ "); an optional file name follows."),
        Option ""  ["list-styles"] (NoArg ListStyles) "Show the style templates that @template can load: those of simplex and yours.",
        Option "s" ["symbols"]  (OptArg (ListSymbols . fromMaybe "\\%s\n") "") "Show a list of symboles known to simplex.",

        Option ""  ["density", "dpi"] (ReqArg Density "") "For output type `png' only, specifies dpi.",
        Option ""  ["quality"] (ReqArg Quality "") "For output type `png' only, specifies quality."
       ]


parseArgs :: IO (Either (Opts, [String]) [String])
parseArgs = fmap parseFlags getArgs

-- | Parses the command line.  'Left' is the options and the file names,
-- 'Right' the error messages (each ends with a newline).
parseFlags :: [String] -> Either (Opts, [String]) [String]
parseFlags argv =
    if null errs && null typeErrs && null numErrs && null initErrs
        then Left  (parseOpts defOpts opts, args)
        else Right (errs ++ typeErrs ++ numErrs ++ initErrs)
    where
        (opts, args, errs) = getOpt Permute cmdOpts argv
        typeErrs = [ "unknown output type `" ++ t ++ "' (expected one of: "
                     ++ unwords (map fst outTypes) ++ ")\n"
                   | Type t <- opts, isNothing (parseOutType t) ]
        initErrs = [ "unknown template `" ++ t ++ "' (expected one of: " ++ unwords templateNames ++ ")\n"
                   | Init t <- opts, isNothing (templateFor t) ]
        -- numbers: the longest wait, the resolution and the quality of images
        numErrs = [ "invalid value `" ++ s ++ "' for --" ++ name
                    ++ " (expected " ++ what ++ ")\n"
                  | (name, s, ok, what) <- numbers, not ok ]
        numbers = concatMap number opts
        number (Watch s)   = [("watch", s, inRange 1 maxBound s, "a whole number of milliseconds, 1 or more")]
        number (Density s) = [("density", s, inRange 1 maxBound s, "a whole number, 1 or more")]
        number (Quality s) = [("quality", s, inRange 1 100 s, "a whole number from 1 to 100")]
        number _           = []
        inRange lo hi s = maybe False (\n -> n >= lo && n <= hi) (readNat s)
        parseOpts opts (x:xs) = flip parseOpts xs $ 
            case x of
                Help       -> opts { optHelp     = True }
                Print      -> opts { optPrint    = True }
                Version    -> opts { optVersion  = True }
                DryRun     -> opts { optDryRun   = True }
                NoClean    -> opts { optNoClean  = True }
                Verbose    -> opts { optVerbose  = True }
                Crop       -> opts { optCrop     = True }
                Force      -> opts { optForce    = True }
                ThreeTimes -> opts { optThreeTimes = True }
                Strict     -> opts { optStrict   = True }
                NoCache    -> opts { optNoCache  = True }
                CacheDir d -> opts { optCacheDir = d }
                Init t     -> opts { optInit     = Just t }
                CommandsFile f -> opts { optCommandsFile = Just f }
                NoUserCommands -> opts { optCommandsFile = Just "" }
                Watch d    -> opts { optWatch    = readNat d }
                ListSymbols f -> opts { optListSymbols = Just f }
                ListStyles -> opts { optListStyles = True }
                Density d  -> opts { optDensity  = fromMaybe (optDensity opts) (readNat d) }
                Quality q  -> opts { optQuality  = fromMaybe (optQuality opts) (readNat q) }
                Type t     -> opts { optType     = fromMaybe (optType opts) (parseOutType t) }
                Pdflatex c -> opts { optPdflatex = c }
                Pdfcrop  c -> opts { optPdfcrop  = c }
                Graphviz c -> opts { optGraphviz = c }
                Java     c -> opts { optJava    = c }
                Mermaid  c -> opts { optMermaid =  c }
                Ditaa    c -> opts { optDitaa   =  c }
                PlantUML c -> opts { optPlantUML = c }
                Gnuplot  c -> opts { optGnuplot  = c }
                Convert  c -> opts { optConvert  = c }
                TypstPath c -> opts { optTypst   = c }
                RetexPath c -> opts { optRetex   = c }
        parseOpts opts _ = opts



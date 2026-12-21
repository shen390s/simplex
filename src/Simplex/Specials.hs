{-# LANGUAGE Haskell2010 #-}

-- | Rendering of diagram and plot blocks (@.digraph@, @.gnuplot@, ...) by
-- external tools.  Each supported block is described by a 'Renderer'; adding
-- a new tool means adding one entry to 'renderers'.
module Simplex.Specials (
        processSpecials,
        newSpec, Spec(..),
        Renderer(..), Plan(..), renderers, rendererFor, plan, stemFor
    ) where

import Simplex.CmdLineOpts
import Simplex.Parser
import Simplex.Util

import Data.Bits (xor)
import Data.Word (Word64)
import Numeric (showHex)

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
    ,   planCleanup :: [FilePath]
    }
    deriving (Eq, Show)

graphviz :: String -> String -> String -> Renderer
graphviz block engine kind = Renderer {
        rBlock   = block
    ,   rLabel   = "Graphviz"
    ,   rSrcExt  = ".dot"
    ,   rOutExt  = ".jpeg"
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
        ,   rSource  = \base c ->
                "set terminal jpeg\n" ++ "set output \"" ++ base ++ ".jpeg\"\n" ++ c ++ "\n"
        ,   rCommand = \o src _ -> (optGnuplot o, [src])
        }

    ,   Renderer {
            rBlock   = "mermaid"
        ,   rLabel   = "Mermaid"
        ,   rSrcExt  = ".mmd"
        ,   rOutExt  = ".png"
        ,   rSource  = \_ c -> c ++ "\n"
        ,   rCommand = \o src out -> (optMermaid o, ["-i", src, "-o", out])
        }

    ,   Renderer {
            rBlock   = "ditaa"
        ,   rLabel   = "ditaa"
        ,   rSrcExt  = ".ditaa"
        ,   rOutExt  = ".png"
        ,   rSource  = \_ c -> c ++ "\n"
        ,   rCommand = \o src out -> (optJava o, ["-jar", optDitaa o, src, out])
        }

    ,   Renderer {
            rBlock   = "plantuml"
        ,   rLabel   = "plantuml"
        ,   rSrcExt  = ".plantuml"
        ,   rOutExt  = ".png"
        ,   rSource  = \_ c -> "@startuml\n" ++ c ++ "\n@enduml\n"
        ,   rCommand = \o src _ -> (optJava o, ["-jar", optPlantUML o, src])
        }
    ]

rendererFor :: String -> Maybe Renderer
rendererFor name = lookup name [ (rBlock r, r) | r <- renderers ]

-- | Plan the rendering of @text@ using @base@ as the file name stem.  When
-- building HTML the image is linked from the page (and for lwarp it is needed
-- after the TeX run), so it is kept.
plan :: Opts -> Renderer -> String -> String -> Plan
plan opts r base text = Plan {
        planSource  = (src, rSource r base text)
    ,   planCommand = rCommand r opts src out
    ,   planOutput  = out
    ,   planCleanup = if optType opts `elem` [HTML, Lwarp] then [src] else [out, src]
    }
    where
        src = base ++ rSrcExt r
        out = base ++ rOutExt r


processSpecials :: Opts -> Spec -> Document -> IO (Spec, Document)

processSpecials o s (Document b m) = do
    (s', b') <- processSpecials' o s b
    return (s', Document b' m)

processSpecials' :: Opts -> Spec -> [Block] -> IO (Spec, [Block])

processSpecials' opts spec (BVerbatim name text : xs)
    | Just r <- rendererFor name = do
        (spec', result) <- render opts spec r text
        (spec'', rest)  <- processSpecials' opts spec' xs
        return (spec'', either (failure r) (\img -> BCommand "image" [img]) result : rest)

processSpecials' opts spec (x : xs) = do
    (spec', rest) <- processSpecials' opts spec xs
    return (spec', x : rest)

processSpecials' _ spec [] = return (spec, [])


-- | The error block shown in the document when a renderer fails, including
-- the tool's own output (when it was captured) so the cause is visible.
failure :: Renderer -> String -> Block
failure r msg = BVerbatim "error" $
    rLabel r ++ " ." ++ rBlock r ++ " failed" ++ detail
    where
        detail = case take 10 (lines msg) of
                    [] -> ""
                    ls -> ": " ++ unwords ls

-- | Runs the renderer.  The result is the image file, or the tool's output
-- on failure.
render :: Opts -> Spec -> Renderer -> String -> IO (Spec, Either String FilePath)
render opts spec r text = do
    let p = plan opts r (stemFor r text) text
        (cmd, args) = planCommand p
    uncurry writeFile (planSource p)
    res <- exec (optVerbose opts) cmd args
    let spec' = spec { sRemoveFiles = planCleanup p ++ sRemoveFiles spec }
    return (spec', either (Left . snd) (const (Right (planOutput p))) res)

-- | The file name stem for a block: it depends only on the tool and the text
-- of the block, so translating the same document twice gives the same TeX
-- (the name is part of the @\\includegraphics@ line).  Two blocks with the
-- same text share the stem, and so the same image.
stemFor :: Renderer -> String -> String
stemFor r text = "simplex-" ++ rBlock r ++ "-" ++ pad (showHex (fnv1a (rBlock r ++ "\0" ++ text)) "")
    where pad s = replicate (16 - length s) '0' ++ s

-- | 64 bit FNV-1a hash of the characters of a string.
fnv1a :: String -> Word64
fnv1a = foldl (\h c -> (h `xor` fromIntegral (fromEnum c)) * 1099511628211) 14695981039346656037

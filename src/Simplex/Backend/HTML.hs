{-# LANGUAGE Haskell2010 #-}

-- | A native HTML backend (experimental).  It writes one HTML5 file and needs
-- no TeX run.  Math is left to MathJax, which is only loaded when the
-- document has math.  Things that only make sense for TeX (the @preamble,
-- lengths, @latex blocks, page styles) are left out.
module Simplex.Backend.HTML (
        htmlBackend, htmlText, safeUrl, safeImage, htmlPageFile, mathmlPages,
        languageCode, symbols, textSymbols, typography
    ) where

import Simplex.Parser hiding (Math, Verb)
import qualified Simplex.Parser as P
import Simplex.Config (specialCommands, knownCommands, knownLengths, defaultOpening)
import Simplex.ConfigData
import Simplex.Commands (Cmd (..))
import Simplex.Backend
import Simplex.Bib (BibPiece (..), entryPiecesIn, findEntry)
import Simplex.Inline
import Simplex.MathML (cleanFormula, dropLabels, mathmlPage)
import Simplex.Symbols (safeTeX)
import Simplex.Util (when')

import Data.Char (isAlphaNum, isAscii, isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, isInfixOf, intercalate, stripPrefix)
import Data.Maybe (fromMaybe, isJust)

-- | Writes documents as HTML5.
htmlBackend :: Backend
htmlBackend = Backend {
        bHead         = htmlHead,
        bFoot         = htmlFoot,
        bResolve      = True,
        bNativeNotes  = False,
        bNotes        = htmlNotes,
        bHeading      = htmlHeading,
        bToc          = htmlToc,
        bSplit        = htmlSplit,
        bTarget       = htmlTarget,
        bParagraph    = \s -> "<p>" ++ htmlText s ++ "</p>\n",
        bRule         = "<hr>\n",
        bArrow        = \a s -> "<p class=\"arrow\"><span class=\"sym\">" ++ arrowSymbol a ++ "</span> "
                                 ++ htmlText s ++ "</p>\n",
        bDefine       = \w s -> "<p class=\"define\"><strong>" ++ htmlText w ++ "</strong> "
                                 ++ htmlText s ++ "</p>\n",
        bRemark       = \w s -> "<p class=\"remark\"><u>" ++ htmlText w ++ "</u> "
                                 ++ htmlText s ++ "</p>\n",
        bAdvise       = \l -> "<ul class=\"advise\">\n"
                              ++ concat [ "<li>" ++ htmlText i ++ "</li>\n" | i <- l ]
                              ++ "</ul>\n",
        bList         = htmlList,
        bDescription  = htmlDescription,
        bVerbatim     = htmlVerbatim,
        bTable        = htmlTable,
        bUnknownBlock = \t -> "<p class=\"error\">Unknown Block: " ++ escape t ++ "</p>\n",
        bCommand      = htmlCommand
    }

arrowSymbol :: Arrow -> String
arrowSymbol a = case a of
    Implies       -> "\8658"
    NotImplies    -> "\8655"
    ImpliedBy     -> "\8656"
    NotImpliedBy  -> "\8653"
    Equivalent    -> "\8660"
    NotEquivalent -> "\8654"

------------------------------------------------------------------------
-- The document

htmlHead :: Config -> [Block] -> [(String, String)] -> String
htmlHead cfg blocks props = concat
    [ "<!DOCTYPE html>\n<html", maybe "" (\l -> " lang=\"" ++ l ++ "\"") lang, ">\n<head>\n"
    , "<meta charset=\"utf-8\">\n"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
    , maybe "" (\t -> "<title>" ++ stripTags (htmlText (parseInline (unwords (lines t)))) ++ "</title>\n") (lookup "title" props)
    , "<style>\n", defaultStyle, maybe "" styleRules (lookup "htmlstyle" props), "</style>\n"
    , maybe "" (\c -> "<link rel=\"stylesheet\" href=\"" ++ escape (safeUrl c) ++ "\">\n") (lookup "css" props)
    , if usesMath blocks && not mathml then mathSupport props else ""
    , "</head>\n<body>\n"
    , htmlNav cfg
    , if oPage cfg == 0 && not letter then header else ""
    , if oPage cfg == 0 && not letter then abstract else ""
    , if letter then "<main class=\"letter\">\n" ++ (if oPage cfg == 0 then letterHead cfg props else "")
                else "<main>\n"
    ]
    where
        lang = lookup "language" props >>= languageCode
        mathml = isJust (lookup "mathml" props)
        letter = oLetter cfg
        -- as LaTeX does, a document with a title has a date: today's, if none is given
        dateValue = case lookup "date" props of
            Just d -> Just d
            Nothing | isJust (lookup "title" props), not (null (oToday cfg)) -> Just (oToday cfg)
            _ -> Nothing
        header = case (lookup "title" props, lookup "authors" props, dateValue) of
            (Nothing, Nothing, Nothing) -> ""
            (t, a, d) -> "<header>\n"
                ++ maybe "" (\x -> "<h1 class=\"title\">" ++ inlineLines x ++ "</h1>\n") t
                ++ maybe "" (\x -> "<p class=\"authors\">" ++ intercalate ", " (map (htmlText . parseInline) (lines x)) ++ "</p>\n") a
                ++ maybe "" (\x -> "<p class=\"date\">" ++ inlineLines x ++ "</p>\n") d
                ++ "</header>\n"
        abstract = maybe "" (\x -> "<section class=\"abstract\">\n<p>" ++ htmlText (parseInline x) ++ "</p>\n</section>\n")
                         (lookup "abstract" props)

-- | The rules of @htmlstyle for the page, after the default ones.  Text with
-- a @<@ in it could close the element and is not used.
styleRules :: String -> String
styleRules css
    | '<' `elem` css = ""
    | otherwise      = unlines (lines css)

-- | What the page needs to show math: KaTeX from a local directory
-- (@katex), MathJax from a given address (@mathjax) or from the CDN.  The
-- math is written as @\\(...\\)@ and @\\[...\\]@.
mathSupport :: [(String, String)] -> String
mathSupport props = case (lookup "katex" props, lookup "mathjax" props) of
    (Just dir, _) ->
        let d = escape (safeUrl (dropTrailingSlash (trim dir)))
        in  "<link rel=\"stylesheet\" href=\"" ++ d ++ "/katex.min.css\">\n"
            ++ "<script defer src=\"" ++ d ++ "/katex.min.js\"></script>\n"
            ++ "<script defer src=\"" ++ d ++ "/contrib/auto-render.min.js\"></script>\n"
            ++ "<script>document.addEventListener(\"DOMContentLoaded\", function () {\n"
            ++ "  renderMathInElement(document.body, {delimiters: [\n"
            ++ "    {left: \"\\\\[\", right: \"\\\\]\", display: true},\n"
            ++ "    {left: \"\\\\(\", right: \"\\\\)\", display: false}]});\n"
            ++ "});</script>\n"
    (_, Just url) -> mathjax (escape (safeUrl (trim url)))
    _             -> mathjax "https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml.js"
    where
        trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
        dropTrailingSlash d = if "/" `isSuffixOf` d then dropTrailingSlash (init d) else d

mathjax :: String -> String
mathjax url = "<script id=\"MathJax-script\" async src=\"" ++ url ++ "\"></script>\n"

-- | The pages of a document with @mathml: the formulas that can be are
-- MathML, and the others stay to MathJax, which is then loaded by the pages
-- that have such a formula.
mathmlPages :: [(String, String)] -> [String] -> [String]
mathmlPages props = map page
    where
        page p = case mathmlPage p of
            (out, 0) -> out
            (out, _) -> addToHead (mathSupport props) out
        addToHead extra s = case breakAt "</head>" s of
            Just (before, after) -> before ++ extra ++ after
            Nothing -> s
        breakAt mark s = go [] s
            where go acc t | mark `isPrefixOf` t = Just (reverse acc, t)
                           | otherwise = case t of { [] -> Nothing; (c : r) -> go (c : acc) r }

htmlFoot :: Config -> [Note] -> String
htmlFoot opt notes = when' (oFigure opt) "</figure>\n"
    ++ when' (oColumns opt > 0) "</div>\n"
    ++ letterFoot opt
    ++ htmlNotes notes
    ++ "</main>\n" ++ htmlNav opt ++ "</body>\n</html>\n"

------------------------------------------------------------------------
-- Pages

-- | The name of the file of a page: the first page is @base.html@, the next
-- ones @base-1.html@, @base-2.html@ and so on.
htmlPageFile :: String -> Int -> String
htmlPageFile base n
    | n == 0    = base ++ ".html"
    | otherwise = base ++ "-" ++ show n ++ ".html"

-- | A file name as the address of a link.
urlPath :: String -> String
urlPath = concatMap enc
    where
        enc c | isAscii c && (isAlphaNum c || c `elem` "-_.~/") = [c]
              | otherwise = concatMap pct (utf8 (fromEnum c))
        pct b = ['%', hex (b `div` 16), hex (b `mod` 16)]
        hex d = "0123456789ABCDEF" !! d
        utf8 o
            | o < 0x80    = [o]
            | o < 0x800   = [0xC0 + o `div` 64, 0x80 + o `mod` 64]
            | o < 0x10000 = [0xE0 + o `div` 4096, 0x80 + (o `div` 64) `mod` 64, 0x80 + o `mod` 64]
            | otherwise   = [ 0xF0 + o `div` 262144, 0x80 + (o `div` 4096) `mod` 64
                            , 0x80 + (o `div` 64) `mod` 64, 0x80 + o `mod` 64 ]

-- | The address of an anchor on a page, as seen from the page being written:
-- just the anchor on the same page (or in a document of one page).
htmlTarget :: Config -> Int -> String -> String
htmlTarget cfg page anchor = file ++ "#" ++ anchor
    where
        file | oPages cfg > 1 && page /= oPage cfg = urlPath (htmlPageFile (oBase cfg) page)
             | otherwise = ""

-- | A heading of this level starts a new file when it is not deeper than the
-- value of @filedepth.  Without the directive the document is one file.
htmlSplit :: [(String, String)] -> Heading -> Bool
htmlSplit props h = maybe False (\d -> headingRank h <= d) (lookup "filedepth" props >>= readInt)

readInt :: String -> Maybe Int
readInt v = case reads v of
    [(n, "")] -> Just n
    _         -> Nothing

-- | Links to the previous page, the first page and the next page.
htmlNav :: Config -> String
htmlNav cfg
    | oPages cfg <= 1 = ""
    | otherwise = "<nav class=\"pages\">" ++ prev ++ top ++ next ++ "</nav>\n"
    where
        p = oPage cfg
        link k label = "<a href=\"" ++ escape (urlPath (htmlPageFile (oBase cfg) k)) ++ "\">" ++ label ++ "</a>"
        none = "<span></span>"
        prev = if p > 0 then link (p - 1) "&laquo; Previous" else none
        top  = if p > 0 then link 0 "Top" else none
        next = if p < oPages cfg - 1 then link (p + 1) "Next &raquo;" else none

-- | The top of a letter: the sender, the date, the recipient, the subject
-- and the opening.
letterHead :: Config -> [(String, String)] -> String
letterHead cfg props = concat
    [ block "sender" (fmap (\n -> "<strong>" ++ inlineLines n ++ "</strong>") (lookup "signature" props)
                      `joined` fmap inlineLines (lookup "address" props))
    , maybe "" (\d -> "<p class=\"date\">" ++ inlineLines d ++ "</p>\n") date
    , maybe "" (\r -> "<div class=\"recipient\">" ++ inlineLines r ++ "</div>\n") (lookup "recipient" props)
    , maybe "" (\x -> "<p class=\"subject\">" ++ inlineLines x ++ "</p>\n") (lookup "subject" props)
    , "<p class=\"opening\">" ++ inlineLines (fromMaybe defaultOpening (lookup "opening" props)) ++ "</p>\n"
    ]
    where
        date = case lookup "date" props of
            Just d -> Just d
            Nothing | not (null (oToday cfg)) -> Just (oToday cfg)
            _ -> Nothing
        block cls content
            | null content = ""
            | otherwise    = "<div class=\"" ++ cls ++ "\">" ++ content ++ "</div>\n"
        joined a b = intercalate "<br>\n" (maybe [] (: []) a ++ maybe [] (: []) b)

-- | The end of a letter: the closing and the signature.
letterFoot :: Config -> String
letterFoot opt
    | oLetter opt && oPage opt == oPages opt - 1 =
        "<p class=\"closing\">" ++ inlineLines (oLetterClosing opt) ++ "</p>\n"
        ++ (if null (oLetterSignature opt) then "" else "<p class=\"signature\">" ++ inlineLines (oLetterSignature opt) ++ "</p>\n")
    | otherwise = ""

-- | A text of several lines, with the markup of each line.
inlineLines :: String -> String
inlineLines = intercalate "<br>\n" . map (htmlText . parseInline) . lines

-- | The end notes: a numbered list, each note with a link back to its mark.
htmlNotes :: [Note] -> String
htmlNotes [] = ""
htmlNotes notes = "<section class=\"notes\">\n<h2 class=\"notes-title\">Notes</h2>\n<ol>\n"
    ++ concat [ "<li id=\"fn-" ++ show k ++ "\" value=\"" ++ show k ++ "\">" ++ htmlText body
                ++ " <a class=\"back\" href=\"#fnref-" ++ show k ++ "\">\8617</a></li>\n"
              | (k, body) <- notes ]
    ++ "</ol>\n</section>\n"

-- | The language code for a babel language name.
languageCode :: String -> Maybe String
languageCode l = lookup (takeWhile (/= ',') l)
    [ ("english", "en"), ("american", "en"), ("british", "en"), ("german", "de"), ("ngerman", "de")
    , ("french", "fr"), ("spanish", "es"), ("italian", "it"), ("portuguese", "pt")
    , ("dutch", "nl"), ("swedish", "sv"), ("danish", "da"), ("norwegian", "no")
    , ("finnish", "fi"), ("polish", "pl"), ("russian", "ru"), ("czech", "cs") ]

-- | Whether the document needs MathJax.
usesMath :: [Block] -> Bool
usesMath = any block
    where
        block (BVerbatim n _) | n `elem` ["math", "equation", "$"] = True
        block (BTable (_, rows)) = or [ True | (_, cs) <- rows, (Cell _ _ _ _ _ _ P.Math, _) <- cs ]
                                    || any (needs . parseInline . snd) (concatMap snd rows)
        block b = any (needs . parseInline) (blockTexts b)
        -- a Math node, or a symbol that has no Unicode character
        needs = any node . flatten
        node (Math _ _) = True
        node (Tex s)    = "\\(" `isInfixOf` texSymbol s
        node _          = False

htmlHeading :: Config -> HeadingInfo -> [Inline] -> String
htmlHeading _ info s = "<" ++ tag ++ " id=\"" ++ headingId info ++ "\"" ++ cls ++ ">"
    ++ number info ++ htmlText s ++ "</" ++ tag ++ ">\n"
    where
        (tag, cls) = case hLevel info of
            HPart          -> ("h1", " class=\"part\"")
            HChapter       -> ("h1", " class=\"chapter\"")
            HSection       -> ("h2", "")
            HSubsection    -> ("h3", "")
            HSubsubsection -> ("h4", "")

-- | The anchor of a heading.
headingId :: HeadingInfo -> String
headingId info = "heading-" ++ show (hIndex info)

-- | The section number in front of a heading, if sections are numbered.
number :: HeadingInfo -> String
number info
    | null (hNumber info) = ""
    | otherwise           = "<span class=\"num\">" ++ hNumber info ++ "</span> "

-- | The table of contents: the headings as nested lists, as deep as
-- @tocdepth allows (like LaTeX, 3 if it is not given: parts are -1, chapters
-- 0, sections 1).
htmlToc :: Config -> [(String, String)] -> [(HeadingInfo, [Inline])] -> String
htmlToc cfg props entries
    | null shown = ""
    | otherwise  = "<nav class=\"toc\">\n<h2>Contents</h2>\n" ++ list shown ++ "</nav>\n"
    where
        depth = fromMaybe 3 (lookup "tocdepth" props >>= readInt)
        shown = [ (rank (hLevel i), "<a href=\"" ++ escape (htmlTarget cfg (hPage i) (headingId i)) ++ "\">" ++ number i ++ htmlText (filter (not . isNote) t) ++ "</a>")
                | (i, t) <- entries, rank (hLevel i) <= depth ]
        isNote n = case n of { Footnote _ _ -> True; FootnoteLink _ _ _ -> True; _ -> False }
        rank = headingRank
        list es = "<ol>\n" ++ items es ++ "</ol>\n"
        -- the deeper headings after an entry are inside it
        items [] = ""
        items ((r, h) : rest) =
            let (deeper, rest') = span ((> r) . fst) rest
            in  "<li>" ++ h ++ (if null deeper then "" else "\n" ++ list deeper) ++ "</li>\n" ++ items rest'

------------------------------------------------------------------------
-- Lists

htmlList :: ItemType -> [ListItem] -> String
htmlList t is = "<" ++ tag ++ ">\n" ++ items is ++ "</" ++ tag ++ ">\n"
    where
        tag = case t of Itemize -> "ul"; Enumerate -> "ol"
        -- a list after an item is inside that item
        items (LItem x : rest) =
            let (nested, rest') = span isList rest
            in  "<li>" ++ htmlText x ++ concat [ htmlList t' l | LList t' l <- nested ] ++ "</li>\n" ++ items rest'
        items (LList t' l : rest) = "<li>" ++ htmlList t' l ++ "</li>\n" ++ items rest
        items [] = ""
        isList (LList _ _) = True
        isList _           = False

htmlDescription :: DescKind -> [([Inline], [Inline])] -> String
htmlDescription k l = "<dl" ++ cls ++ ">\n"
    ++ concat [ "<dt>" ++ wrap (htmlText dt) ++ "</dt>\n<dd>" ++ htmlText dd ++ "</dd>\n" | (dt, dd) <- l ]
    ++ "</dl>\n"
    where
        cls = case k of Description -> ""; DescribeItems -> " class=\"items\""
        wrap s = case k of Description -> s; DescribeItems -> "<strong>" ++ s ++ "</strong>"

------------------------------------------------------------------------
-- Verbatim blocks

htmlVerbatim :: String -> String -> String
htmlVerbatim name l = case name of
    "math"     -> display
    "equation" -> display
    "$"        -> display
    "error"    -> "<p class=\"error\">Exception: " ++ escape (unwords (lines l)) ++ "</p>\n"
    "latex"    -> "<!-- LaTeX block left out -->\n"
    "comment"  -> comment
    "%"        -> comment
    "table"    -> pre ""
    _ | name `elem` ["ascii", "verbatim", "!"] -> pre ""
      | not (null name), all isAlphaNum name -> pre (" class=\"language-" ++ name ++ "\"")
      | otherwise -> pre ""
    where
        pre cls = "<pre><code" ++ cls ++ ">" ++ escape l ++ "</code></pre>\n"
        display = "<div class=\"math\"" ++ ident ++ ">" ++ anchors ++ "\\[" ++ escape (mathTeX (dropLabels l)) ++ "\\]</div>\n"
        -- the first label of the formula is the id of its block, the others
        -- (a formula of several lines can have one for each) are anchors in it
        labels = case cleanFormula l of
            Just (_, rows) -> [ k | (ks, _) <- rows, k <- ks, validId k ]
            Nothing -> []
        validId k = not (null k) && all (\c -> isAscii c && (isAlphaNum c || c `elem` "_-:.")) k
        ident = case labels of
            (k : _) -> " id=\"" ++ k ++ "\""
            []      -> ""
        anchors = concat [ "<a id=\"" ++ k ++ "\"></a>" | k <- drop 1 labels ]
        comment = "<!--" ++ concatMap (\c -> if c == '-' then "- " else [c]) (concat (map (\x -> ' ' : x) (lines l))) ++ " -->\n"

------------------------------------------------------------------------
-- Tables

htmlTable :: Table -> PTable -> String
htmlTable (_, []) _ = ""
htmlTable _ (PTable topCaption bottomCaption rows) =
    "<div class=\"table-wrap\">\n<table" ++ cls ++ ">\n" ++ caps ++ concatMap row body ++ "</table>\n</div>\n"
    where
        -- a rule above the first row is a border of the table
        top = case rows of
            ((t, []) : _) | t /= NoBorder -> Just t
            _ -> Nothing
        cls = case top of
            Just SingleBorder -> " class=\"top1\""
            Just DoubleBorder -> " class=\"top2\""
            _ -> ""
        body = [ r | r@(_, cs) <- rows, not (null cs) ]
        caps = maybe "" (\c -> "<caption>" ++ htmlText c ++ "</caption>\n") topCaption
            ++ maybe "" (\c -> "<caption class=\"bottom\">" ++ htmlText c ++ "</caption>\n") bottomCaption
        row (t, cs) = "<tr" ++ rowClass t ++ ">" ++ concatMap cell cs ++ "</tr>\n"
        rowClass t = case t of
            SingleBorder -> " class=\"b1\""
            DoubleBorder -> " class=\"b2\""
            NoBorder     -> ""
        cell (Cell color align cspan rspan l r typ, text) =
            "<" ++ tag ++ attrs ++ ">" ++ content ++ "</" ++ tag ++ ">"
            where
                tag = if typ == Head then "th" else "td"
                attrs = (if cspan > 1 then " colspan=\"" ++ show cspan ++ "\"" else "")
                     ++ (if rspan > 1 then " rowspan=\"" ++ show rspan ++ "\"" else "")
                     ++ style
                style = case concat [ s | Just s <- [bg, al, bl, br] ] of
                    "" -> ""
                    s  -> " style=\"" ++ s ++ "\""
                bg = fmap (\x -> "background:" ++ x ++ ";color:#000;") (color >>= \x -> lookup x colors)
                al = fmap (\x -> "text-align:" ++ x ++ ";") (align >>= \x -> lookup x [('l', "left"), ('r', "right"), ('c', "center")])
                bl = if l then Just "border-left:1px solid;" else Nothing
                br = if r then Just "border-right:1px solid;" else Nothing
                content = case (text, typ) of
                    (Raw c, P.Math) -> "\\(" ++ escape (mathTeX c) ++ "\\)"
                    (Raw c, _)      -> "<code>" ++ escape c ++ "</code>"
                    (Marked is, _)  -> htmlText is
        colors = [ ("red", "#f8c8c8"), ("yellow", "#f8f0b0"), ("blue", "#c8d8f8")
                 , ("green", "#c8f0c8"), ("gray", "#e0e0e0") ]

------------------------------------------------------------------------
-- Commands

htmlCommand :: Config -> String -> [String] -> (Config, String)
htmlCommand opt c args = case c of
    "image" -> case args of
        (x : _) -> (opt, "<img src=\"" ++ escape (safeImage x) ++ "\" alt=\"\"" ++ imgStyle ++ ">\n")
        []      -> (opt, "")
    "bibliography" -> (opt, htmlBibliography opt)
    "figure" -> (opt { oFigure = True, oFigureNo = oFigureNo opt + 1 },
                 when' (oFigure opt) "</figure>\n" ++ "<figure>\n")
    "endfigure"
        | oFigure opt -> (opt { oFigure = False }, "</figure>\n")
        | otherwise   -> (opt, "")
    "caption"
        | oFigure opt -> (opt, "<figcaption>Figure " ++ show (oFigureNo opt) ++ ": "
                              ++ htmlText (parseInline (unwords args)) ++ "</figcaption>\n")
        | otherwise   -> (opt, "")
    "columns" -> case args of
        (n : _) | all isDigit n, not (null n), read n >= (1 :: Int) ->
            (opt { oColumns = read n },
             when' (oColumns opt > 0) "</div>\n" ++ "<div class=\"columns\" style=\"column-count:" ++ n ++ "\">\n")
        _ -> (opt, "")
    _ | c `elem` ["endcolumns", "reset"] ->
            if oColumns opt > 0 then (opt { oColumns = 0 }, "</div>\n") else (opt, "")
      | c == "colbreak" -> (opt, when' (oColumns opt > 0) "<div class=\"colbreak\"></div>\n")
      | c `elem` ["pagebreak", "newpage", "clearpage"] -> (opt, "<div class=\"pagebreak\"></div>\n")
      | c == "label", (x : _) <- args -> (opt, "<a id=\"" ++ escape x ++ "\"></a>\n")
      | c `elem` knownCommands -> (opt, "")
      -- the other commands only change the configuration; their TeX is dropped
      | Just cmd <- lookup c specialCommands -> (fst (cmdRun cmd opt args), "")
      | c `elem` map fst knownLengths -> (opt, "")
      | otherwise -> (opt, "<p class=\"error\">Unknown Command: " ++ escape c ++ "</p>\n")
    where
        imgStyle = case concat [ s | Just s <- [dim "width" (oImageWidth opt), dim "height" (oImageHeight opt)] ] of
            "" -> ""
            s  -> " style=\"" ++ s ++ "\""
        dim name v = v >>= \x -> if cssLength x then Just (name ++ ":" ++ x ++ ";") else Nothing

-- | The list of references: the entries that the document cites, in the
-- order of the numbers of the citations.
htmlBibliography :: Config -> String
htmlBibliography opt
    | null (oCites opt) = ""
    | otherwise = "<section class=\"bibliography\">\n<h2 class=\"bib-title\">References</h2>\n<ol class=\"bib\">\n"
                  ++ concatMap item (oCites opt) ++ "</ol>\n</section>\n"
    where
        item k = case findEntry k (oBib opt) of
            Just e  -> "<li id=\"bib-" ++ escape k ++ "\">" ++ concatMap piece (entryPiecesIn (oBib opt) e) ++ "</li>\n"
            Nothing -> "<li id=\"bib-" ++ escape k ++ "\" class=\"error\">" ++ escape k ++ ": no entry with this key</li>\n"
        piece (BText s) = escape s
        piece (BEmph s) = "<em>" ++ escape s ++ "</em>"
        piece (BUrl u) = "<a href=\"" ++ escape (safeUrl u) ++ "\">" ++ escape u ++ "</a>"

-- | A number with a unit that CSS knows.
cssLength :: String -> Bool
cssLength s = not (null num) && any (`isSuffixOf'` unit) units && length unit <= 3
    where
        (num, unit) = span (\ch -> isDigit ch || ch == '.') s
        units = ["cm", "mm", "in", "pt", "pc", "em", "ex", "px", "%"]
        isSuffixOf' a b = a == b

------------------------------------------------------------------------
-- Text

-- | Math for MathJax and KaTeX.  The symbols that Simplex knows are written
-- for LaTeX as @\\ensuremath{\\alpha}@, which those libraries do not know and
-- which does nothing inside math, so it is taken away.
mathTeX :: String -> String
mathTeX = unensure . safeTeX
    where
        unensure t = case stripPrefix "\\ensuremath{" t of
            Just rest -> let (inner, after) = closing (1 :: Int) rest
                             inner' = unensure inner
                             after' = unensure after
                             -- \int followed by x would read as \intx
                             gap = case (reverse inner', after') of
                                 (a : _, b : _) | isAlphaNum a && isAlphaNum b -> " "
                                 _ -> ""
                         in  inner' ++ gap ++ after'
            Nothing -> case t of
                ('\\' : c : r) -> '\\' : c : unensure r
                (c : r)        -> c : unensure r
                []             -> []
        -- the text up to the brace that closes the group, and the rest
        closing _ [] = ([], [])
        closing d ('\\' : c : r) = let (a, b) = closing d r in ('\\' : c : a, b)
        closing d (c : r)
            | c == '{'  = let (a, b) = closing (d + 1) r in (c : a, b)
            | c == '}'  = if d == 1 then ([], r) else let (a, b) = closing (d - 1) r in (c : a, b)
            | otherwise = let (a, b) = closing d r in (c : a, b)

-- | The ligatures TeX makes in text: dashes and quotes.
typography :: String -> String
typography ('-' : '-' : '-' : r) = '\8212' : typography r
typography ('-' : '-' : r)       = '\8211' : typography r
typography ('`' : '`' : r)       = '\8220' : typography r
typography ('\'' : '\'' : r)     = '\8221' : typography r
typography ('`' : r)             = '\8216' : typography r
typography ('\'' : r)            = '\8217' : typography r
typography (c : r)               = c : typography r
typography []                    = []

-- | An inline text as HTML.
htmlText :: [Inline] -> String
htmlText = go
    where
        -- the ligatures are made over a whole run of text
        go (Text a : rest) = let (more, rest') = span isText rest
                             in  node (Text (a ++ concat [ t | Text t <- more ])) ++ go rest'
        go (n : rest)      = node n ++ go rest
        go []              = ""
        isText (Text _) = True
        isText _        = False

        node (Text s)   = escape (typography (map nl s))
        node (Tex s)    = texSymbol s
        node (Math m _) = "\\(" ++ escape (mathTeX m) ++ "\\)"
        node (Emph is _)      = "<em>" ++ htmlText is ++ "</em>"
        node (Bold is _)      = "<strong>" ++ htmlText is ++ "</strong>"
        node (SmallCaps is _) = "<span class=\"sc\">" ++ htmlText is ++ "</span>"
        node (Underline is _) = "<u>" ++ htmlText is ++ "</u>"
        node (Verb _ m _)     = "<code>" ++ escape (map nl m) ++ "</code>"
        node (Footnote is _)  = "<span class=\"footnote\">" ++ htmlText is ++ "</span>"
        node (FootnoteLink u t _) = "<span class=\"footnote\">" ++ link u (Just (code u)) ++ maybe "" ((" \8211 " ++) . htmlText . lead) t ++ "</span>"
        node (Link u t _)     = case t of
            Nothing -> link u Nothing
            Just _  -> linkWith " class=\"named\"" u (fmap (htmlText . lead) t)
        node (LinkCode u t _) = link u (Just (code u ++ maybe "" ((" \8211 " ++) . htmlText . lead) t))
        node (At _) = ""
        node (NoteRef k) = "<sup class=\"fnref\"><a id=\"fnref-" ++ show k ++ "\" href=\"#fn-" ++ show k
                           ++ "\">" ++ show k ++ "</a></sup>"
        node (CiteNum items note) = "[" ++ intercalate ", " (map one items)
                                    ++ maybe "" (\n -> ", " ++ escape n) note ++ "]"
            where
                one (_, Just (n, href))
                    | null href = show n
                    | otherwise = "<a class=\"cite\" href=\"" ++ escape href ++ "\">" ++ show n ++ "</a>"
                one (k, Nothing) = "<span class=\"error\" title=\"no entry for " ++ escape k ++ "\">?</span>"
        node (Cite ks _ _) = "[" ++ escape (intercalate "," ks) ++ "]"
        node (NoCite _ _) = ""
        node (NumRef l n href) = "<a href=\"" ++ escape href ++ "\">" ++ escape (if null n then l else n) ++ "</a>"
        node (Ref l)     = "<a href=\"#" ++ escape l ++ "\">" ++ escape l ++ "</a>"
        node (PageRef l) = "<a href=\"#" ++ escape l ++ "\">" ++ escape l ++ "</a>"

        nl c = if c == '\n' then ' ' else c
        -- the text after a url starts with the space that separated them
        lead = dropWhile (\n -> case n of { Text c -> all isSpace c; _ -> False })
        code u = "<code>" ++ escape u ++ "</code>"
        link = linkWith ""
        linkWith cls u body = "<a" ++ cls ++ " href=\"" ++ escape (safeUrl u) ++ "\">" ++ fromMaybe (escape u) body ++ "</a>"

-- | A TeX symbol that the inline parser made, as HTML.
texSymbol :: String -> String
texSymbol s
    | Just r <- stripPrefix "\\ensuremath{" s, Just inner <- stripSuffix "}" r =
        case stripPrefix "\\" inner of
            Just name | Just ch <- lookup name symbols -> ch
            _ -> "\\(" ++ escape inner ++ "\\)"
    | Just r <- stripPrefix "\\text{\\" s, Just name <- stripSuffix "}" r =
        fromMaybe "" (lookup name textSymbols)
    | otherwise = case s of
        "~"                     -> "&nbsp;"
        "\\newline "            -> "<br>\n"
        "\\\\ "                 -> "<br>\n"
        "\\$"                   -> "$"
        "\\_"                   -> "_"
        "\\textbackslash{}"     -> "\\"
        "\\textbackslash{}\\textless{}" -> "\\&lt;"
        "\\textbackslash{}("    -> "\\("
        -- page numbers have no meaning on a web page
        _ | "\\pageref{" `isPrefixOf` s || "\\the" `isPrefixOf` s -> ""
        _                       -> escape s
    where stripSuffix suf str = if suf `isSuffixOf` str then Just (take (length str - length suf) str) else Nothing

-- | The symbols written as @\\text{\\name}@.
textSymbols :: [(String, String)]
textSymbols =
    [ ("copyright", "\169"), ("ae", "\230"), ("AE", "\198"), ("oe", "\339"), ("OE", "\338")
    , ("P", "\182"), ("S", "\167"), ("aa", "\229"), ("AA", "\197"), ("ss", "\223")
    , ("dag", "\8224"), ("ddag", "\8225"), ("pounds", "\163"), ("textbullet", "\8226")
    , ("textbackslash", "\\"), ("TeX", "TeX"), ("LaTeX", "LaTeX"), ("LaTeXe", "LaTeX2e")
    , ("today", "") ]

symbols :: [(String, String)]
symbols =
    [ ("alpha", "\945"), ("beta", "\946"), ("gamma", "\947"), ("delta", "\948"), ("epsilon", "\949")
    , ("zeta", "\950"), ("eta", "\951"), ("theta", "\952"), ("iota", "\953"), ("kappa", "\954")
    , ("lambda", "\955"), ("mu", "\956"), ("nu", "\957"), ("xi", "\958"), ("omicron", "\959")
    , ("pi", "\960"), ("rho", "\961"), ("sigma", "\963"), ("tau", "\964"), ("upsilon", "\965")
    , ("phi", "\966"), ("chi", "\967"), ("psi", "\968"), ("omega", "\969")
    , ("Gamma", "\915"), ("Delta", "\916"), ("Theta", "\920"), ("Lambda", "\923"), ("Xi", "\926")
    , ("Pi", "\928"), ("Sigma", "\931"), ("Upsilon", "\933"), ("Phi", "\934"), ("Psi", "\936")
    , ("Omega", "\937"), ("aleph", "\8501")
    , ("leq", "\8804"), ("geq", "\8805"), ("neq", "\8800"), ("equiv", "\8801"), ("approx", "\8776")
    , ("infty", "\8734"), ("dots", "\8230"), ("cdots", "\8943"), ("vdots", "\8942")
    , ("leftarrow", "\8592"), ("rightarrow", "\8594"), ("leftrightarrow", "\8596")
    , ("Leftarrow", "\8656"), ("Rightarrow", "\8658"), ("Leftrightarrow", "\8660")
    , ("longrightarrow", "\10230"), ("longleftarrow", "\10229"), ("longleftrightarrow", "\10231")
    , ("Longrightarrow", "\10233"), ("Longleftarrow", "\10232"), ("Longleftrightarrow", "\10234")
    , ("mapsto", "\8614"), ("longmapsto", "\10236"), ("leadsto", "\8669")
    , ("nrightarrow", "\8603"), ("nleftarrow", "\8602"), ("nleftrightarrow", "\8622")
    , ("nRightarrow", "\8655"), ("nLeftarrow", "\8653"), ("nLeftrightarrow", "\8654")
    , ("oplus", "\8853"), ("ominus", "\8854"), ("odot", "\8857"), ("otimes", "\8855"), ("oslash", "\8856")
    , ("bot", "\8869"), ("top", "\8868"), ("models", "\8872")
    , ("in", "\8712"), ("notin", "\8713"), ("subset", "\8834"), ("supset", "\8835")
    , ("subseteq", "\8838"), ("supseteq", "\8839"), ("cap", "\8745"), ("cup", "\8746")
    , ("wedge", "\8743"), ("vee", "\8744"), ("neg", "\172"), ("forall", "\8704"), ("exists", "\8707")
    , ("emptyset", "\8709"), ("partial", "\8706"), ("nabla", "\8711"), ("sum", "\8721")
    , ("prod", "\8719"), ("int", "\8747"), ("surd", "\8730"), ("ll", "\8810"), ("gg", "\8811")
    , ("bullet", "\8226"), ("circ", "\8728"), ("parallel", "\8741"), ("sim", "\8764")
    , ("clubsuit", "\9827"), ("heartsuit", "\9829"), ("spadesuit", "\9824"), ("diamondsuit", "\9830")
    ]

-- | The text with the characters that HTML treats specially replaced.
escape :: String -> String
escape = concatMap f
    where
        f '&'  = "&amp;"
        f '<'  = "&lt;"
        f '>'  = "&gt;"
        f '"'  = "&quot;"
        f '\'' = "&#39;"
        f c    = [c]

-- | The address of an image: like a link, and also a @data:@ address of an
-- image (as made by @embedimages), as long as it is nothing but Base64.
safeImage :: String -> String
safeImage u = case stripPrefix "data:image/" u of
    Just r | Just rest <- stripPrefix' r, not (null rest), all isBase64 rest -> u
           | otherwise -> "#"
    Nothing -> safeUrl u
    where
        stripPrefix' r = case break (== ';') r of
            (kind, ';' : 'b' : 'a' : 's' : 'e' : '6' : '4' : ',' : rest)
                | kind `elem` ["png", "jpeg", "gif", "webp", "svg+xml"] -> Just rest
            _ -> Nothing
        isBase64 c = isAlphaNum c && isAscii c || c `elem` "+/="

-- | A url that is safe to put into a link: relative, or with a harmless
-- scheme.  Anything else (@javascript:@, @data:@) becomes @#@.
safeUrl :: String -> String
safeUrl u
    | not (null scheme), ':' `elem` before = if map lower scheme `elem` ["http", "https", "mailto", "ftp"] then u else "#"
    | otherwise = u
    where
        before = takeWhile (`notElem` "/?#") u
        scheme = takeWhile (/= ':') before
        lower c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

defaultStyle :: String
defaultStyle = unlines
    [ ":root { color-scheme: light dark; }"
    , "body { overflow-wrap: break-word; }"
    , ".table-wrap { overflow-x: auto; max-width: 100%; }"
    , "body { max-width: 46em; margin: 2em auto; padding: 0 1em; font-family: serif; line-height: 1.5; }"
    , "header { text-align: center; margin-bottom: 2em; }"
    , "h1.title { margin-bottom: 0.2em; }"
    , ".authors, .date { margin: 0.2em 0; }"
    , ".abstract { margin: 1em 3em; font-size: 0.95em; }"
    -- on a narrow screen the page padding is enough
    , "@media (max-width: 40em) { .abstract { margin: 1em 0.5em; } }"
    , "pre { background: #f4f4f4; padding: 0.6em 0.8em; overflow-x: auto; }"
    , "code { font-family: monospace; }"
    , "table { border-collapse: collapse; margin: 1em auto; }"
    , "td, th { padding: 0.2em 0.6em; overflow-wrap: anywhere; }"
    , "caption { margin-bottom: 0.4em; } caption.bottom { caption-side: bottom; }"
    , "tr.b1 > * { border-bottom: 1px solid; } tr.b2 > * { border-bottom: 3px double; }"
    , "table.top1 { border-top: 1px solid; } table.top2 { border-top: 3px double; }"
    , ".sc { font-variant: small-caps; }"
    , "main.letter { max-width: 40em; }"
    , ".letter .sender { text-align: right; margin-bottom: 2em; }"
    , ".letter .date { text-align: right; }"
    , ".letter .recipient { margin: 2em 0; }"
    , ".letter .subject { font-weight: bold; }"
    , ".letter .closing { margin-top: 2em; margin-bottom: 3em; }"
    , ".num { margin-right: 0.4em; }"
    , "a.cite { text-decoration: none; } ol.bib li { margin: 0.3em 0; }"
    , "nav.pages { display: flex; justify-content: space-between; margin: 1em 0; }"
    , "sup.fnref { font-size: 0.75em; } sup.fnref a, a.back { text-decoration: none; }"
    , "section.notes { margin-top: 2em; border-top: 1px solid #ccc; font-size: 0.9em; }"
    , "figcaption { font-size: 0.95em; }"
    , "nav.toc { margin: 1.5em 0; } nav.toc ol { list-style: none; padding-left: 1.2em; } nav.toc > ol { padding-left: 0; }"
    , "nav.toc a { text-decoration: none; }"
    , ".footnote { font-size: 0.85em; } .footnote::before { content: \" (\"; } .footnote::after { content: \")\"; }"
    , "ul.advise { list-style: none; padding-left: 1.5em; font-family: sans-serif; font-size: 0.95em; }"
    , "ul.advise li::before { content: \"\\2192  \"; margin-left: -1.5em; }"
    , "dl.items dt { float: none; }"
    , ".arrow .sym { font-weight: bold; margin-right: 0.3em; }"
    , ".error { color: #b00020; }"
    , "figure { text-align: center; margin: 1em 0; } img { max-width: 100%; }"
    , ".colbreak { break-after: column; }"
    , ".pagebreak { break-after: page; }"
    , ".math { overflow-x: auto; overflow-y: hidden; padding: 0.3em 0; }"
    , ".eqn { display: grid; grid-template-columns: 1fr auto 1fr; align-items: center; }"
    , ".eqn > math { grid-column: 2; }"
    , ".eqn > .tag { grid-column: 3; justify-self: end; }"
    , "math { font-family: 'Latin Modern Math', 'STIX Two Math', 'Cambria Math', 'Noto Sans Math', math; font-size: 1.08em; }"
    -- last, so that it wins over the light colours above
    , "@media (prefers-color-scheme: dark) {"
    , "  pre { background: #2b2b2b; }"
    , "  .error { color: #ff6b81; }"
    , "  section.notes { border-top-color: #555; }"
    , "}"
    -- on paper: light colours whatever the reader prefers, no scrolling and no
    -- navigation, the address of a link, no heading alone at the end of a page
    , "@page { margin: 2cm; }"
    , "@media print {"
    , "  :root { color-scheme: light; }"
    , "  body { max-width: none; margin: 0; padding: 0; font-size: 11pt; line-height: 1.4; }"
    , "  nav.pages, a.back { display: none; }"
    , "  a { color: inherit; }"
    , "  a.named[href^=\"http\"]::after { content: \" (\" attr(href) \")\"; font-size: 0.85em; overflow-wrap: anywhere; }"
    , "  h1, h2, h3, h4 { break-after: avoid; }"
    , "  h1.chapter, h1.part { break-before: page; }"
    , "  figure, tr, pre, .math, section.notes { break-inside: avoid; }"
    , "  pre { white-space: pre-wrap; overflow: visible; background: #f4f4f4; }"
    , "  .table-wrap, .math { overflow: visible; }"
    , "  .error { color: #b00020; }"
    , "  section.notes { border-top-color: #ccc; }"
    , "  td, th { -webkit-print-color-adjust: exact; print-color-adjust: exact; }"
    , "}"
    ]

-- | The text of some HTML, without its tags.
stripTags :: String -> String
stripTags ('<' : r) = stripTags (drop 1 (dropWhile (/= '>') r))
stripTags (c : r)   = c : stripTags r
stripTags []        = []

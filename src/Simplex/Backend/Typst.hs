{-# LANGUAGE Haskell2010 #-}

-- | An experimental backend for Typst.  It writes the core of the language:
-- headings, paragraphs, text markup, lists, tables, code blocks, images,
-- figures, columns, links, footnotes, references to sections and figures,
-- the table of contents, citations and the bibliography (Typst reads the
-- @.bib@ files itself).  What only makes sense for TeX is left out: the
-- @preamble, lengths, @latex blocks and page styles.  Math is converted when
-- it is made of the common symbols and operators; math that is not shown as
-- code.
module Simplex.Backend.Typst (
        typstBackend, typstMath, typstText
    ) where

import Simplex.Parser hiding (Math, Verb)
import qualified Simplex.Parser as P
import Simplex.Config (specialCommands, knownCommands, knownLengths, defaultOpening)
import Simplex.ConfigData
import Simplex.Commands (Cmd (..))
import Simplex.Backend
import Simplex.Backend.HTML (languageCode, safeUrl, symbols, textSymbols, typography)
import Simplex.Bib (bibFileNames, validKey)
import Simplex.Inline
import Simplex.MathML (cleanFormula)

import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isSpace)
import Data.List (intercalate, isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe, isJust)

-- | Writes documents as Typst.
typstBackend :: Backend
typstBackend = Backend {
        bHead         = typstHead,
        bFoot         = typstFoot,
        bResolve      = True,
        bNativeNotes  = True,
        bNotes        = const "",
        bHeading      = typstHeading,
        bToc          = typstToc,
        bSplit        = \_ _ -> False,
        bTarget       = \_ _ l -> l,
        bParagraph    = \s -> guardStart (typstText s) ++ "\n\n",
        bRule         = "#line(length: 100%)\n\n",
        bArrow        = \a s -> "#pad(left: 1em)[" ++ arrow a ++ " " ++ typstText s ++ "]\n\n",
        bDefine       = \w s -> "#strong[" ++ typstText w ++ "] " ++ typstText s ++ "\n\n",
        bRemark       = \w s -> "#underline[" ++ typstText w ++ "] " ++ typstText s ++ "\n\n",
        bAdvise       = \l -> concat [ "#pad(left: 1em)[\8594 " ++ typstText i ++ "]\n" | i <- l ] ++ "\n",
        bList         = \t is -> typstList 0 t is ++ "\n",
        bDescription  = typstDescription,
        bVerbatim     = typstVerbatim,
        bTable        = typstTable,
        bUnknownBlock = \t -> "#text(fill: red)[Unknown Block: " ++ typstStr' t ++ "]\n\n",
        bCommand      = typstCommand
    }

arrow :: Arrow -> String
arrow a = case a of
    Implies       -> "\8658"
    NotImplies    -> "\8655"
    ImpliedBy     -> "\8656"
    NotImpliedBy  -> "\8653"
    Equivalent    -> "\8660"
    NotEquivalent -> "\8654"

------------------------------------------------------------------------
-- The document

typstHead :: Config -> [Block] -> [(String, String)] -> String
typstHead cfg _ props = concat
    [ "#set document(", intercalate ", " docFields, ")\n"
    , "#set page(paper: \"a4\"", margins, if isJust (lookup "landscape" props) then ", flipped: true" else "", ")\n"
    , "#set text(", intercalate ", " (textFields), ")\n"
    , "#set par(justify: true", if isJust (lookup "doublespacing" props) then ", leading: 1.4em" else "", ")\n"
    , "#show table: set par(justify: false)\n#show table: set text(hyphenate: true)\n"
    , if doNumberSections cfg then "#set heading(numbering: \"1.1\")\n" else ""
    , if doNewPageOnTopLevelHeading cfg
        then "#show heading.where(level: 1): it => { pagebreak(weak: true); it }\n" else ""
    , "\n"
    , if oPage cfg == 0 && not letter then titleBlock else ""
    , if letter && oPage cfg == 0 then letterHead cfg props else ""
    ]
    where
        letter = oLetter cfg
        docFields = [ "title: [" ++ typstText (parseInline (unwords (lines t))) ++ "]" | Just t <- [lookup "title" props] ]
                    ++ [ "author: (" ++ intercalate ", " [ typstStr' a ++ "" | a <- lines as ] ++ ",)"
                       | Just as <- [lookup "authors" props], not (null (lines as)) ]
        textFields = [ "size: " ++ s | Just s <- [lookup "fontsize" props >>= validLength] ]
                     ++ [ "lang: " ++ typstStr' l | Just l <- [lookup "language" props >>= languageCode] ]
                     ++ [ "lang: \"en\"" | not (isJust (lookup "language" props)) ]
        margins = case lookup "margins" props of
            Just v | [t, r, b, l] <- words v, all (isJust . validLength) [t, r, b, l] ->
                ", margin: (top: " ++ t ++ ", right: " ++ r ++ ", bottom: " ++ b ++ ", left: " ++ l ++ ")"
            _ -> ""
        dateValue = case lookup "date" props of
            Just d -> Just d
            Nothing | isJust (lookup "title" props), not (null (oToday cfg)) -> Just (oToday cfg)
            _ -> Nothing
        titleBlock = case (lookup "title" props, lookup "authors" props, dateValue) of
            (Nothing, Nothing, Nothing) -> ""
            (t, a, d) -> "#align(center)[\n"
                ++ maybe "" (\x -> "  #text(size: 17pt, weight: \"bold\")[" ++ lns x ++ "]\n  #v(0.4em)\n") t
                ++ maybe "" (\x -> "  " ++ intercalate ", " (map (typstText . parseInline) (lines x)) ++ "\n  #v(0.2em)\n") a
                ++ maybe "" (\x -> "  " ++ lns x ++ "\n") d
                ++ "]\n\n"
                ++ maybe "" (\x -> "#pad(x: 2em)[\n  #align(center)[#strong[Abstract]]\n  " ++ typstText (parseInline x) ++ "\n]\n\n")
                         (lookup "abstract" props)
        lns = intercalate " \\\n" . map (typstText . parseInline) . lines

-- | A length that Typst knows (a number and a unit).
validLength :: String -> Maybe String
validLength s
    | not (null num), unit `elem` ["pt", "mm", "cm", "in", "em", "%"] = Just s
    | otherwise = Nothing
    where (num, unit) = span (\c -> isDigit c || c == '.') s

-- | The top of a letter: the sender, the date, the recipient, the subject
-- and the opening.
letterHead :: Config -> [(String, String)] -> String
letterHead cfg props = concat
    [ block (\x -> "#align(right)[" ++ x ++ "]") (joined (fmap (\n -> "#strong[" ++ lns n ++ "]") (lookup "signature" props))
                                                          (fmap lns (lookup "address" props)))
    , maybe "" (\d -> "#align(right)[" ++ lns d ++ "]\n\n") date
    , maybe "" (\r -> lns r ++ "\n\n") (lookup "recipient" props)
    , maybe "" (\x -> "#strong[" ++ lns x ++ "]\n\n") (lookup "subject" props)
    , lns (fromMaybe defaultOpening (lookup "opening" props)) ++ "\n\n"
    ]
    where
        date = case lookup "date" props of
            Just d -> Just d
            Nothing | not (null (oToday cfg)) -> Just (oToday cfg)
            _ -> Nothing
        block f content = if null content then "" else f content ++ "\n\n"
        joined a b = intercalate " \\\n" (maybe [] (: []) a ++ maybe [] (: []) b)
        lns = intercalate " \\\n" . map (typstText . parseInline) . lines

typstFoot :: Config -> [Note] -> String
typstFoot opt _ = (if oFigure opt then "])\n" else "")
    ++ (if oColumns opt > 0 then "]\n" else "")
    ++ letterFoot opt

letterFoot :: Config -> String
letterFoot opt
    | oLetter opt && oPage opt == oPages opt - 1 =
        lns (oLetterClosing opt) ++ "\n\n"
        ++ (if null (oLetterSignature opt) then "" else lns (oLetterSignature opt) ++ "\n")
    | otherwise = ""
    where lns = intercalate " \\\n" . map (typstText . parseInline) . lines

------------------------------------------------------------------------
-- Headings and the table of contents

-- | The level of a heading in Typst: the parts are 1, the chapters 1 (or 2
-- after parts), the sections the first level that is left.
level :: Config -> Heading -> Int
level cfg h = max 1 (headingRank h + fromEnum (oHasParts cfg) + fromEnum (oHasChapters cfg))

typstHeading :: Config -> HeadingInfo -> [Inline] -> String
typstHeading cfg info s = case hLevel info of
    HPart -> "#heading(level: " ++ show lvl ++ ", numbering: none)[" ++ typstText s ++ "]\n\n"
    _     -> replicate lvl '=' ++ " " ++ typstText s ++ "\n\n"
    where lvl = level cfg (hLevel info)

typstToc :: Config -> [(String, String)] -> [(HeadingInfo, [Inline])] -> String
typstToc cfg props entries
    | null entries = ""
    | otherwise = "#outline(depth: " ++ show (max 1 (level cfg' depthLevel)) ++ ")\n\n"
    where
        cfg' = cfg
        depth = fromMaybe 3 (lookup "tocdepth" props >>= readInt)
        depthLevel = case depth of
            -1 -> HPart
            0  -> HChapter
            1  -> HSection
            2  -> HSubsection
            _  -> HSubsubsection

readInt :: String -> Maybe Int
readInt v = case reads v of
    [(n, "")] -> Just n
    _         -> Nothing

------------------------------------------------------------------------
-- Lists

typstList :: Int -> ItemType -> [ListItem] -> String
typstList depth t is = items is
    where
        marker = case t of Itemize -> "- "; Enumerate -> "+ "
        pad = replicate (2 * depth) ' '
        items (LItem x : rest) =
            let (nested, rest') = span isList rest
            in  pad ++ marker ++ typstText x ++ "\n"
                ++ concat [ typstList (depth + 1) t' l | LList t' l <- nested ] ++ items rest'
        items (LList t' l : rest) = typstList (depth + 1) t' l ++ items rest
        items [] = ""
        isList (LList _ _) = True
        isList _           = False

typstDescription :: DescKind -> [([Inline], [Inline])] -> String
typstDescription k l = concat [ "/ " ++ term dt ++ ": " ++ typstText (trimLead dd) ++ "\n" | (dt, dd) <- l ] ++ "\n"
    where
        -- the explanation starts after the space that separated it from the term
        trimLead (Text t : r) = case dropWhile isSpace t of
            "" -> trimLead r
            t' -> Text t' : r
        trimLead r = r
        term dt = case k of
            Description  -> typstText dt
            DescribeItems -> "#strong[" ++ typstText dt ++ "]"

------------------------------------------------------------------------
-- Verbatim blocks

typstVerbatim :: String -> String -> String
typstVerbatim name l = case name of
    "math"     -> display
    "equation" -> display
    "$"        -> display
    "error"    -> "#text(fill: red)[Exception: " ++ typstText [Text (unwords (lines l))] ++ "]\n\n"
    "latex"    -> "// LaTeX block left out\n\n"
    "comment"  -> comment
    "%"        -> comment
    "table"    -> raw ""
    _ | name `elem` ["ascii", "verbatim", "!"] -> raw ""
      | not (null name), all isAlphaNum name, name `notElem` ["code", "text"] -> raw name
      | otherwise -> raw ""
    where
        -- the labels of a formula are anchors (references to them link there),
        -- and its tag is written at its right
        display = case cleanFormula l of
            Just (src, rows) ->
                let labels = concatMap fst rows
                    tags = concatMap snd rows
                    anchors = concat [ "#metadata(none) <" ++ k ++ ">\n" | k <- labels, validLabel k ]
                    tagText = case tags of
                        [(star, t)] | all (`notElem` "\\{}$^_%&#~\"") t -> " quad " ++ (if star then "" else "(") ++ "\"" ++ t ++ "\"" ++ (if star then "" else ")")
                        _ -> ""
                in  anchors ++ case typstMath src of
                    Just m | length tags <= 1 -> "$ " ++ m ++ tagText ++ " $\n\n"
                    _ -> raw ""
            Nothing -> raw ""
        comment = unlines (map ("// " ++) (lines l)) ++ "\n"
        raw lang = fence ++ lang ++ "\n" ++ l ++ (if "\n" `isSuffixOf` l then "" else "\n") ++ fence ++ "\n\n"
        -- a fence that the text itself does not contain
        fence = replicate (max 3 (longestTicks l + 1)) '`'

-- | The longest run of backticks in a text.
longestTicks :: String -> Int
longestTicks = go 0 0
    where
        go best _ [] = best
        go best cur (c : r)
            | c == '`'  = let cur' = cur + 1 in go (max best cur') cur' r
            | otherwise = go best 0 r

------------------------------------------------------------------------
-- Tables

typstTable :: Table -> PTable -> String
typstTable (_, []) _ = ""
typstTable (topts, _) (PTable topCaption bottomCaption rows) =
    wrap ("#table(\n  columns: " ++ show ncols ++ ",\n  stroke: none,\n"
          ++ alignment ++ "  inset: (x: 0.6em, y: 0.35em),\n"
          ++ top ++ concatMap row rows' ++ ")")
    where
        rows' = dropCovered (drop (if topRule then 1 else 0) rows)
        -- Typst places a cell in the next free slot by itself, so the empty
        -- placeholders that stand under a rowspan cell must not be emitted.
        dropCovered = go ([] :: [(Int, Int)]) where
            go _ [] = []
            go occ ((t, cs) : rest) = (t, cs') : go occ' rest
                where
                    (cs', added) = walk 0 cs
                    occ' = added ++ [ (c, n - 1) | (c, n) <- occ, n > 1 ]
                    walk _ [] = ([], [])
                    walk pos (cell@(Cell _ _ cn rn _ _ _, _) : more)
                        | pos `elem` map fst occ = walk (pos + cn) more
                        | otherwise =
                            let (ks, ad) = walk (pos + cn) more
                            in (cell : ks, [ (c, rn - 1) | rn > 1, c <- [pos .. pos + cn - 1] ] ++ ad)
        topRule = case rows of
            ((t, []) : _) -> t /= NoBorder
            _             -> False
        top = case rows of
            ((SingleBorder, []) : _) -> "  table.hline(),\n"
            ((DoubleBorder, []) : _) -> "  table.hline(stroke: 1.2pt),\n"
            _                        -> ""
        ncols = max 1 (maximum (0 : [ sum [ cs | (Cell _ _ cs _ _ _ _, _) <- cells ] | (_, cells) <- rows ]))
        letters = filter (`elem` "lcr") (tableDef topts)
        alignment
            | length letters == ncols = "  align: (" ++ intercalate ", " (map al letters) ++ ",),\n"
            | otherwise               = ""
        al c = case c of 'c' -> "center"; 'r' -> "right"; _ -> "left"
        row (t, cs) = concatMap cell cs ++ padding cs ++ ruleAfter t
        -- a short row would shift the following rows in Typst's flat cell list
        hasRowspan = or [ rs > 1 | (_, cells) <- rows, (Cell _ _ _ rs _ _ _, _) <- cells ]
        padding cs
            | hasRowspan || null cs = ""
            | otherwise = concat (replicate (ncols - sum [ cn | (Cell _ _ cn _ _ _ _, _) <- cs ]) "  [],\n")
        ruleAfter t = case t of
            SingleBorder -> "  table.hline(),\n"
            DoubleBorder -> "  table.hline(stroke: 1.2pt),\n"
            NoBorder     -> ""
        cell (Cell color align cspan rspan l r typ, text) =
            "  " ++ (if null params then "[" ++ content ++ "]," else "table.cell(" ++ intercalate ", " params ++ ")[" ++ content ++ "],") ++ "\n"
            where
                params = [ "colspan: " ++ show cspan | cspan > 1 ] ++ [ "rowspan: " ++ show rspan | rspan > 1 ]
                         ++ [ "fill: rgb(\"" ++ c ++ "\")" | Just x <- [color], Just c <- [lookup x colors] ]
                         ++ [ "align: " ++ a | Just x <- [align], Just a <- [lookup x [('l', "left"), ('r', "right"), ('c', "center")]] ]
                         ++ [ "stroke: (" ++ intercalate ", " ([ "left: 0.5pt" | l ] ++ [ "right: 0.5pt" | r ]) ++ ")" | l || r ]
                content = case (text, typ) of
                    (Raw c, P.Math) -> maybe (rawCode c) (\m -> "$" ++ m ++ "$") (typstMath c)
                    (Raw c, _)      -> rawCode c
                    (Marked is, Head) -> "#strong[" ++ typstText is ++ "]"
                    (Marked is, _)  -> typstText is
        colors = [ ("red", "#f8c8c8"), ("yellow", "#f8f0b0"), ("blue", "#c8d8f8")
                 , ("green", "#c8f0c8"), ("gray", "#e0e0e0") ]
        -- @tbl@ starts with the # of the call; inside the arguments of a figure there is none
        wrap tbl = case (topCaption, bottomCaption) of
            (Nothing, Nothing) -> tbl ++ "\n\n"
            (Just c, Nothing)  -> "#figure(\n" ++ drop 1 tbl ++ ",\n  kind: table,\n  caption: [" ++ typstText c ++ "],\n)\n\n"
            (_, Just c)        -> "#[\n#set figure.caption(position: bottom)\n#figure(\n" ++ drop 1 tbl ++ ",\n  kind: table,\n  caption: ["
                                  ++ typstText c ++ "],\n)\n]\n\n"

-- | Text as code: the text is a string of the raw element.
rawCode :: String -> String
rawCode c = "#raw(" ++ typstStr' (map nl c) ++ ")"
    where nl ch = if ch == '\n' then ' ' else ch

------------------------------------------------------------------------
-- Commands

typstCommand :: Config -> String -> [String] -> (Config, String)
typstCommand opt c args = case c of
    "image" -> case args of
        (x : _) -> (opt, imageCall x ++ "\n\n")
        []      -> (opt, "")
    "bibliography" -> (opt, typstBibliography opt)
    "figure" -> (opt { oFigure = True, oFigureNo = oFigureNo opt + 1 },
                 (if oFigure opt then "])\n" else "") ++ "#figure([\n")
    "endfigure"
        | oFigure opt -> (opt { oFigure = False }, "])\n\n")
        | otherwise   -> (opt, "")
    "caption"
        -- the caption ends the figure
        | oFigure opt -> (opt { oFigure = False },
                          "], caption: [" ++ typstText (parseInline (unwords args)) ++ "])\n\n")
        | otherwise   -> (opt, "")
    "columns" -> case args of
        (n : _) | all isDigit n, not (null n), read n >= (1 :: Int) ->
            (opt { oColumns = read n },
             (if oColumns opt > 0 then "]\n" else "") ++ "#columns(" ++ n ++ ")[\n")
        _ -> (opt, "")
    _ | c `elem` ["endcolumns", "reset"] ->
            if oColumns opt > 0 then (opt { oColumns = 0 }, "]\n") else (opt, "")
      | c == "colbreak" -> (opt, if oColumns opt > 0 then "#colbreak()\n" else "")
      | c `elem` ["pagebreak", "newpage", "clearpage"] -> (opt, "#pagebreak()\n\n")
      | c == "vfill" -> (opt, "#v(1fr)\n")
      | c == "hfill" -> (opt, "#h(1fr)\n")
      | c == "label", (x : _) <- args -> (opt, if validLabel x then "#metadata(none) <" ++ x ++ ">\n" else "")
      | c `elem` knownCommands -> (opt, "")
      -- the other commands only change the configuration; their TeX is dropped
      | Just cmd <- lookup c specialCommands -> (fst (cmdRun cmd opt args), "")
      | c `elem` map fst knownLengths -> (opt, "")
      | otherwise -> (opt, "#text(fill: red)[Unknown Command: " ++ typstStr' c ++ "]\n\n")
    where
        imageCall x = "#image(" ++ typstStr' x ++ concat (width ++ height) ++ ")"
        width  = [ ", width: " ++ w  | Just w <- [oImageWidth opt >>= validLength] ]
        height = [ ", height: " ++ h | Just h <- [oImageHeight opt >>= validLength] ]

-- | The list of references: Typst makes it from the files.  The style is
-- the one of IEEE (numbers, in the order of the first citation) unless the
-- BibTeX style names another one that Typst has.  @\\nocite{*}@ lists all the
-- entries.
typstBibliography :: Config -> String
typstBibliography opt = case oBibFile opt of
    Nothing -> ""
    Just names
        | null files -> ""
        | otherwise -> "#bibliography(" ++ list ++ ", style: " ++ typstStr' style ++ full ++ ")\n\n"
        where
            files = [ f | f <- bibFileNames names, all safeChar f ]
            list = case files of
                [f] -> typstStr' f
                _   -> "(" ++ intercalate ", " (map typstStr' files) ++ ",)"
            full = if oCiteAll opt then ", full: true" else ""
    where
        style = case fromMaybe "unsrt" (oBibStyle opt) of
            "alpha"    -> "alphanumeric"
            "apalike"  -> "apa"
            "ieeetr"   -> "ieee"
            _          -> "ieee"
        safeChar c = isAscii c && (isAlphaNum c || c `elem` "_-./")

-- | A label that Typst can have.
validLabel :: String -> Bool
validLabel l = not (null l) && all (\c -> isAscii c && (isAlphaNum c || c `elem` "_-:.")) l

------------------------------------------------------------------------
-- Text

-- | A string of Typst code.
typstStr' :: String -> String
typstStr' s = "\"" ++ concatMap f s ++ "\""
    where
        f '"'  = "\\\""
        f '\\' = "\\\\"
        f '\n' = "\\n"
        f c    = [c]

-- | The first character of a paragraph that would make it a list, a heading
-- or a term is written as a character.
guardStart :: String -> String
guardStart s = case s of
    (c : _) | c `elem` "-+=/" -> '\\' : s
    (c : _) | isDigit c, (ds, '.' : r) <- span isDigit s, not (null ds) -> ds ++ "\\." ++ r
    _ -> s

-- | An inline text as Typst markup.
typstText :: [Inline] -> String
typstText = go
    where
        -- the ligatures are made over a whole run of text
        go (Text a : rest) = let (more, rest') = span isText rest
                             in  esc (typography (map nl (a ++ concat [ t | Text t <- more ]))) ++ go rest'
        go (n : rest)      = node n ++ go rest
        go []              = ""
        isText (Text _) = True
        isText _        = False

        node (Text s)   = esc (typography (map nl s))
        node (Tex s)    = texSymbol s
        node (Math m _) = case typstMath m of
            Just t  -> "$" ++ t ++ "$"
            Nothing -> rawCode ("$" ++ m ++ "$")
        node (Emph is _)      = "#emph[" ++ typstText is ++ "]"
        node (Bold is _)      = "#strong[" ++ typstText is ++ "]"
        node (SmallCaps is _) = "#smallcaps[" ++ typstText is ++ "]"
        node (Underline is _) = "#underline[" ++ typstText is ++ "]"
        node (Verb _ m _)     = rawCode m
        node (Footnote is _)  = "#footnote[" ++ typstText is ++ "]"
        node (FootnoteLink u t _) = "#footnote[" ++ link u (Just (rawCode u)) ++ maybe "" ((" \8211 " ++) . typstText . lead) t ++ "]"
        node (Link u t _)     = link u (fmap (typstText . lead) t)
        node (LinkCode u t _) = link u (Just (rawCode u ++ maybe "" ((" \8211 " ++) . typstText . lead) t))
        node (At _) = ""
        node (NoteRef _) = ""
        node (NumRef l n _)
            | validLabel l = "#link(<" ++ l ++ ">)[" ++ esc (if null n then l else n) ++ "]"
            | otherwise    = esc (if null n then l else n)
        node (Ref l)     = esc l
        node (PageRef l) = esc l
        -- Typst has citations of its own, and groups the ones in a row
        node (CiteNum items note) = concatMap cite (zip [0 :: Int ..] items)
            where
                cite (i, (k, Just _))
                    | typstKey k = (if i > 0 then " " else "") ++ "#cite(<" ++ k ++ ">"
                                   ++ (if i == length items - 1 then maybe "" (\n -> ", supplement: [" ++ esc n ++ "]") note else "") ++ ")"
                cite (_, (_, _)) = "#text(fill: red)[?]"
        node (Cite ks _ _) = "[" ++ esc (intercalate "," ks) ++ "]"
        node (NoCite ks _) = concat [ "#cite(<" ++ k ++ ">, form: none)" | k <- ks, typstKey k ]

        nl c = if c == '\n' then ' ' else c
        -- the text after a url starts with the space that separated them
        lead = dropWhile (\n -> case n of { Text c -> all isSpace c; _ -> False })
        link u body = "#link(" ++ typstStr' (safeUrl u) ++ ")" ++ maybe "" (\b -> "[" ++ b ++ "]") body

-- | A key that Typst can use as a label.
typstKey :: String -> Bool
typstKey k = validKey k && all (\c -> isAlphaNum c || c `elem` "_-:.") k

-- | The characters that Typst markup would take for markup.
esc :: String -> String
esc = go
    where
        go [] = []
        go ('/' : r@(c : _)) | c `elem` "/*" = '\\' : '/' : go r
        go (c : r)
            | c `elem` "\\#$*_@<>`[]~" = '\\' : c : go r
            | otherwise = c : go r

-- | A TeX symbol that the inline parser made, as Typst.
texSymbol :: String -> String
texSymbol s
    | Just r <- stripPrefix "\\ensuremath{" s, Just inner <- stripSuffix "}" r =
        case stripPrefix "\\" inner of
            Just name | Just ch <- lookup name symbols -> ch
            _ -> maybe (rawCode inner) (\m -> "$" ++ m ++ "$") (typstMath inner)
    | Just r <- stripPrefix "\\text{\\" s, Just name <- stripSuffix "}" r =
        fromMaybe "" (lookup name textSymbols)
    | otherwise = case s of
        "~"                     -> "\160"
        "\\newline "            -> " \\\n"
        "\\\\ "                 -> " \\\n"
        "\\$"                   -> "\\$"
        "\\_"                   -> "\\_"
        "\\textbackslash{}"     -> "\\\\"
        "\\textbackslash{}\\textless{}" -> "\\\\\\<"
        "\\textbackslash{}("    -> "\\\\("
        -- page numbers have no meaning here
        _ | "\\pageref{" `isPrefixOf` s || "\\the" `isPrefixOf` s -> ""
        _                       -> esc s
    where stripSuffix suf str = if suf `isSuffixOf` str then Just (take (length str - length suf) str) else Nothing

------------------------------------------------------------------------
-- Math

-- | TeX math as Typst math, when it is made of what is known: letters and
-- digits, the usual operators, Greek letters, fractions, roots, sub- and
-- superscripts, groups, the big operators and a few functions.  Gives
-- nothing for the rest, which is then shown as code.
typstMath :: String -> Maybe String
typstMath src = fmap (unwords . words) (toks (stripEnsure src))
    where
        stripEnsure t = case stripPrefix "\\ensuremath{" t of
            Just rest -> let (inner, after) = group 1 rest in stripEnsure inner ++ stripEnsure after
            Nothing -> case t of
                (c : r) -> c : stripEnsure r
                []      -> []
        -- the text up to the brace that closes the group, and the rest
        group :: Int -> String -> (String, String)
        group _ [] = ([], [])
        group d (c : r)
            | c == '{'  = let (a, b) = group (d + 1) r in (c : a, b)
            | c == '}'  = if d == 1 then ([], r) else let (a, b) = group (d - 1) r in (c : a, b)
            | otherwise = let (a, b) = group d r in (c : a, b)

        toks :: String -> Maybe String
        toks [] = Just ""
        toks (c : r)
            | isSpace c = fmap (' ' :) (toks r)
            | isAlpha c && isAscii c = fmap ((' ' : c : " ") ++) (toks r)
            | isDigit c || c == '.' = fmap (c :) (toks r)
            | c `elem` "+-=<>!,;:|'()[]/*" = fmap (c :) (toks r)
            | c == '^' || c == '_' = scripts c r
            | c == '{' = let (inner, after) = group 1 r
                         in  do i <- toks inner
                                a <- toks after
                                return ("(" ++ i ++ ")" ++ a)
            | c == '\\' = command r
            | otherwise = Nothing

        -- an argument of a script: a group or one token
        scripts c r = case r of
            ('{' : more) -> let (inner, after) = group 1 more
                            in  do i <- toks inner
                                   a <- toks after
                                   return (c : "(" ++ i ++ ")" ++ a)
            ('\\' : more) -> let (name, rest) = span isAlpha more
                             in  do n <- cmd name
                                    a <- toks rest
                                    return (c : "(" ++ n ++ ")" ++ a)
            (d : more) | isAlphaNum d && isAscii d -> fmap ((c : "(" ++ [d] ++ ")") ++) (toks more)
            _ -> Nothing

        command r = case span isAlpha r of
            ("", c : more) | c `elem` ",;: !" -> fmap (' ' :) (toks more)
                           | c `elem` "{}%&_#$" -> fmap (['\\', c] ++) (toks more)
            ("frac", rest) -> two "frac" rest
            ("dfrac", rest) -> two "frac" rest
            ("binom", rest) -> two "binom" rest
            ("sqrt", rest) -> one "sqrt" rest
            ("text", rest) -> case dropWhile isSpace rest of
                ('{' : more) -> let (inner, after) = group 1 more
                                in  fmap (("\"" ++ filter (`notElem` "\"\\") inner ++ "\"") ++) (toks after)
                _ -> Nothing
            (name, rest) -> do n <- cmd name
                               fmap ((" " ++ n ++ " ") ++) (toks rest)

        one f rest = case dropWhile isSpace rest of
            ('{' : more) -> let (inner, after) = group 1 more
                            in  do i <- toks inner
                                   a <- toks after
                                   return (f ++ "(" ++ i ++ ")" ++ a)
            _ -> Nothing
        two f rest = case dropWhile isSpace rest of
            ('{' : more) -> let (a1, after1) = group 1 more
                            in  case dropWhile isSpace after1 of
                                  ('{' : more2) -> let (a2, after2) = group 1 more2
                                                   in  do x <- toks a1
                                                          y <- toks a2
                                                          z <- toks after2
                                                          return (f ++ "(" ++ x ++ ", " ++ y ++ ")" ++ z)
                                  _ -> Nothing
            _ -> Nothing

        cmd name = lookup name mathNames

-- | The TeX commands of math that have a name in Typst.
mathNames :: [(String, String)]
mathNames =
    [ (n, n) | n <- words "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega Gamma Delta Theta Lambda Xi Pi Sigma Upsilon Phi Psi Omega sin cos tan cot sec csc sinh cosh tanh log ln exp lim max min sup inf det gcd dim ker times div partial nabla forall exists in subset supset equiv approx sim cup" ]
    ++ [ ("varepsilon", "epsilon.alt"), ("varphi", "phi.alt"), ("vartheta", "theta.alt")
       , ("infty", "infinity"), ("cdot", "dot"), ("pm", "plus.minus"), ("mp", "minus.plus")
       , ("leq", "<="), ("le", "<="), ("geq", ">="), ("ge", ">="), ("neq", "!="), ("ne", "!=")
       , ("ll", "<<"), ("gg", ">>"), ("to", "->"), ("rightarrow", "->"), ("leftarrow", "<-")
       , ("leftrightarrow", "<->"), ("Rightarrow", "=>"), ("Leftarrow", "<="), ("Leftrightarrow", "<=>")
       , ("mapsto", "|->"), ("sum", "sum"), ("prod", "product"), ("int", "integral")
       , ("oint", "integral.cont"), ("ldots", "dots.h"), ("dots", "dots.h"), ("cdots", "dots.h.c")
       , ("vdots", "dots.v"), ("ddots", "dots.down"), ("emptyset", "nothing"), ("cap", "inter")
       , ("subseteq", "subset.eq"), ("supseteq", "supset.eq"), ("notin", "in.not"), ("wedge", "and")
       , ("vee", "or"), ("neg", "not"), ("circ", "compose"), ("bullet", "bullet"), ("aleph", "aleph")
       , ("langle", "chevron.l"), ("rangle", "chevron.r"), ("quad", "quad"), ("qquad", "wide")
       , ("ell", "ell"), ("hbar", "\8463") ]

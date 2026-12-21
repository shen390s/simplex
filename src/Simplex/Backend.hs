{-# LANGUAGE Haskell2010 #-}

-- | The interface between the document tree and an output format.
--
-- A 'Backend' is a record of functions, one for each kind of block.  The
-- text of a block comes as a tree ("Simplex.Inline"), so a backend never
-- parses markup.  'renderDocument' walks the blocks of a document and
-- calls the backend; it knows nothing about the output format.  The LaTeX
-- backend is "Simplex.Backend.LaTeX".
module Simplex.Backend (
        Backend (..), Note, PTable (..), CellText (..), Heading (..), HeadingInfo (..), Arrow (..), DescKind (..), ListItem (..),
        renderDocument, blockTexts
    ) where

import Simplex.Parser
import qualified Simplex.Parser as P
import Simplex.Config (config)
import Simplex.ConfigData
import Simplex.Inline
import Simplex.Table (mkAsciiTable)

import Data.Char (isSpace)
import Data.List (intercalate, mapAccumL)

-- | The levels of headings.
data Heading = HPart | HChapter | HSection | HSubsection | HSubsubsection
    deriving (Eq, Show)

-- | What a backend is told about a heading besides its level and text: its
-- place among the blocks (a stable number for an anchor) and its section
-- number (empty when sections are not numbered).
data HeadingInfo = HeadingInfo {
        hLevel  :: Heading,
        hIndex  :: Int,
        hNumber :: String
    } deriving (Eq, Show)

-- | The paragraphs that start with an arrow (@=>@, @<=>@, ...).
data Arrow = Implies | NotImplies | ImpliedBy | NotImpliedBy | Equivalent | NotEquivalent
    deriving (Eq, Show)

-- | A description list (@:@) or a list of described items (@::@).
data DescKind = Description | DescribeItems
    deriving (Eq, Show)

-- | An item of a list, or a list in a list.
data ListItem = LItem [Inline] | LList ItemType [ListItem]
    deriving (Eq, Show)

-- | The text of a table cell.  Cells that hold code or math are raw text;
-- the others have inline markup.
data CellText = Raw String | Marked [Inline]
    deriving (Eq, Show)

-- | A table with its texts parsed: the captions above and below, and the
-- rows (the cells are the same as in the 'Table').
data PTable = PTable {
        ptTop    :: Maybe [Inline],
        ptBottom :: Maybe [Inline],
        ptRows   :: [(RowType, [(Cell, CellText)])]
    } deriving (Eq, Show)

-- | An end note: its number and its text.
type Note = (Int, [Inline])

-- | What an output format has to be able to write.
--
-- The 'Config' is passed where the output depends on it; commands may
-- change it for the blocks that follow ('bCommand').
data Backend = Backend {
        -- | Everything before the first block: the document class, packages,
        -- the title.  Gets the configuration, the blocks (to see what the
        -- document uses) and the directives.
        bHead :: Config -> [Block] -> [(String, String)] -> String,
        -- | Everything after the last block, closing what is still open.
        -- Gets the end notes that have not been written yet.
        bFoot :: Config -> [Note] -> String,
        -- | Whether the backend wants references written as the number
        -- they stand for ('NumRef') and footnotes collected as end notes
        -- ('NoteRef', 'bNotes').  LaTeX does both itself.
        bResolve :: Bool,
        -- | The end notes collected so far, written where the @endnotes
        -- command is (only when 'bResolve' is set).
        bNotes :: [Note] -> String,
        bHeading :: Config -> HeadingInfo -> [Inline] -> String,
        -- | The table of contents (the @tableofcontents command): the
        -- directives and every heading of the document.
        bToc :: [(String, String)] -> [(HeadingInfo, [Inline])] -> String,
        bParagraph :: [Inline] -> String,
        bRule :: String,
        bArrow :: Arrow -> [Inline] -> String,
        -- | A term and its explanation (@:=@), and a remark (@:-@).
        bDefine :: [Inline] -> [Inline] -> String,
        bRemark :: [Inline] -> [Inline] -> String,
        bAdvise :: [[Inline]] -> String,
        bList :: ItemType -> [ListItem] -> String,
        bDescription :: DescKind -> [([Inline], [Inline])] -> String,
        -- | A @.name@ block: its name and its text as it is.
        bVerbatim :: String -> String -> String,
        -- | A table, as it was written and with its texts parsed.  A
        -- backend that sets 'bResolve' gets the references in the parsed
        -- texts resolved and the footnotes in them numbered.
        bTable :: Table -> PTable -> String,
        -- | A block with a control symbol that is not known.
        bUnknownBlock :: String -> String,
        -- | A command line: the command, its arguments, and the
        -- configuration after it.
        bCommand :: Config -> String -> [String] -> (Config, String)
    }

-- | The footnotes that have been numbered, and those not yet written out.
data Notes = Notes Int [Note]

-- | Writes a document.
renderDocument :: Backend -> Config -> Document -> String
renderDocument be cfg doc@(Document blocks props) =
    concat (bHead be cfg' blocks props : go cfg' (Notes 0 []) (zip [0 ..] blocks))
    where
        cfg' = config cfg doc
        heads = headings (doNumberSections cfg') blocks
        labels = labelTable heads blocks
        go opt (Notes _ pending) [] = [bFoot be opt pending]
        go opt st ((i, b) : bs) =
            let (opt', st', s) = renderBlock be props heads labels opt st i b
            in  s : go opt' st' bs

-- | The headings of a document, with the number of each: the chapter number
-- if there are chapters, then the section, subsection and subsubsection
-- numbers.  Parts are not numbered.
headings :: Bool -> [Block] -> [(Int, (HeadingInfo, [Inline]))]
headings numbered blocks = go (0, 0, 0, 0 :: Int) (zip [0 ..] blocks)
    where
        chapters = not (null [ () | BChapter _ <- blocks ])
        go _ [] = []
        go c ((i, b) : bs) = case level b of
            Just (h, s) -> let (c', n) = count h c
                           in  (i, (HeadingInfo h i (if numbered then n else ""), parseInline (dropWhile isSpace s))) : go c' bs
            Nothing     -> go c bs
        level b = case b of
            BPart s          -> Just (HPart, s)
            BChapter s       -> Just (HChapter, s)
            BSection s       -> Just (HSection, s)
            BSubsection s    -> Just (HSubsection, s)
            BSubsubsection s -> Just (HSubsubsection, s)
            _                -> Nothing
        -- the counters: chapter, section, subsection, subsubsection
        count h (c, s, ss, sss) = case h of
            HPart          -> ((c, s, ss, sss), "")
            HChapter       -> ((c + 1, 0, 0, 0), show (c + 1))
            HSection       -> ((c, s + 1, 0, 0), prefix [s + 1])
            HSubsection    -> ((c, s, ss + 1, 0), prefix [s, ss + 1])
            HSubsubsection -> ((c, s, ss, sss + 1), prefix [s, ss, sss + 1])
            where prefix ns = intercalate "." (map show ((if chapters then [c] else []) ++ ns))

-- | What each label of the document stands for: the number of the figure it
-- is in, else the number of the section before it.  A label with no number
-- (the sections are not numbered) is not in the list.
labelTable :: [(Int, (HeadingInfo, [Inline]))] -> [Block] -> [(String, String)]
labelTable heads blocks = go "" False (0 :: Int) (zip [0 ..] blocks)
    where
        go _ _ _ [] = []
        go sec fig n ((i, b) : bs) = case b of
            BCommand "figure" _    -> go sec True (n + 1) bs
            BCommand "endfigure" _ -> go sec False n bs
            BCommand "label" (l : _)
                | null num  -> go sec fig n bs
                | otherwise -> (l, num) : go sec fig n bs
                where num = if fig then show n else sec
            _ -> case lookup i heads of
                Just (info, _) | hLevel info /= HPart -> go (hNumber info) fig n bs
                _                                     -> go sec fig n bs

-- | Writes one block, and tells the configuration and the notes for the next
-- ones.
renderBlock :: Backend -> [(String, String)] -> [(Int, (HeadingInfo, [Inline]))] -> [(String, String)]
            -> Config -> Notes -> Int -> Block -> (Config, Notes, String)
renderBlock be props heads labels opt st i block = case block of
    BSection s       -> heading s
    BSubsection s    -> heading s
    BSubsubsection s -> heading s
    BPart s          -> heading s
    BChapter s       -> heading s
    BLine            -> same st (bRule be)

    BAny "=>"  s -> arrow Implies s
    BAny "=!>" s -> arrow NotImplies s
    BAny "<="  s -> arrow ImpliedBy s
    BAny "<!=" s -> arrow NotImpliedBy s
    BAny "<=>" s -> arrow Equivalent s
    BAny "<!>" s -> arrow NotEquivalent s
    BAny "%" _   -> same st ""
    BAny t _     -> same st (bUnknownBlock be t)

    BDefine w s -> let (st1, w') = text st w
                       (st2, s') = text st1 s
                   in  same st2 (bDefine be w' s')
    BRemark w s -> let (st1, w') = text st w
                       (st2, s') = text st1 s
                   in  same st2 (bRemark be w' s')
    BAdvise l   -> let (st', l') = mapAccumL text st l in same st' (bAdvise be l')

    BItems (Items t is) -> let (st', l) = listItems st is in same st' (bList be t l)
    BItems (Item _)     -> same st ""

    BDescription l   -> let (st', l') = pairs l in same st' (bDescription be Description l')
    BDescribeItems l -> let (st', l') = pairs l in same st' (bDescription be DescribeItems l')

    BVerbatim "table" l -> table (mkAsciiTable l)
    BVerbatim name l    -> same st (bVerbatim be name l)
    BTable t            -> table t

    BParagraph s -> let (st', s') = text st s in same st' (bParagraph be s')
    BCommand "tableofcontents" _ -> same st (bToc be props (map snd heads))
    BCommand "endnotes" _
        | bResolve be -> let Notes n pending = st in (opt, Notes n [], bNotes be pending)
    BCommand c args -> let (opt', s) = bCommand be opt c args in (opt', st, s)

    -- blocks the parser never produces today (BImport)
    _ -> same st ""
    where
        same st' s = (opt, st', s)

        -- a text: its references are resolved and its footnotes numbered, if
        -- the backend wants that
        text st' s
            | bResolve be = numberNotes st' (rewrite ref (parseInline s))
            | otherwise   = (st', parseInline s)
        ref n = case n of
            Ref l | Just num <- lookup l labels -> NumRef l num
            _                                   -> n

        heading s = case lookup i heads of
            Just (info, _) -> let (st', t) = text st (dropWhile isSpace s)
                              in  same st' (bHeading be opt info t)
            Nothing        -> same st ""
        arrow a s = let (st', t) = text st s in same st' (bArrow be a t)

        -- a table: the texts of the cells and the captions, in reading order
        table t@(topts, rows) =
            let (st1, top)  = optional st (tableCaptionTop topts)
                (st2, rows') = mapAccumL row st1 rows
                (st3, bot)  = optional st2 (tableCaptionBottom topts)
            in  same st3 (bTable be t (PTable top bot rows'))
        optional s Nothing  = (s, Nothing)
        optional s (Just c) = let (s', t) = text s c in (s', Just t)
        row s (rt, cells) = let (s', cells') = mapAccumL cell s cells in (s', (rt, cells'))
        cell s (c@(Cell _ _ _ _ _ _ typ), str)
            | typ == P.Verb || typ == P.Math = (s, (c, Raw str))
            | otherwise = let (s', t) = text s str in (s', (c, Marked t))

        pairs l = mapAccumL pair st l
        pair s (a, b) =
            let (s1, a') = text s a
                (s2, b') = text s1 b
            in  (s2, (a', b'))

        listItems s l = mapAccumL listItem s l
        listItem s (Item x)     = let (s', t) = text s x in (s', LItem t)
        listItem s (Items t is) = let (s', l) = listItems s is in (s', LList t l)

-- | Numbers the footnotes of a text, in order.  A footnote becomes a 'NoteRef'
-- and its text is kept for the end of the document.  A footnote inside a
-- footnote is left where it is.
numberNotes :: Notes -> [Inline] -> (Notes, [Inline])
numberNotes st [] = (st, [])
numberNotes st (x : xs) =
    let (st1, ys)   = node st x
        (st2, rest) = numberNotes st1 xs
    in  (st2, ys ++ rest)
    where
        node s inl = case inl of
            Footnote is _      -> note s is
            FootnoteLink u t _ -> note s [LinkCode u t True]
            Emph is c          -> wrap s (\i -> Emph i c) is
            Bold is c          -> wrap s (\i -> Bold i c) is
            SmallCaps is c     -> wrap s (\i -> SmallCaps i c) is
            Underline is c     -> wrap s (\i -> Underline i c) is
            Link u (Just is) c     -> wrap s (\i -> Link u (Just i) c) is
            LinkCode u (Just is) c -> wrap s (\i -> LinkCode u (Just i) c) is
            _                  -> (s, [inl])

        note (Notes k p) body = let k' = k + 1 in (Notes k' (p ++ [(k', body)]), [NoteRef k'])
        wrap s f is = let (s', is') = numberNotes s is in (s', [f is'])

-- | The texts of a block that have inline markup.
blockTexts :: Block -> [String]
blockTexts b = case b of
    BParagraph s     -> [s]
    BSection s       -> [s]
    BSubsection s    -> [s]
    BSubsubsection s -> [s]
    BChapter s       -> [s]
    BPart s          -> [s]
    BAdvise l        -> l
    BItems is        -> items is
    BDescription l   -> concat [ [a, c] | (a, c) <- l ]
    BDescribeItems l -> concat [ [a, c] | (a, c) <- l ]
    _                -> []
    where
        items (Item x)    = [x]
        items (Items _ l) = concatMap items l

{-# LANGUAGE Haskell2010 #-}

-- | The interface between the document tree and an output format.
--
-- A 'Backend' is a record of functions, one for each kind of block.  The
-- text of a block comes as a tree ("Simplex.Inline"), so a backend never
-- parses markup.  'renderDocument' walks the blocks of a document and
-- calls the backend; it knows nothing about the output format.  The LaTeX
-- backend is "Simplex.Backend.LaTeX".
module Simplex.Backend (
        Backend (..), Heading (..), Arrow (..), DescKind (..), ListItem (..),
        renderDocument, blockTexts
    ) where

import Simplex.Parser
import Simplex.Config (config)
import Simplex.ConfigData
import Simplex.Inline
import Simplex.Table (mkAsciiTable)

import Data.Char (isSpace)

-- | The levels of headings.
data Heading = HPart | HChapter | HSection | HSubsection | HSubsubsection
    deriving (Eq, Show)

-- | The paragraphs that start with an arrow (@=>@, @<=>@, ...).
data Arrow = Implies | NotImplies | ImpliedBy | NotImpliedBy | Equivalent | NotEquivalent
    deriving (Eq, Show)

-- | A description list (@:@) or a list of described items (@::@).
data DescKind = Description | DescribeItems
    deriving (Eq, Show)

-- | An item of a list, or a list in a list.
data ListItem = LItem [Inline] | LList ItemType [ListItem]
    deriving (Eq, Show)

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
        bFoot :: Config -> String,
        bHeading :: Config -> Heading -> [Inline] -> String,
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
        bTable :: Table -> String,
        -- | A block with a control symbol that is not known.
        bUnknownBlock :: String -> String,
        -- | A command line: the command, its arguments, and the
        -- configuration after it.
        bCommand :: Config -> String -> [String] -> (Config, String)
    }

-- | Writes a document.
renderDocument :: Backend -> Config -> Document -> String
renderDocument be cfg doc@(Document blocks props) =
    concat (bHead be cfg' blocks props : go cfg' blocks)
    where
        cfg' = config cfg doc
        go opt []       = [bFoot be opt]
        go opt (b : bs) = let (opt', s) = renderBlock be opt b in s : go opt' bs

-- | Writes one block, and tells the configuration for the next ones.
renderBlock :: Backend -> Config -> Block -> (Config, String)
renderBlock be opt block = case block of
    BSection s       -> heading HSection s
    BSubsection s    -> heading HSubsection s
    BSubsubsection s -> heading HSubsubsection s
    BPart s          -> heading HPart s
    BChapter s       -> heading HChapter s
    BLine            -> same (bRule be)

    BAny "=>"  s -> arrow Implies s
    BAny "=!>" s -> arrow NotImplies s
    BAny "<="  s -> arrow ImpliedBy s
    BAny "<!=" s -> arrow NotImpliedBy s
    BAny "<=>" s -> arrow Equivalent s
    BAny "<!>" s -> arrow NotEquivalent s
    BAny "%" _   -> same ""
    BAny t _     -> same (bUnknownBlock be t)

    BDefine w s -> same (bDefine be (parseInline w) (parseInline s))
    BRemark w s -> same (bRemark be (parseInline w) (parseInline s))
    BAdvise l   -> same (bAdvise be (map parseInline l))

    BItems (Items t is) -> same (bList be t (map listItem is))
    BItems (Item _)     -> same ""

    BDescription l   -> same (bDescription be Description (pairs l))
    BDescribeItems l -> same (bDescription be DescribeItems (pairs l))

    BVerbatim "table" l -> same (bTable be (mkAsciiTable l))
    BVerbatim name l    -> same (bVerbatim be name l)
    BTable t            -> same (bTable be t)

    BParagraph s -> same (bParagraph be (parseInline s))
    BCommand c args -> bCommand be opt c args

    -- blocks the parser never produces today (BImport)
    _ -> same ""
    where
        same s = (opt, s)
        heading h s = same (bHeading be opt h (parseInline (dropWhile isSpace s)))
        arrow a s = same (bArrow be a (parseInline s))
        pairs l = [ (parseInline a, parseInline b) | (a, b) <- l ]
        listItem (Item x)     = LItem (parseInline x)
        listItem (Items t is) = LList t (map listItem is)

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

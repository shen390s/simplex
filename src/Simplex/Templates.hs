{-# LANGUAGE Haskell2010 #-}

-- | The starting documents of @simplex --init@.  Each one builds without
-- warnings (also with @--strict@) and shows the parts of the language that
-- the kind of document usually needs, in comments and in examples.
module Simplex.Templates (
        Template (..), templates, templateFor, templateNames, initFile
    ) where

import Control.Exception (IOException, try)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, takeExtension)
import System.IO

-- | A starting document.
data Template = Template {
        tName        :: String
    ,   tDescription :: String
    ,   tText        :: String
    }

templates :: [Template]
templates = [
        Template "minimal" "a title, a heading and some text" minimal
    ,   Template "article" "an article with an abstract, contents, lists, a table, code and math" article
    ,   Template "report"  "a report with chapters" report
    ,   Template "letter"  "a letter" letter
    ]

templateFor :: String -> Maybe Template
templateFor name = lookup name [ (tName t, t) | t <- templates ]

templateNames :: [String]
templateNames = map tName templates

-- | @simplex --init template [file]@: writes the template to a file.  The file
-- is called after the template when no name is given, and gets the extension
-- @.simplex@ when it has none.  A file that exists is only replaced when
-- @force@ is set.  The result is the file that was written, or what went
-- wrong.
initFile :: Bool -> String -> [FilePath] -> IO (Either String FilePath)
initFile force name files = case (templateFor name, files) of
    (Nothing, _)    -> bad ("unknown template `" ++ name ++ "' (expected one of: " ++ unwords templateNames ++ ")")
    (_, _ : _ : _)  -> bad "only one file name can be given"
    (Just t, given) -> do
        let wanted = case given of { [f] -> f; _ -> name }
            target = if null (takeExtension wanted) then wanted ++ ".simplex" else wanted
        exists <- doesFileExist target
        if exists && not force
            then bad (target ++ " already exists (use --force to replace it)")
            else do
                r <- try $ do
                    createDirectoryIfMissing True (takeDirectory target)
                    withFile target WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h (tText t)
                return (either (\e -> Left (target ++ ": " ++ show (e :: IOException))) (const (Right target)) r)
    where bad = return . Left

minimal :: String
minimal = unlines [
        "% The smallest useful document.  A line that starts with a percent sign"
    ,   "% is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex minimal.simplex"
    ,   "%"
    ,   "@title"
    ,   "    A Short Document"
    ,   ""
    ,   "=   First heading"
    ,   ""
    ,   "    Text is indented, and an empty line ends a paragraph."
    ,   "    Use *emphasis* and **bold** inside the text."
    ]

article :: String
article = unlines [
        "% A starting point for an article.  A line that starts with a percent"
    ,   "% sign is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex article.simplex              a PDF"
    ,   "%     simplex -t html article.simplex      a web page"
    ,   "%"
    ,   "% The date is the day of the build; add a @date to choose another."
    ,   "@title"
    ,   "    Title of the Article"
    ,   ""
    ,   "@authors"
    ,   "    First Author"
    ,   "    Second Author"
    ,   ""
    ,   "@abstract"
    ,   "    A few sentences that say what the article is about."
    ,   ""
    ,   "tableofcontents"
    ,   ""
    ,   "=   Introduction"
    ,   "label sec:introduction"
    ,   ""
    ,   "    Text is indented, and an empty line ends a paragraph.  Inside the"
    ,   "    text there are *emphasis*, **bold**, _underline_ and //small caps//,"
    ,   "    a link \\[http://example.org Example], a note\\^The text of the note.^"
    ,   "    and a formula $a^2 + b^2 = c^2$."
    ,   ""
    ,   "=   Lists and tables"
    ,   ""
    ,   "*   an item"
    ,   "**  an item inside it"
    ,   "*   another item"
    ,   ""
    ,   "+   a numbered item"
    ,   "+   the next one"
    ,   ""
    ,   ">@  lcr"
    ,   ">^  A table with a caption"
    ,   ">!  Item"
    ,   ">!  Amount"
    ,   ">!R Price"
    ,   ">-"
    ,   ">   Apples"
    ,   ">   3"
    ,   ">R  1.20"
    ,   ">+"
    ,   ">   Pears"
    ,   ">   4"
    ,   ">R  0.80"
    ,   ">-"
    ,   ""
    ,   "=   Code and mathematics"
    ,   ""
    ,   ".python"
    ,   "    def hello():"
    ,   "        print(\"Hello\")"
    ,   ""
    ,   ".math"
    ,   "    \\int_0^1 x^2\\,dx = \\frac13"
    ,   ""
    ,   "=   Where to go on"
    ,   ""
    ,   "    Section \\<sec:introduction> was the introduction.  The manual of"
    ,   "    simplex describes everything else."
    ]

report :: String
report = unlines [
        "% A starting point for a report with chapters.  A line that starts with"
    ,   "% a percent sign is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex report.simplex"
    ,   "%"
    ,   "@report"
    ,   ""
    ,   "@title"
    ,   "    Title of the Report"
    ,   ""
    ,   "@authors"
    ,   "    Author Name"
    ,   ""
    ,   "@abstract"
    ,   "    A few sentences that say what the report is about."
    ,   ""
    ,   "tableofcontents"
    ,   ""
    ,   "!!  Introduction"
    ,   ""
    ,   "    A chapter starts with two exclamation marks, a section with an equals"
    ,   "    sign, and a subsection with two."
    ,   ""
    ,   "=   Purpose"
    ,   ""
    ,   "    Say what the report is for."
    ,   ""
    ,   "==  Scope"
    ,   ""
    ,   "    Say what it covers."
    ,   ""
    ,   "!!  Results"
    ,   ""
    ,   "=   Findings"
    ,   ""
    ,   "*   a finding"
    ,   "*   another finding"
    ,   ""
    ,   "!!  Conclusion"
    ,   ""
    ,   "    Sum up."
    ]

letter :: String
letter = unlines [
        "% A starting point for a letter.  A line that starts with a percent sign"
    ,   "% is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex letter.simplex"
    ,   "%"
    ,   "% The date is the day of the build; add a @date to choose another."
    ,   "@letter"
    ,   ""
    ,   "@signature"
    ,   "    Your Name"
    ,   ""
    ,   "@address"
    ,   "    Your Street 1"
    ,   "    12345 Your Town"
    ,   ""
    ,   "@recipient"
    ,   "    Recipient Name"
    ,   "    Their Street 2"
    ,   "    54321 Their Town"
    ,   ""
    ,   "@subject"
    ,   "    What the letter is about"
    ,   ""
    ,   "@opening"
    ,   "    Dear Recipient,"
    ,   ""
    ,   "@closing"
    ,   "    Yours sincerely,"
    ,   ""
    ,   "    The text of the letter.  Paragraphs are indented, and an empty line"
    ,   "    ends one."
    ,   ""
    ,   "    A second paragraph."
    ]

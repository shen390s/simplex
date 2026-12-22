{-# LANGUAGE Haskell2010 #-}

-- | The starting documents of @simplex --init@.  Each one builds without
-- warnings (also with @--strict@) and shows the parts of the language that
-- the kind of document usually needs, in comments and in examples.
module Simplex.Templates (
        Template (..), templates, templateFor, templateNames, initFile
    ) where

import Control.Exception (IOException, try)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO

-- | A starting document.
data Template = Template {
        tName        :: String
    ,   tDescription :: String
    ,   tText        :: String
    ,   tExtra       :: [(FilePath, String)]
        -- ^ other files that go next to it (a file that exists is kept)
    }

templates :: [Template]
templates = [
        Template "minimal" "a title, a heading and some text" minimal []
    ,   Template "article" "an article with an abstract, contents, lists, a table, code and math" article []
    ,   Template "report"  "a report with chapters" report []
    ,   Template "letter"  "a letter" letter []
    ,   Template "paper"   "a paper with citations, a bibliography (refs.bib is written too), math and a table" paper
            [("refs.bib", paperBib)]
    ,   Template "book"    "a book with parts, chapters and sections" book []
    ,   Template "macros"  "macros of blocks and of lines, for one backend, and with empty lines" macros []
    ,   Template "diagrams" "Graphviz, gnuplot and PlantUML diagrams" diagrams []
    ,   Template "web"     "a web page split into files, with its own style rules" web []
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
                    mapM_ (writeExtra (takeDirectory target)) (tExtra t)
                return (either (\e -> Left (target ++ ": " ++ show (e :: IOException))) (const (Right target)) r)
    where
        bad = return . Left
        -- the other files of a template are not written over, they may be edited
        writeExtra dir (file, text) = do
            let path = dir </> file
            there <- doesFileExist path
            if there && not force then return () else
                withFile path WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h text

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

-- | A paper with citations.
paper :: String
paper = unlines [
        "% A starting point for a scientific paper, with citations and a bibliography."
    ,   "% A line that starts with a percent sign is a comment.  Build the document"
    ,   "% with"
    ,   "%"
    ,   "%     simplex paper.simplex              a PDF (BibTeX runs by itself)"
    ,   "%     simplex -t html paper.simplex      a web page with the references"
    ,   "%"
    ,   "% The entries that can be cited are in refs.bib, which was written next to this"
    ,   "% file.  \\cite{key} cites one, \\cite{key|chapter 2} adds a note, and the"
    ,   "% command bibliography writes the list of references."
    ,   "@title"
    ,   "    Title of the Paper"
    ,   ""
    ,   "@authors"
    ,   "    First Author"
    ,   "    Second Author"
    ,   ""
    ,   "@abstract"
    ,   "    A few sentences that say what the paper is about, what was done and what"
    ,   "    was found."
    ,   ""
    ,   "@bibliography refs"
    ,   ""
    ,   "@bibstyle alpha"
    ,   ""
    ,   "tableofcontents"
    ,   ""
    ,   "=   Introduction"
    ,   "label sec:introduction"
    ,   ""
    ,   "    Literate programming \\cite{knuth84} is described in"
    ,   "    \\cite{lamport94|chapter 2}.  Section \\<sec:method> explains the method and"
    ,   "    section \\<sec:results> shows what it gives."
    ,   ""
    ,   "=   Method"
    ,   "label sec:method"
    ,   ""
    ,   "    The quantity of interest is given by"
    ,   ""
    ,   ".math"
    ,   "    E = mc^2"
    ,   ""
    ,   ".   and the formula can be used inline, as in $a^2 + b^2 = c^2$."
    ,   ""
    ,   "=   Results"
    ,   "label sec:results"
    ,   ""
    ,   ">@  lcr"
    ,   ">^  The measurements"
    ,   ">!  Run"
    ,   ">!  Samples"
    ,   ">!R Mean"
    ,   ">-"
    ,   ">   first"
    ,   ">   10"
    ,   ">R  1.20"
    ,   ">+"
    ,   ">   second"
    ,   ">   12"
    ,   ">R  0.80"
    ,   ">-"
    ,   ""
    ,   "    The table shows the two runs."
    ,   ""
    ,   "=   Conclusion"
    ,   ""
    ,   "    What was learned, in a few sentences."
    ,   ""
    ,   "bibliography"
    ]

-- | The bibliography that goes with the paper.
paperBib :: String
paperBib = unlines [
        "@book{knuth84,"
    ,   "  author    = {Donald E. Knuth},"
    ,   "  title     = {The {TeX}book},"
    ,   "  publisher = {Addison-Wesley},"
    ,   "  year      = {1984}"
    ,   "}"
    ,   ""
    ,   "@book{lamport94,"
    ,   "  author    = {Leslie Lamport},"
    ,   "  title     = {{LaTeX}: A Document Preparation System},"
    ,   "  publisher = {Addison-Wesley},"
    ,   "  year      = {1994}"
    ,   "}"
    ]

-- | A book.
book :: String
book = unlines [
        "% A starting point for a book, with parts and chapters.  A line that starts"
    ,   "% with a percent sign is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex book.simplex"
    ,   "%"
    ,   "% !!! is a part, !!  a chapter, =  a section and == a subsection.  The words"
    ,   "% .part, .chapter, .section and .subsection mean the same."
    ,   "@book"
    ,   ""
    ,   "@title"
    ,   "    Title of the Book"
    ,   ""
    ,   "@authors"
    ,   "    The Author"
    ,   ""
    ,   "tableofcontents"
    ,   ""
    ,   "!!! First part"
    ,   ""
    ,   "!!  First chapter"
    ,   "label ch:first"
    ,   ""
    ,   "    Text is indented, and an empty line ends a paragraph.  The text can use"
    ,   "    *emphasis*, **bold** and a note\\^The text of the note.^."
    ,   ""
    ,   "=   A section"
    ,   ""
    ,   "    Chapter \\<ch:first> has sections and subsections."
    ,   ""
    ,   "==  A subsection"
    ,   ""
    ,   "    More text."
    ,   ""
    ,   "!!  Second chapter"
    ,   ""
    ,   "=   Another section"
    ,   ""
    ,   "    Even more text."
    ,   ""
    ,   "!!! Second part"
    ,   ""
    ,   "!!  Third chapter"
    ,   ""
    ,   "    Text of the chapter, which has no sections."
    ]

-- | A document with macros.
macros :: String
macros = unlines [
        "% A document that uses macros: pieces of text that are written once.  A line"
    ,   "% that starts with a percent sign is a comment.  Build the document with"
    ,   "%"
    ,   "%     simplex macros.simplex"
    ,   "%"
    ,   "% A macro is used after its definition.  There are two kinds:"
    ,   "%"
    ,   "%     define name           a macro of blocks, used like a command: name a | b"
    ,   "%     define name inline    a macro for a line of text, used as \\name{a|b}"
    ,   "%"
    ,   "% In the text of a macro %1 to %9 stand for the arguments."
    ,   "@title"
    ,   "    Macros"
    ,   ""
    ,   "define note"
    ,   "    .   *Note:* %1 (%2)"
    ,   ""
    ,   "define tm inline"
    ,   "    Simplex(TM)"
    ,   ""
    ,   "% a text for one backend replaces the general one in that output"
    ,   "define logo html"
    ,   "    .   **Simplex** on the web"
    ,   ""
    ,   "define logo"
    ,   "    .   Simplex"
    ,   ""
    ,   "% an empty line in the text: the definition ends with enddefine"
    ,   "define two"
    ,   "    .   The first paragraph."
    ,   ""
    ,   "    .   The second paragraph."
    ,   ""
    ,   "enddefine"
    ,   ""
    ,   "=   Using the macros"
    ,   ""
    ,   "    The name of the program is \\tm{}, and it is written once."
    ,   ""
    ,   "note Do not panic. | page 3"
    ,   ""
    ,   "logo"
    ,   ""
    ,   "two"
    ]

-- | A document with diagrams.
diagrams :: String
diagrams = unlines [
        "% A document with diagrams.  A line that starts with a percent sign is a"
    ,   "% comment.  Build the document with"
    ,   "%"
    ,   "%     simplex diagrams.simplex"
    ,   "%"
    ,   "% Each block is run through a program that has to be installed: graphviz"
    ,   "% (dot), gnuplot, and for .plantuml Java with plantuml.jar (the option"
    ,   "% --plantuml= says where it is).  The images are kept in .simplex-cache, so"
    ,   "% only a block that changed is made again."
    ,   "@title"
    ,   "    Diagrams"
    ,   ""
    ,   "=   A graph"
    ,   ""
    ,   ".digraph"
    ,   "    rankdir=LR;"
    ,   "    source -> process -> result;"
    ,   "    process -> log;"
    ,   ""
    ,   "=   A plot"
    ,   ""
    ,   ".gnuplot"
    ,   "    plot sin(x) title \"sine\", cos(x) title \"cosine\""
    ,   ""
    ,   "=   A sequence"
    ,   ""
    ,   ".plantuml"
    ,   "    Alice -> Bob: request"
    ,   "    Bob --> Alice: answer"
    ]

-- | A web page.
web :: String
web = unlines [
        "% A starting point for a web page.  A line that starts with a percent sign is"
    ,   "% a comment.  Build the page with"
    ,   "%"
    ,   "%     simplex -t html web.simplex"
    ,   "%"
    ,   "% The page has no TeX run.  @filedepth 1 puts every section in a file of its"
    ,   "% own (web.html, web-1.html, ...), with links between them, @htmlstyle adds"
    ,   "% rules to the stylesheet, and @embedimages would put the images into the page."
    ,   "@title"
    ,   "    A Small Web Site"
    ,   ""
    ,   "@authors"
    ,   "    The Author"
    ,   ""
    ,   "@filedepth 1"
    ,   ""
    ,   "@htmlstyle"
    ,   "    body { max-width: 46em; line-height: 1.5; }"
    ,   "    h1, h2 { color: #335; }"
    ,   ""
    ,   "tableofcontents"
    ,   ""
    ,   "=   Home"
    ,   "label sec:home"
    ,   ""
    ,   "    Welcome.  This page is made with *Simplex*, with a link"
    ,   "    \\[http://example.org Example] and a formula $a^2 + b^2 = c^2$."
    ,   ""
    ,   "=   About"
    ,   ""
    ,   "    Back to section \\<sec:home>."
    ,   ""
    ,   "=   Contact"
    ,   ""
    ,   "    Write to the author."
    ]

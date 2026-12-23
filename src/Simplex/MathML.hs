{-# LANGUAGE Haskell2010 #-}

-- | TeX math as MathML, for the HTML output with @mathml: the browser sets
-- the formula itself, with no script.  'texToMathML' gives nothing for math
-- that is not understood (an unknown command, a construct that is not
-- handled), and the caller then leaves that formula to MathJax.
--
-- The formulas are read the way TeX reads them: letters are identifiers,
-- digits are numbers, the rest are operators; @^@ and @_@ make scripts,
-- @{...}@ groups; the commands that are known are Greek letters, operators
-- and relations, fractions, roots, accents, fonts, delimiters, and the
-- environments @matrix@, @cases@ and @aligned@ with their relatives.
module Simplex.MathML (
        texToMathML, mathmlPage, takeTags, dropLabels, cleanFormula, isNumberedEnv, numberFormula
    ) where

import Data.Char (chr, isAlpha, isAscii, isDigit, isSpace, ord)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe)

------------------------------------------------------------------------
-- The tree

data M
    = MI String            -- ^ an identifier
    | MIU String           -- ^ an identifier that is set upright
    | MN String            -- ^ a number
    | MO String            -- ^ an operator (a bracket in it is not made to stretch)
    | MF String            -- ^ a fence that stretches to what it encloses
    | MOL String           -- ^ an operator whose scripts go above and below
    | MT String            -- ^ text
    | MS String            -- ^ space, of the given width
    | MRow [M]
    | MFrac Bool M M       -- ^ with a rule, or without
    | MSqrt M
    | MRoot M M            -- ^ the index, the radicand
    | MSub M M
    | MSup M M
    | MSubSup M M M
    | MUnder M M
    | MOver M M
    | MUnderOver M M M
    | MAccent String M     -- ^ an accent over the text
    | MTable String [[M]]  -- ^ the alignment of the columns (l, r or c), and the cells
    | MStyle Bool M        -- ^ displaystyle on or off
    | MScript Int M        -- ^ a smaller size: script levels more than now

-- | The pieces that the reader cuts the text into.
data Tok = TCmd String | TCh Char | TText String | TOpen | TClose
    deriving (Eq, Show)

------------------------------------------------------------------------
-- Entry points

-- | MathML for TeX math, or nothing when it is not understood.  The flag
-- tells whether it is a display formula (on a line of its own).  A display
-- formula can have a @\\tag{...}@ (written at its right, in parentheses; the
-- star leaves them out) and a @\\label{...}@ (the anchor of the formula, as
-- its @id@); @\\notag@ and @\\nonumber@ are accepted and do nothing.  In the
-- environments of several lines (@align@, @gather@, @eqnarray@) every line
-- has its own tag, in a column after the formula; elsewhere a tag belongs to
-- the whole formula.
texToMathML :: Bool -> String -> Maybe String
texToMathML display src0 = do
    (src, rows) <- cleanFormula src0
    let multi = isNumberedEnv src
        tags = concatMap snd rows
        labels = concatMap fst rows
    toks <- tokenize src
    (nodes, rest) <- parseSeq display Stop toks
    if not (null rest) || null toks then Nothing else
        if multi
            then if null tags then Just (render display src nodes)
                 else if not display then Nothing
                 else case nodes of
                    [MTable al trs] | length trs == length rows -> do
                        let width = maximum (map length trs)
                            pad r = r ++ replicate (width - length r) (MRow [])
                        cells <- mapM (tagCell . snd) rows
                        Just (render True src [MTable al [ pad r ++ [c] | (r, c) <- zip trs cells ]])
                    _ -> Nothing
            else case (tags, labels) of
                ([], []) -> Just (render display src nodes)
                _ | not display -> Nothing
                (ts, ls) | length ts > 1 || length ls > 1 -> Nothing
                         | otherwise -> do
                    ident <- case ls of
                        [l] | validId l -> Just (" id=\"" ++ l ++ "\"")
                            | otherwise -> Nothing
                        _ -> Just ""
                    tag <- case ts of
                        [(star, t)] | plainText t -> Just ("<span class=\"tag\">" ++ (if star then esc t else "(" ++ esc t ++ ")") ++ "</span>")
                                    | otherwise -> Nothing
                        _ -> Just ""
                    Just ("<span class=\"eqn\"" ++ ident ++ ">" ++ render True src nodes ++ tag ++ "</span>")
    where
        validId l = not (null l) && all (\c -> isAscii c && (isAlpha c || isDigit c || c `elem` "_-:.")) l
        plainText = all (\c -> c `notElem` "\\{}$^_%&#~")
        -- the tag of a line, as a cell of the table
        tagCell ts = case ts of
            [] -> Just (MRow [])
            [(star, t)] | plainText t -> Just (MRow [MS "2em", MT (if star then t else "(" ++ t ++ ")")])
            _ -> Nothing

-- | The environments in which every line is a formula of its own, with its
-- own tag.
numberedEnvs :: [String]
numberedEnvs = ["align", "align*", "flalign", "flalign*", "gather", "gather*", "eqnarray", "eqnarray*"]

-- | Whether a formula is one of those environments, from its beginning to its
-- end.
isNumberedEnv :: String -> Bool
isNumberedEnv src = case numberedBody src of
    Just _ -> True
    Nothing -> False

-- | The name of the environment of a formula of several lines, and its lines.
numberedBody :: String -> Maybe (String, [String])
numberedBody src = do
    let t = trim src
    r <- stripPrefix "\\begin{" t
    let (env, after) = break (== '}') r
        close = "\\end{" ++ env ++ "}"
    body <- case after of
        ('}' : b) | env `elem` numberedEnvs, close `isSuffixOf` b -> Just (take (length b - length close) b)
        _ -> Nothing
    Just (env, splitLines body)
    where trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | The lines of a body, cut at @\\\\@ outside groups; a last line with nothing
-- in it is no line.
splitLines :: String -> [String]
splitLines body = case go (0 :: Int) [] body of
    ls | length ls > 1, all isSpace (last ls) -> init ls
       | otherwise -> ls
    where
        go _ acc [] = [reverse acc]
        go d acc ('\\' : '\\' : r) | d == 0 = reverse acc : go d [] r
        go d acc ('\\' : c : r) = go d (c : '\\' : acc) r
        go d acc (c : r)
            | c == '{' = go (d + 1) (c : acc) r
            | c == '}' = go (d - 1) (c : acc) r
            | otherwise = go d (c : acc) r

-- | The formula without its tags and labels, and for each line of it (a
-- formula of one line has one) its labels and tags.
cleanFormula :: String -> Maybe (String, [([String], [(Bool, String)])])
cleanFormula src = case numberedBody src of
    Just (env, ls) -> do
        parts <- mapM takeTags ls
        let clean = "\\begin{" ++ env ++ "}" ++ intercalate " \\\\ " [ t | (t, _, _) <- parts ] ++ "\\end{" ++ env ++ "}"
        Just (clean, [ (labels, tags) | (_, tags, labels) <- parts ])
    Nothing -> do
        (t, tags, labels) <- takeTags src
        Just (t, [(labels, tags)])

-- | Gives the lines of a formula the numbers that LaTeX gives them, as tags:
-- the formula of an @equation@ block is one numbered line, and each line of
-- @align@, @flalign@, @gather@ and @eqnarray@ (the ones without a star) in a
-- @math@ block is; a line with a @\\tag@, @\\notag@ or @\\nonumber@ is not.  Takes
-- what the numbers start with (the chapter, @\"2.\"@), the counter, and the name
-- of the block and the formula; tells the formula with the tags put in and the
-- counter after it.  A backend that sets the numbers itself (HTML, Typst)
-- needs this, as LaTeX numbers by itself.
numberFormula :: String -> Int -> String -> String -> (String, Int)
numberFormula prefix c name l
    | name == "equation" =
        if numbered l then (l ++ tagFor (c + 1), c + 1) else (l, c)
    | name `elem` ["math", "$"], Just (env, ls) <- numberedBody l, not ("*" `isSuffixOf` env) =
        let step (k, acc) piece
                | numbered piece = (k + 1, acc ++ [piece ++ tagFor (k + 1)])
                | otherwise = (k, acc ++ [piece])
            (c', ps) = foldl step (c, []) ls
        in  ("\\begin{" ++ env ++ "}" ++ intercalate " \\\\ " ps ++ "\\end{" ++ env ++ "}", c')
    | otherwise = (l, c)
    where
        tagFor k = " \\tag{" ++ prefix ++ show k ++ "}"
        -- a line that has no tag, is not turned off, and has something in it
        numbered piece = case takeTags piece of
            Just (rest, [], _) -> not (all isSpace rest) && not (noNumber piece)
            _ -> False
        noNumber s = any (`isInfixOf` s) ["\\notag", "\\nonumber"]

-- | A formula without its @\\label{...}@, for what cannot use them.
dropLabels :: String -> String
dropLabels [] = []
dropLabels s@('\\' : r)
    | Just more <- stripPrefix "label" r, ('{' : body) <- dropWhile isSpace more = dropLabels (snd (rawGroup 1 body))
    | (a : b : rest) <- s = a : b : dropLabels rest
dropLabels (c : r) = c : dropLabels r

-- | Takes the tags and labels out of a formula: what is left, the tags (with
-- whether they have a star) and the labels.
takeTags :: String -> Maybe (String, [(Bool, String)], [String])
takeTags = go
    where
        go [] = Just ([], [], [])
        go s@('\\' : r)
            | Just more <- stripPrefix "tag" r, (star, more') <- starred more, Just (body, after) <- group more' = do
                (t, ts, ls) <- go after
                Just (t, (star, body) : ts, ls)
            | Just more <- stripPrefix "label" r, Just (body, after) <- group more = do
                (t, ts, ls) <- go after
                Just (t, ts, body : ls)
            | Just more <- stripPrefix "notag" r, not (startsAlpha more) = go more
            | Just more <- stripPrefix "nonumber" r, not (startsAlpha more) = go more
            | otherwise = case s of
                (a : b : rest) -> do (t, ts, ls) <- go rest
                                     Just (a : b : t, ts, ls)
                _ -> Nothing
        go (c : r) = do (t, ts, ls) <- go r
                        Just (c : t, ts, ls)
        starred ('*' : more) = (True, more)
        starred more = (False, more)
        group t = case dropWhile isSpace t of
            ('{' : body) -> Just (rawGroup 1 body)
            _ -> Nothing
        startsAlpha (c : _) = isAlpha c
        startsAlpha [] = False

render :: Bool -> String -> [M] -> String
render display src nodes =
    "<math xmlns=\"http://www.w3.org/1998/Math/MathML\"" ++ (if display then " display=\"block\"" else "")
    ++ "><semantics>" ++ row nodes ++ "<annotation encoding=\"application/x-tex\">"
    ++ esc (trim src) ++ "</annotation></semantics></math>"
    where trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

esc :: String -> String
esc = concatMap f
    where
        f '&' = "&amp;"
        f '<' = "&lt;"
        f '>' = "&gt;"
        f c   = [c]

row :: [M] -> String
row [n] = node n
row ns  = "<mrow>" ++ concatMap node ns ++ "</mrow>"

node :: M -> String
node m = case m of
    MI s          -> "<mi>" ++ esc s ++ "</mi>"
    MIU s         -> "<mi mathvariant=\"normal\">" ++ esc s ++ "</mi>"
    MN s          -> "<mn>" ++ esc s ++ "</mn>"
    MO s | s `elem` ["(", ")", "[", "]", "{", "}", "|", "\8214", "\10216", "\10217", "\8970", "\8971", "\8968", "\8969"]
                  -> "<mo stretchy=\"false\">" ++ esc s ++ "</mo>"
         | otherwise -> "<mo>" ++ esc s ++ "</mo>"
    MF s          -> "<mo>" ++ esc s ++ "</mo>"
    MOL s | length s > 1 -> "<mi>" ++ esc s ++ "</mi>"
          | otherwise    -> "<mo>" ++ esc s ++ "</mo>"
    MT s          -> "<mtext>" ++ esc s ++ "</mtext>"
    MS w          -> "<mspace width=\"" ++ w ++ "\"></mspace>"
    MRow ns       -> "<mrow>" ++ concatMap node ns ++ "</mrow>"
    MFrac True a b  -> "<mfrac>" ++ row' a ++ row' b ++ "</mfrac>"
    MFrac False a b -> "<mfrac linethickness=\"0\">" ++ row' a ++ row' b ++ "</mfrac>"
    MSqrt a       -> "<msqrt>" ++ node a ++ "</msqrt>"
    MRoot n a     -> "<mroot>" ++ row' a ++ row' n ++ "</mroot>"
    MSub a b      -> "<msub>" ++ row' a ++ row' b ++ "</msub>"
    MSup a b      -> "<msup>" ++ row' a ++ row' b ++ "</msup>"
    MSubSup a b c -> "<msubsup>" ++ row' a ++ row' b ++ row' c ++ "</msubsup>"
    MUnder a b    -> "<munder>" ++ row' a ++ row' b ++ "</munder>"
    MOver a b     -> "<mover>" ++ row' a ++ row' b ++ "</mover>"
    MUnderOver a b c -> "<munderover>" ++ row' a ++ row' b ++ row' c ++ "</munderover>"
    MAccent c a   -> "<mover accent=\"true\">" ++ row' a ++ "<mo>" ++ esc c ++ "</mo></mover>"
    MTable as rs  -> "<mtable>" ++ concatMap (\r -> "<mtr>" ++ concatMap cell (zip [0 ..] r) ++ "</mtr>") rs ++ "</mtable>"
        where cell (i, c) = "<mtd" ++ alignAttr (pick as i) ++ ">" ++ node c ++ "</mtd>"
              pick [] _ = 'c'
              pick xs i = xs !! (i `mod` length xs)
              alignAttr 'l' = " columnalign=\"left\""
              alignAttr 'r' = " columnalign=\"right\""
              alignAttr _   = ""
    MScript n a   -> "<mstyle displaystyle=\"false\" scriptlevel=\"+" ++ show n ++ "\">" ++ node a ++ "</mstyle>"
    MStyle d a    -> "<mstyle displaystyle=\"" ++ (if d then "true" else "false") ++ "\">" ++ node a ++ "</mstyle>"
    where row' a = node a

------------------------------------------------------------------------
-- Reading

-- | Cuts the text into pieces.  The text of @\text{...}@ is kept as it is.
tokenize :: String -> Maybe [Tok]
tokenize [] = Just []
tokenize (c : r)
    | isSpace c = tokenize r
    | c == '{'  = fmap (TOpen :) (tokenize r)
    | c == '}'  = fmap (TClose :) (tokenize r)
    | c == '%'  = tokenize (dropWhile (/= '\n') r)
    | c == '\\' = case r of
        (d : _) | isAlpha d && isAscii d ->
            let (name, rest) = span (\x -> isAlpha x && isAscii x) r
            in  if name `elem` textCommands
                    then case dropWhile isSpace rest of
                        ('{' : body) -> let (inner, after) = rawGroup 1 body
                                        in  fmap (\ts -> TCmd name : TText inner : ts) (tokenize after)
                        _ -> Nothing
                    else if name `elem` ["begin", "end"]
                        then case dropWhile isSpace rest of
                            ('{' : body) -> let (inner, after) = rawGroup 1 body
                                            in  fmap (\ts -> TCmd name : TText (filter (not . isSpace) inner) : ts) (skipArgs name inner after)
                            _ -> Nothing
                        else fmap (TCmd name :) (tokenize rest)
        (d : more) -> fmap (TCmd [d] :) (tokenize more)
        [] -> Nothing
    | otherwise = fmap (TCh c :) (tokenize r)
    where
        skipArgs name inner after
            -- the column specification of an array comes after its name
            | name == "begin" && filter (not . isSpace) inner == "array" =
                case dropWhile isSpace after of
                    ('{' : body) -> let (spec, more) = rawGroup 1 body in fmap (TText spec :) (tokenize more)
                    _ -> Nothing
            | otherwise = tokenize after

-- | The text up to the brace that closes a group, and what follows it.
rawGroup :: Int -> String -> (String, String)
rawGroup _ [] = ([], [])
rawGroup d (c : r)
    | c == '{'  = let (a, b) = rawGroup (d + 1) r in (c : a, b)
    | c == '}'  = if d == 1 then ([], r) else let (a, b) = rawGroup (d - 1) r in (c : a, b)
    | otherwise = let (a, b) = rawGroup d r in (c : a, b)

-- | The commands whose argument is text, not math.
textCommands :: [String]
textCommands = ["text", "textrm", "textit", "textbf", "mbox", "operatorname", "hbox"]

-- | Where a sequence ends: at the end of the text or a closing brace, at
-- @\right@, or at the end of a cell or a row of an environment.
data End = Stop | Cell

-- | The font that letters are written in.
data Font = Plain | Upright | Bold | DoubleStruck | Script | Fraktur | Sans | Mono
    deriving Eq

-- | Reads a sequence of math, up to what ends it (which is not read).
parseSeq :: Bool -> End -> [Tok] -> Maybe ([M], [Tok])
parseSeq disp = parseSeqF disp Plain

-- | The same, in a font; the flag is whether limits go above and below (the
-- display style).
parseSeqF :: Bool -> Font -> End -> [Tok] -> Maybe ([M], [Tok])
parseSeqF disp = seqIn
    where
        seqIn font end toks = go [] toks
            where
                go acc ts = case ts of
                    [] -> Just (reverse acc, [])
                    (TClose : _) -> Just (reverse acc, ts)
                    (TCmd "right" : _) -> Just (reverse acc, ts)
                    (TCmd "end" : _) -> Just (reverse acc, ts)
                    (TCmd "\\" : _) | isCell end -> Just (reverse acc, ts)
                    (TCh '&' : _) | isCell end -> Just (reverse acc, ts)
                    -- a style holds for the rest of the group
                    (TCmd c : more) | Just lvl <- lookup c [("displaystyle", 0), ("textstyle", 0), ("scriptstyle", 1), ("scriptscriptstyle", 2 :: Int)] ->
                        parseSeqF (c == "displaystyle") font end more >>= \(inner, rest) ->
                            Just (reverse acc ++ [style c lvl (MRow inner)], rest)
                    _ -> do (a, rest) <- atom font ts
                            (a', rest') <- scripts a rest
                            go (a' : acc) rest'
                isCell Cell = True
                isCell _    = False
                style c lvl m
                    | c == "displaystyle" = MStyle True m
                    | lvl == 0 = MStyle False m
                    | otherwise = MScript lvl m

        -- the scripts of an atom: ^, _ and primes, in any order
        scripts base ts = loop Nothing Nothing ts
            where
                loop sub sup rest = case rest of
                    (TCh '^' : more) | Nothing <- sup -> arg more >>= \(a, r) -> loop sub (Just a) r
                    (TCh '_' : more) | Nothing <- sub -> arg more >>= \(a, r) -> loop (Just a) sup r
                    (TCh '\'' : more) | Nothing <- sup -> loop sub (Just (MO "\8242")) more
                    (TCmd "limits" : more) -> loop sub sup more
                    (TCmd "nolimits" : more) -> loop sub sup more
                    _ -> Just (build sub sup, rest)
                build Nothing Nothing = base
                build sub sup = case base of
                    MOL _ | disp || isLim base -> case (sub, sup) of
                        (Just s, Just p)  -> MUnderOver base s p
                        (Just s, Nothing) -> MUnder base s
                        (Nothing, Just p) -> MOver base p
                    _ -> case (sub, sup) of
                        (Just s, Just p)  -> MSubSup base' s p
                        (Just s, Nothing) -> MSub base' s
                        (Nothing, Just p) -> MSup base' p
                base' = base
                -- the operators that always carry their limits below
                isLim (MOL s) = s `elem` ["lim", "max", "min", "sup", "inf", "limsup", "liminf", "det", "gcd", "Pr"]
                isLim _ = False

        arg ts = case ts of
            (TOpen : more) -> do (ns, rest) <- seqIn Plain Stop more
                                 case rest of
                                     (TClose : r) -> Just (grp ns, r)
                                     _ -> Nothing
            (TCh c : more) | c `notElem` "^_&" -> atom Plain [TCh c] >>= \(a, _) -> Just (a, more)
            (TCmd c : _) | c `notElem` ["right", "end", "begin", "left", "\\"] -> atom Plain ts
            _ -> Nothing

        grp [n] = n
        grp ns  = MRow ns

        -- a group as the argument of a command
        group = arg
        groupIn font ts = case ts of
            (TOpen : more) -> do (ns, rest) <- seqIn font Stop more
                                 case rest of
                                     (TClose : r) -> Just (grp ns, r)
                                     _ -> Nothing
            (TCh c : more) -> do (a, _) <- atom font [TCh c]
                                 Just (a, more)
            (TCmd c : more) -> do (a, _) <- atom font [TCmd c]
                                  Just (a, more)
            _ -> Nothing

        atom :: Font -> [Tok] -> Maybe (M, [Tok])
        atom font ts = case ts of
            (TOpen : more) -> do (ns, rest) <- seqIn font Stop more
                                 case rest of
                                     (TClose : r) -> Just (MRow ns, r)
                                     _ -> Nothing
            (TCh c : more)
                | isDigit c || (c == '.' && startsNumber more) ->
                    let (num, rest) = numberOf (TCh c : more) in Just (MN (styled font num), rest)
                | isAlpha c && isAscii c -> Just (letter font [c], more)
                | otherwise -> do o <- charOp c
                                  Just (o, more)
            (TCmd name : more) -> command font name more
            _ -> Nothing

        startsNumber (TCh d : _) = isDigit d
        startsNumber _ = False

        numberOf ts = let (ds, rest) = spanNum ts in (ds, rest)
        spanNum (TCh d : more) | isDigit d = let (a, b) = spanNum more in (d : a, b)
        spanNum (TCh '.' : more@(TCh d : _)) | isDigit d = let (a, b) = spanNum more in ('.' : a, b)
        spanNum ts = ([], ts)

        command font name more = case name of
            "frac"  -> two True
            "dfrac" -> fmap (\(a, r) -> (MStyle True a, r)) (two True)
            "tfrac" -> fmap (\(a, r) -> (MStyle False a, r)) (two True)
            "cfrac" -> two True
            "binom" -> fmap (\(a, r) -> (MRow [MF "(", a, MF ")"], r)) (two False)
            "sqrt"  -> case more of
                (TCh '[' : rest) -> do let (idx, after) = break (== TCh ']') rest
                                       (n, _) <- seqIn Plain Stop idx
                                       case after of
                                           (_ : r) -> do (a, r') <- group r
                                                         Just (MRoot (grp n) a, r')
                                           _ -> Nothing
                _ -> do (a, r) <- group more
                        Just (MSqrt a, r)
            "left" -> case more of
                (d : rest) -> do l <- delim d
                                 (inner, after) <- seqIn font Stop rest
                                 case after of
                                     (TCmd "right" : e : r) -> do rr <- delim e
                                                                  Just (MRow ([ MF l | not (null l) ] ++ inner ++ [ MF rr | not (null rr) ]), r)
                                     _ -> Nothing
                _ -> Nothing
            "begin" -> case more of
                (TText env : rest)
                    | env == "array" -> case rest of
                        (TText spec : rest') -> environment font env (filter (`elem` "lcr") spec) rest'
                        _ -> Nothing
                    | otherwise -> environment font env (envAligns env) rest
                _ -> Nothing
            "text" -> txt
            "textrm" -> txt
            "textit" -> txt
            "textbf" -> txt
            "mbox" -> txt
            "hbox" -> txt
            "operatorname" -> case more of
                (TText s : rest) -> Just (MIU (filter (not . isSpace) s), rest)
                _ -> Nothing
            -- a slash through the relation that follows
            "not" -> case more of
                (t : rest) | Just c <- negation t -> Just (MO c, rest)
                _ -> Nothing
            "mathrm" -> styledGroup Upright
            "mathit" -> styledGroup Plain
            "mathbf" -> styledGroup Bold
            "boldsymbol" -> styledGroup Bold
            "bm" -> styledGroup Bold
            "mathbb" -> styledGroup DoubleStruck
            "mathcal" -> styledGroup Script
            "mathscr" -> styledGroup Script
            "mathfrak" -> styledGroup Fraktur
            "mathsf" -> styledGroup Sans
            "mathtt" -> styledGroup Mono
            _ | Just c <- lookup name accents -> do (a, r) <- group more
                                                    Just (MAccent c a, r)
            "overline" -> do (a, r) <- group more
                             Just (MAccent "\175" a, r)
            "underline" -> do (a, r) <- group more
                              Just (MUnder a (MO "\175"), r)
            "overbrace" -> do (a, r) <- group more
                              Just (MOver a (MO "\9182"), r)
            "underbrace" -> do (a, r) <- group more
                               Just (MUnder a (MO "\9183"), r)
            "overrightarrow" -> do (a, r) <- group more
                                   Just (MAccent "\8594" a, r)
            "stackrel" -> do (a, r) <- group more
                             (b, r') <- group r
                             Just (MOver b a, r')
            _ | name `elem` ["quad", "qquad", ",", ";", ":", " ", "!", "enspace", "thinspace", "medspace", "thickspace"] ->
                    Just (MS (spaceWidth name), more)
            _ | Just m <- lookup name mathOps -> Just (m, more)
            _ | Just s <- lookup name greek -> Just (letterStr font s, more)
            _ | Just s <- lookup name funcNames -> Just (if name `elem` limitFuncs then MOL s else MIU s, more)
            _ -> Nothing
            where
                two rule = do (a, r) <- group more
                              (b, r') <- group r
                              Just (MFrac rule a b, r')
                txt = case more of
                    (TText s : rest) -> Just (MT s, rest)
                    _ -> Nothing
                styledGroup f = do (a, r) <- groupIn f more
                                   Just (a, r)

        environment font env aligns rest = do
            (rows, after) <- table font rest
            r <- case after of
                (TCmd "end" : TText e : r) | e == env -> Just r
                _ -> Nothing
            let tbl = MTable aligns rows
                fenced l rr = MRow [MF l, tbl, MF rr]
            m <- case env of
                "matrix"      -> Just tbl
                "smallmatrix" -> Just tbl
                "array"       -> Just tbl
                "pmatrix"     -> Just (fenced "(" ")")
                "bmatrix"     -> Just (fenced "[" "]")
                "Bmatrix"     -> Just (fenced "{" "}")
                "vmatrix"     -> Just (fenced "|" "|")
                "Vmatrix"     -> Just (fenced "\8214" "\8214")
                "cases"       -> Just (MRow [MF "{", tbl])
                _ | env `elem` ["aligned", "gathered", "split"] ++ numberedEnvs -> Just tbl
                _ -> Nothing
            Just (m, r)

        -- how the columns of an environment are aligned: l, r or c, each
        -- column in turn (the last ones are used again)
        envAligns env = case env of
            "cases" -> "ll"
            _ | env `elem` ["gathered", "gather", "gather*"] -> "c"
            _ | env `elem` ["eqnarray", "eqnarray*"] -> "rcl"
            _ | env `elem` ["aligned", "align", "align*", "flalign", "flalign*", "split"] -> "rl"
            _ -> "c"

        -- the rows of an environment: cells are separated by &, rows by \\
        table font ts = rows [] [] ts
            where
                rows done cur rest = do
                    (ns, after) <- seqIn font Cell rest
                    let cell = MRow ns
                    case after of
                        (TCh '&' : more) -> rows done (cell : cur) more
                        (TCmd "\\" : more) -> rows (reverse (cell : cur) : done) [] (skipOptional more)
                        _ -> Just (reverse (finish done (cell : cur)), after)
                finish done cur
                    | null done || not (all isEmptyCell cur) = reverse cur : done
                    | otherwise = done
                isEmptyCell (MRow []) = True
                isEmptyCell _ = False
                skipOptional (TCh '[' : more) = drop 1 (dropWhile (/= TCh ']') more)
                skipOptional more = more

        delim t = case t of
            TCh '.' -> Just ""
            TCh c | c `elem` "()[]|/<>" -> Just (fromMaybe [c] (lookup c [('<', "\10216"), ('>', "\10217")]))
            TCmd "{" -> Just "{"
            TCmd "}" -> Just "}"
            TCmd "|" -> Just "\8214"
            TCmd "langle" -> Just "\10216"
            TCmd "rangle" -> Just "\10217"
            TCmd "lvert" -> Just "|"
            TCmd "rvert" -> Just "|"
            TCmd "lVert" -> Just "\8214"
            TCmd "rVert" -> Just "\8214"
            TCmd "lfloor" -> Just "\8970"
            TCmd "rfloor" -> Just "\8971"
            TCmd "lceil" -> Just "\8968"
            TCmd "rceil" -> Just "\8969"
            _ -> Nothing

        charOp c = case c of
            '-' -> Just (MO "\8722")
            '*' -> Just (MO "\8727")
            '\'' -> Just (MO "\8242")
            '~' -> Just (MS "0.2778em")
            _ | c `elem` "+=<>!,;:|()[]/.?" -> Just (MO [c])
            _ -> Nothing

-- | The relation with a slash through it, for @\\not@ and what follows.
negation :: Tok -> Maybe String
negation t = case t of
    TCh c -> lookup c [('=', "\8800"), ('<', "\8814"), ('>', "\8815")]
    TCmd n -> lookup n
        [ ("in", "\8713"), ("ni", "\8716"), ("equiv", "\8802"), ("subset", "\8836"), ("supset", "\8837")
        , ("subseteq", "\8840"), ("supseteq", "\8841"), ("sim", "\8769"), ("simeq", "\8772"), ("approx", "\8777")
        , ("cong", "\8775"), ("leq", "\8816"), ("le", "\8816"), ("geq", "\8817"), ("ge", "\8817")
        , ("prec", "\8832"), ("succ", "\8833"), ("mid", "\8740"), ("parallel", "\8742"), ("exists", "\8708")
        , ("rightarrow", "\8603"), ("to", "\8603"), ("leftarrow", "\8602"), ("leftrightarrow", "\8622")
        , ("Rightarrow", "\8655"), ("Leftarrow", "\8653"), ("Leftrightarrow", "\8654") ]
    _ -> Nothing

-- | The width of a space command.
spaceWidth :: String -> String
spaceWidth n = case n of
    "quad"  -> "1em"
    "qquad" -> "2em"
    ","     -> "0.1667em"
    "thinspace" -> "0.1667em"
    ":"     -> "0.2222em"
    "medspace" -> "0.2222em"
    ";"     -> "0.2778em"
    "thickspace" -> "0.2778em"
    "!"     -> "0em"
    "enspace" -> "0.5em"
    _       -> "0.2778em"

------------------------------------------------------------------------
-- Letters and fonts

letter :: Font -> String -> M
letter font s = case font of
    Plain   -> MI s
    Upright -> MIU s
    Sans    -> MIU s
    Mono    -> MIU s
    _       -> MI (styled font s)

letterStr :: Font -> String -> M
letterStr font s = case font of
    Upright -> MIU s
    _       -> MI s

-- | Letters and digits in a font that has its own characters.
styled :: Font -> String -> String
styled font = map f
    where
        f c = case font of
            Bold -> bold c
            DoubleStruck -> fromMaybe (alpha 0x1D538 0x1D552 0x1D7D8 c) (lookup c bbExceptions)
            Script -> fromMaybe (alpha 0x1D49C 0x1D4B6 (-1) c) (lookup c scriptExceptions)
            Fraktur -> fromMaybe (alpha 0x1D504 0x1D51E (-1) c) (lookup c frakturExceptions)
            _ -> c
        bold = alpha 0x1D400 0x1D41A 0x1D7CE
        alpha up low dig c
            | c >= 'A' && c <= 'Z' = chr (up + ord c - ord 'A')
            | c >= 'a' && c <= 'z' = chr (low + ord c - ord 'a')
            | c >= '0' && c <= '9' && dig >= 0 = chr (dig + ord c - ord '0')
            | otherwise = c
        bbExceptions = [('C', '\8450'), ('H', '\8461'), ('N', '\8469'), ('P', '\8473'), ('Q', '\8474'), ('R', '\8477'), ('Z', '\8484')]
        scriptExceptions = [('B', '\8492'), ('E', '\8496'), ('F', '\8497'), ('H', '\8459'), ('I', '\8464'), ('L', '\8466'), ('M', '\8499'), ('R', '\8475'), ('e', '\8495'), ('g', '\8458'), ('o', '\8500')]
        frakturExceptions = [('C', '\8493'), ('H', '\8460'), ('I', '\8465'), ('R', '\8476'), ('Z', '\8488')]

------------------------------------------------------------------------
-- The commands

accents :: [(String, String)]
accents =
    [ ("hat", "^"), ("widehat", "^"), ("tilde", "~"), ("widetilde", "~"), ("bar", "\175")
    , ("vec", "\8594"), ("dot", "\729"), ("ddot", "\168"), ("check", "\711"), ("breve", "\728")
    , ("acute", "\180"), ("grave", "`") ]

greek :: [(String, String)]
greek =
    [ ("alpha", "\945"), ("beta", "\946"), ("gamma", "\947"), ("delta", "\948"), ("epsilon", "\1013")
    , ("varepsilon", "\949"), ("zeta", "\950"), ("eta", "\951"), ("theta", "\952"), ("vartheta", "\977")
    , ("iota", "\953"), ("kappa", "\954"), ("lambda", "\955"), ("mu", "\956"), ("nu", "\957")
    , ("xi", "\958"), ("omicron", "\959"), ("pi", "\960"), ("varpi", "\982"), ("rho", "\961")
    , ("varrho", "\1009"), ("sigma", "\963"), ("varsigma", "\962"), ("tau", "\964"), ("upsilon", "\965")
    , ("phi", "\981"), ("varphi", "\966"), ("chi", "\967"), ("psi", "\968"), ("omega", "\969")
    , ("Gamma", "\915"), ("Delta", "\916"), ("Theta", "\920"), ("Lambda", "\923"), ("Xi", "\926")
    , ("Pi", "\928"), ("Sigma", "\931"), ("Upsilon", "\933"), ("Phi", "\934"), ("Psi", "\936")
    , ("Omega", "\937")
    , ("partial", "\8706"), ("nabla", "\8711"), ("infty", "\8734"), ("ell", "\8467"), ("hbar", "\8463")
    , ("aleph", "\8501"), ("emptyset", "\8709"), ("varnothing", "\8709"), ("imath", "\305"), ("jmath", "\567")
    , ("Re", "\8476"), ("Im", "\8465"), ("wp", "\8472"), ("angle", "\8736"), ("prime", "\8242")
    , ("ldots", "\8230"), ("dots", "\8230"), ("cdots", "\8943"), ("vdots", "\8942"), ("ddots", "\8945")
    , ("top", "\8868"), ("bot", "\8869"), ("neg", "\172"), ("lnot", "\172") ]

-- | Names of functions, written upright.  Those that carry their limits
-- below are in 'limitFuncs'.
funcNames :: [(String, String)]
funcNames = [ (n, n) | n <- words "sin cos tan cot sec csc sinh cosh tanh coth arcsin arccos arctan log ln lg exp deg dim ker hom arg Pr det gcd lim max min sup inf limsup liminf" ]

limitFuncs :: [String]
limitFuncs = words "lim max min sup inf limsup liminf det gcd Pr"

-- | Operators, relations, arrows and the other symbols.
mathOps :: [(String, M)]
mathOps =
    [ (n, MO s) | (n, s) <-
        [ ("pm", "\177"), ("mp", "\8723"), ("times", "\215"), ("div", "\247"), ("cdot", "\8901"), ("ast", "\8727")
        , ("star", "\8902"), ("circ", "\8728"), ("bullet", "\8226"), ("cup", "\8746"), ("cap", "\8745")
        , ("vee", "\8744"), ("lor", "\8744"), ("wedge", "\8743"), ("land", "\8743"), ("oplus", "\8853")
        , ("otimes", "\8855"), ("ominus", "\8854"), ("setminus", "\8726"), ("uplus", "\8846")
        , ("le", "\8804"), ("leq", "\8804"), ("ge", "\8805"), ("geq", "\8805"), ("ne", "\8800"), ("neq", "\8800")
        , ("approx", "\8776"), ("equiv", "\8801"), ("sim", "\8764"), ("simeq", "\8771"), ("cong", "\8773")
        , ("propto", "\8733"), ("ll", "\8810"), ("gg", "\8811"), ("prec", "\8826"), ("succ", "\8827")
        , ("subset", "\8834"), ("supset", "\8835"), ("subseteq", "\8838"), ("supseteq", "\8839")
        , ("in", "\8712"), ("ni", "\8715"), ("notin", "\8713"), ("mid", "\8739"), ("parallel", "\8741")
        , ("perp", "\8869"), ("forall", "\8704"), ("exists", "\8707"), ("nexists", "\8708")
        , ("to", "\8594"), ("rightarrow", "\8594"), ("leftarrow", "\8592"), ("gets", "\8592")
        , ("leftrightarrow", "\8596"), ("Rightarrow", "\8658"), ("Leftarrow", "\8656")
        , ("Leftrightarrow", "\8660"), ("implies", "\10233"), ("iff", "\10234"), ("impliedby", "\10232")
        , ("mapsto", "\8614"), ("longrightarrow", "\10230"), ("longleftarrow", "\10229")
        , ("longleftrightarrow", "\10231"), ("uparrow", "\8593"), ("downarrow", "\8595")
        , ("Uparrow", "\8657"), ("Downarrow", "\8659"), ("hookrightarrow", "\8618")
        , ("langle", "\10216"), ("rangle", "\10217"), ("lvert", "|"), ("rvert", "|"), ("lVert", "\8214")
        , ("rVert", "\8214"), ("|", "\8214"), ("{", "{"), ("}", "}"), ("lbrace", "{"), ("rbrace", "}")
        , ("lfloor", "\8970"), ("rfloor", "\8971"), ("lceil", "\8968"), ("rceil", "\8969")
        , ("%", "%"), ("$", "$"), ("&", "&"), ("#", "#"), ("_", "_")
        , ("colon", ":"), ("lt", "<"), ("gt", ">") ] ]
    ++ [ (n, MOL s) | (n, s) <-
        [ ("sum", "\8721"), ("prod", "\8719"), ("coprod", "\8720"), ("bigcup", "\8899"), ("bigcap", "\8898")
        , ("bigoplus", "\10753"), ("bigotimes", "\10754"), ("bigvee", "\8897"), ("bigwedge", "\8896") ] ]
    ++ [ (n, MO s) | (n, s) <- [ ("int", "\8747"), ("iint", "\8748"), ("iiint", "\8749"), ("oint", "\8750") ] ]

------------------------------------------------------------------------
-- Pages

-- | Turns the formulas of a page of HTML into MathML where that can be done.
-- The page has the formulas as MathJax reads them: @\\(...\\)@ in the text and
-- @\\[...\\]@ in a block, with the text escaped for HTML.  Code and scripts
-- are left alone.  Tells how many formulas were left to MathJax.
mathmlPage :: String -> (String, Int)
mathmlPage = go 0
    where
        go n [] = ([], n)
        go n s@('<' : _)
            | Just (skipped, rest) <- verbatimTag s = let (out, m) = go n rest in (skipped ++ out, m)
        go n ('\\' : '(' : rest) = formula False "\\)" n rest
        go n ('\\' : '[' : rest) = formula True "\\]" n rest
        go n (c : rest) = let (out, m) = go n rest in (c : out, m)

        formula display close n rest = case breakOn close rest of
            Just (body, after) ->
                case texToMathML display (unescape body) of
                    Just ml -> let (out, m) = go n after in (ml ++ out, m)
                    Nothing -> let (out, m) = go (n + 1) after
                               in  ((if display then "\\[" else "\\(") ++ body ++ close ++ out, m)
            Nothing -> let (out, m) = go n rest in ((if display then "\\[" else "\\(") ++ out, m)

        -- the text up to the closing mark, and what follows it
        breakOn mark s = search [] s
            where
                search acc t
                    | mark `isPrefixOf` t = Just (reverse acc, drop (length mark) t)
                    | otherwise = case t of
                        [] -> Nothing
                        (c : r) -> search (c : acc) r

        -- an element whose text is not math: copied up to its end
        verbatimTag s = case [ (tag, close) | (tag, close) <- tags, tag `isPrefixOf` s ] of
            ((_, close) : _) -> case breakOn close s of
                Just (body, after) -> Just (body ++ close, after)
                Nothing -> Just (s, [])
            [] -> Nothing
        tags = [ ("<pre", "</pre>"), ("<code", "</code>"), ("<script", "</script>"), ("<style", "</style>"), ("<!--", "-->") ]

unescape :: String -> String
unescape [] = []
unescape s@(c : r) = fromMaybe (c : unescape r) (firstJust [ fmap (\rest -> ch : unescape rest) (stripPrefix e s) | (e, ch) <- entities ])
    where
        entities = [("&lt;", '<'), ("&gt;", '>'), ("&amp;", '&'), ("&quot;", '"'), ("&#39;", '\'')]
        firstJust xs = case [ x | Just x <- xs ] of { (x : _) -> Just x; [] -> Nothing }

{- | Rewrite a POSIX shell script as a single line.

ShellCheck parses the script. Commands are printed from its syntax tree, but
words are copied from the original source, because the tree does not keep every
detail of how they were written.
-}
module Oneliner (oneline) where

import Control.Monad (when)
import Data.Array (Array, bounds, listArray, (!))
import Data.Bifunctor (bimap)
import Data.Char (isAlphaNum, isSpace)
import Data.Functor.Identity (runIdentity)
import Data.List (find, intercalate, isInfixOf, isPrefixOf, isSuffixOf, sortOn, stripPrefix)
import Data.Map.Strict qualified as Map
import ShellCheck.AST
import ShellCheck.Interface
import ShellCheck.Parser (parseScript)

type Result = Either String

-- | What rendering needs to know about the script it is working on.
data Env = Env
    { source :: Array Int Char
    , spans :: Map.Map Id (Int, Int)
    -- ^ Start and end offset of every token in 'source'.
    , newlineVar :: String
    -- ^ Shell variable that holds a newline in the output.
    }

-- | Whether single quotes are special or literal at this point of a word.
data Quoting = Bare | InDouble
    deriving (Eq)

-- | Format a script, or explain why it cannot be formatted.
oneline :: String -> Result String
oneline script = do
    body <- renderScript var script
    let output
            | ("${" ++ var ++ "}") `isInfixOf` body = definition ++ body
            | otherwise = body
    when ('\n' `elem` output) $ Left "internal error: the output has a line break"
    case parse output of
        Left err -> Left $ "internal error: the output does not parse: " ++ err
        Right _ -> Right output
  where
    var = unusedName script
    -- Command substitution strips trailing newlines, so guard it with a dot.
    definition = var ++ "=$(printf '\\n.'); " ++ var ++ "=${" ++ var ++ "%.}; "

unusedName :: String -> String
unusedName script = head' $ filter (not . (`isInfixOf` script)) candidates
  where
    candidates = "_nl" : ["_nl" ++ show n | n <- [1 :: Int ..]]
    head' = foldr const "_nl"

renderScript :: String -> String -> Result String
renderScript var script = do
    (root, positions) <- parse script
    let env =
            Env
                { source = listArray (0, length script - 1) script
                , spans = offsets script positions
                , newlineVar = var
                }
    case root of
        T_Annotation _ _ (T_Script _ _ commands) -> renderList env commands
        T_Script _ _ commands -> renderList env commands
        _ -> Left "internal error: unexpected syntax tree"

-- Parsing ------------------------------------------------------------------

parse :: String -> Result (Token, Map.Map Id (Position, Position))
parse script = do
    when ('\r' `elem` script) $ Left "carriage returns are not supported"
    case (find isFatal comments, prRoot result) of
        (Just comment, _) -> Left $ describe comment
        (Nothing, Just root) -> Right (root, prTokenPositions result)
        (Nothing, Nothing) -> Left $ maybe "syntax error" describe firstError
  where
    result =
        runIdentity . parseScript (mockedSystemInterface []) $
            newParseSpec
                { psFilename = "script"
                , psScript = hideDirectives script
                , psIgnoreRC = True
                }
    comments = sortOn (position . pcStartPos) $ prComments result
    position pos = (posLine pos, posColumn pos)
    code = cCode . pcComment
    isFatal comment = code comment `elem` misparsed
    firstError = find ((== ErrorC) . cSeverity . pcComment) comments
    describe comment =
        show (posLine start) ++ ":" ++ show (posColumn start) ++ ": " ++ cMessage (pcComment comment)
      where
        start = pcStartPos comment

{- | Problems that ShellCheck recovers from by reading the script differently
than a shell would, or by not reading the rest of it at all.
-}
misparsed :: [Integer]
misparsed =
    [1018, 1035, 1045, 1051, 1052, 1053, 1054, 1059, 1063, 1065, 1070, 1071]
        ++ [1077, 1080, 1086, 1088, 1089, 1118]

{- | Break @# shellcheck@ directives without moving anything, so that they
cannot silence the problems above.
-}
hideDirectives :: String -> String
hideDirectives [] = []
hideDirectives ('#' : rest)
    | Just after <- stripPrefix "shellcheck" directive =
        '#' : blanks ++ "SHELLCHECK" ++ hideDirectives after
  where
    (blanks, directive) = span (`elem` " \t") rest
hideDirectives (c : rest) = c : hideDirectives rest

-- | Turn line and column positions into offsets.
offsets :: String -> Map.Map Id (Position, Position) -> Map.Map Id (Int, Int)
offsets script = Map.map (bimap offset offset)
  where
    rows = splitOn '\n' script
    table = listArray (1, length rows) $ zip (scanl (+) 0 $ map ((+ 1) . length) rows) rows
    offset pos = case table ! fromIntegral (posLine pos) of
        (start, row) -> start + characters (fromIntegral $ posColumn pos) 1 row
    -- The parser counts a tab as reaching the next multiple of eight.
    characters :: Int -> Int -> String -> Int
    characters target column row = case row of
        c : rest | column < target -> 1 + characters target (advance c column) rest
        _ -> 0
    advance '\t' column = column + 8 - (column - 1) `mod` 8
    advance _ column = column + 1

-- Commands -----------------------------------------------------------------

-- | Commands without a terminator after the last one.
renderList :: Env -> [Token] -> Result String
renderList env commands = separate <$> traverse (renderCommand env) commands
  where
    separate (a : rest@(_ : _)) = terminate a ++ " " ++ separate rest
    separate rest = concat rest

-- | Commands followed by whatever lets a keyword come next.
renderBlock :: Env -> [Token] -> Result String
renderBlock env commands = terminate <$> renderList env commands

terminate :: String -> String
terminate command
    | " &" `isSuffixOf` command = command
    | otherwise = command ++ ";"

renderCommand :: Env -> Token -> Result String
renderCommand env token = case token of
    T_Annotation _ _ command -> go command
    T_AndIf _ a b -> binary " && " a b
    T_OrIf _ a b -> binary " || " a b
    T_Backgrounded _ command -> (++ " &") <$> go command
    T_Banged _ command -> ("! " ++) <$> go command
    T_Pipeline _ pipes commands
        | all isPlainPipe pipes -> intercalate " | " <$> traverse go commands
        | otherwise -> unsupported env token "|&"
    T_Redirecting _ redirects command -> renderRedirecting env redirects command
    T_SourceCommand _ command _ -> go command
    T_SimpleCommand _ assignments arguments -> do
        name <- traverse (renderCommandName env) (take 1 arguments)
        others <- traverse (renderArgument env) (drop 1 arguments)
        prefix <- traverse (renderArgument env) assignments
        pure . unwords $ prefix ++ name ++ others
    T_Condition _ SingleBracket _ -> spliceSpaced env token
    T_BraceGroup _ body -> (\b -> "{ " ++ b ++ " }") <$> renderBlock env body
    T_Subshell _ body -> parenthesize "(" <$> renderList env body
    T_IfExpression _ branches fallback -> do
        rendered <- traverse branch branches
        end <- if null fallback then pure "" else (" else " ++) <$> renderBlock env fallback
        pure $ intercalate " el" rendered ++ end ++ " fi"
    T_WhileExpression _ condition body -> loop "while" condition body
    T_UntilExpression _ condition body -> loop "until" condition body
    T_ForIn _ name items body -> do
        rendered <- traverse (renderWord env Bare) items
        commands <- renderBlock env body
        let list = if hasInClause env token then unwords (" in" : rendered) else ""
        pure $ "for " ++ name ++ list ++ "; do " ++ commands ++ " done"
    T_CaseExpression _ subject items -> do
        word <- renderWord env Bare subject
        rendered <- traverse (renderCaseItem env token) items
        pure . unwords $ ["case", word, "in"] ++ rendered ++ ["esac"]
    T_Function _ (FunctionKeyword False) _ name body -> ((name ++ "() ") ++) <$> go body
    T_Function{} -> unsupported env token "the function keyword"
    T_Condition{} -> unsupported env token "[[ ]]"
    T_Arithmetic{} -> unsupported env token "(( )) as a command"
    T_ForArithmetic{} -> unsupported env token "for (( ))"
    T_SelectIn{} -> unsupported env token "select"
    T_CoProc{} -> unsupported env token "coproc"
    _ -> unsupported env token "this command"
  where
    go = renderCommand env
    binary operator a b = (\x y -> x ++ operator ++ y) <$> go a <*> go b
    isPlainPipe pipe = case pipe of
        T_Pipe _ "|" -> True
        _ -> False
    branch (condition, body) = do
        test <- renderBlock env condition
        commands <- renderBlock env body
        pure $ "if " ++ test ++ " then " ++ commands
    loop keyword condition body = do
        test <- renderBlock env condition
        commands <- renderBlock env body
        pure $ keyword ++ " " ++ test ++ " do " ++ commands ++ " done"

-- | Avoid @((@, which would start an arithmetic expression.
parenthesize :: String -> String -> String
parenthesize open body
    | "(" `isPrefixOf` body = open ++ " " ++ body ++ ")"
    | otherwise = open ++ body ++ ")"

renderCaseItem :: Env -> Token -> (CaseType, [Token], [Token]) -> Result String
renderCaseItem env token (separator, patterns, body) = do
    alternatives <- intercalate "|" <$> traverse (renderWord env Bare) patterns
    commands <- renderList env body
    end <- case separator of
        CaseBreak -> pure ";;"
        CaseFallThrough -> pure ";&"
        CaseContinue -> unsupported env token ";;&"
    let open = if takeWhile (/= '|') alternatives == "esac" then "(" else ""
        gap = if null commands || terminate commands == commands then " " else ""
    pure $ open ++ alternatives ++ ") " ++ dropWhile isSpace (commands ++ gap ++ end)

{- | The syntax tree does not distinguish @for x@, which loops over the
positional parameters, from @for x in@, which loops over nothing.
-}
hasInClause :: Env -> Token -> Bool
hasInClause env token = case stripPrefix "in" afterName of
    Just (c : _) -> not (isAlphaNum c || c == '_')
    _ -> False
  where
    (_, end) = spanOf env token
    rest = slice env (end, snd (bounds $ source env) + 1)
    afterName = skip . dropWhile (\c -> isAlphaNum c || c == '_') $ skip rest
    skip ('\\' : '\n' : text) = skip text
    skip ('#' : text) = skip $ dropWhile (/= '\n') text
    skip (c : text) | isSpace c = skip text
    skip text = text

-- | Restore a leading backslash, which the parser drops from command names.
renderCommandName :: Env -> Token -> Result String
renderCommandName env token = (escape ++) <$> renderArgument env token
  where
    (start, _) = spanOf env token
    escape = if start > 0 && source env ! (start - 1) == '\\' then "\\" else ""

renderArgument :: Env -> Token -> Result String
renderArgument env token = case token of
    T_Assignment _ Assign name [] value -> ((name ++ "=") ++) <$> renderWord env Bare value
    T_Assignment _ Append _ _ _ -> unsupported env token "+="
    T_Assignment{} -> unsupported env token "arrays"
    T_NormalWord{} -> renderWord env Bare token
    -- The command measured by `time`.
    T_Pipeline{} -> renderCommand env token
    T_Banged{} -> renderCommand env token
    _ -> unsupported env token "this argument"

-- Redirections -------------------------------------------------------------

{- | A here-document needs real lines, so a command that has one is passed to
@eval@ as a string. That keeps it in the current shell, unlike a pipe.
-}
renderRedirecting :: Env -> [Token] -> Token -> Result String
renderRedirecting env redirects command = do
    base <- renderCommand env command
    rendered <- traverse (renderRedirect env) redirects
    let line = unwords $ filter (not . null) (base : map fst rendered)
        documents = concatMap snd rendered
    pure $
        if null documents
            then line
            else "eval " ++ quote env (intercalate "\n" $ line : documents)

-- | A redirection, and the here-document lines that must follow its command.
renderRedirect :: Env -> Token -> Result (String, [String])
renderRedirect env token = case token of
    T_FdRedirect _ fd target
        | all (`elem` ['0' .. '9']) fd -> case target of
            T_IoFile _ operator file -> do
                symbol <- redirectSymbol env operator
                word <- renderWord env Bare file
                pure (fd ++ symbol ++ word, [])
            T_IoDuplicate _ operator source' -> do
                symbol <- redirectSymbol env operator
                pure (fd ++ symbol ++ source', [])
            T_HereDoc _ dashed quoted end body ->
                let operator = if dashed == Dashed then "<<-" else "<<"
                    delimiter = slice env (spanOf env target)
                    gap = if "-" `isPrefixOf` delimiter then " " else ""
                 in pure (fd ++ operator ++ gap ++ delimiter, [hereDocument quoted body ++ end])
            T_HereString{} -> unsupported env token "<<<"
            _ -> unsupported env token "this redirection"
    _ -> unsupported env token "this redirection"
  where
    -- A quoted body is one literal whose span also covers the end marker.
    hereDocument Quoted [body@(T_Literal _ text)] =
        let (start, _) = spanOf env body in slice env (start, start + length text)
    hereDocument _ [] = ""
    hereDocument _ body = slice env (fst . spanOf env $ head' body, snd . spanOf env $ last body)
    head' = foldr const token

redirectSymbol :: Env -> Token -> Result String
redirectSymbol env token = case token of
    T_Less _ -> pure "<"
    T_Greater _ -> pure ">"
    T_DGREAT _ -> pure ">>"
    T_LESSAND _ -> pure "<&"
    T_GREATAND _ -> pure ">&"
    T_LESSGREAT _ -> pure "<>"
    T_CLOBBER _ -> pure ">|"
    _ -> unsupported env token "this redirection"

-- | Quote text so that the shell reads it back unchanged.
quote :: Env -> String -> String
quote env text = "'" ++ concatMap escape text ++ "'"
  where
    escape '\'' = "'\\''"
    escape '\n' = closeForNewline env
    escape c = [c]

-- | A newline inside single quotes, written by leaving them for a moment.
closeForNewline :: Env -> String
closeForNewline env = "'\"" ++ newlineReference env ++ "\"'"

newlineReference :: Env -> String
newlineReference env = "${" ++ newlineVar env ++ "}"

-- Words --------------------------------------------------------------------

-- | Copy a word from the source, replacing the parts that span lines.
renderWord :: Env -> Quoting -> Token -> Result String
renderWord env quoting token = case token of
    T_SingleQuoted{} -> pure $ concatMap singleQuoted text
    T_DollarSingleQuoted{} -> pure $ ansiQuoted text
    T_DoubleQuoted{} -> splice env InDouble literal token
    T_DollarDoubleQuoted{} -> splice env InDouble literal token
    T_DollarExpansion _ commands -> parenthesize "$(" <$> renderList env commands
    T_Backticked{} ->
        -- Nested escapes make the parsed positions useless, so parse it again.
        parenthesize "$(" <$> renderScript (newlineVar env) (unescape . drop 1 $ dropEnd text)
    T_DollarArithmetic{} -> spliceSpaced env token
    T_DollarBraced{} -> splice env (parameterQuoting quoting text) literal token
    T_Array{} -> unsupported env token "arrays"
    T_ProcSub{} -> unsupported env token "process substitution"
    T_DollarBracket{} -> unsupported env token "$[ ]"
    T_DollarBraceCommandExpansion{} -> unsupported env token "${ }"
    _ -> splice env quoting literal token
  where
    text = slice env $ spanOf env token
    literal = pure . joinLines (newlineReference env)
    singleQuoted '\n'
        | quoting == InDouble = newlineReference env
        | otherwise = closeForNewline env
    singleQuoted c = [c]
    ansiQuoted ('\\' : '\n' : rest) = "\\\\\\n" ++ ansiQuoted rest
    ansiQuoted ('\\' : c : rest) = '\\' : c : ansiQuoted rest
    ansiQuoted ('\n' : rest) = "\\n" ++ ansiQuoted rest
    ansiQuoted (c : rest) = c : ansiQuoted rest
    ansiQuoted [] = []
    dropEnd = reverse . drop 1 . reverse
    unescape ('\\' : c : rest)
        | c `elem` "$`\\" || c == '"' && quoting == InDouble = c : unescape rest
        | otherwise = '\\' : c : unescape rest
    unescape (c : rest) = c : unescape rest
    unescape [] = []

{- | In @"${x#pattern}"@ quotes work as usual even though the whole expansion
is quoted, but in @"${x:-word}"@ single quotes are ordinary characters.
-}
parameterQuoting :: Quoting -> String -> Quoting
parameterQuoting quoting text = case dropWhile isName $ drop 2 text of
    c : _ | c `elem` "#%" -> Bare
    _ -> quoting
  where
    isName c = isAlphaNum c || c `elem` "_@*?!$-"

-- | Drop line continuations and replace the remaining newlines.
joinLines :: String -> String -> String
joinLines newline text = case text of
    '\\' : '\n' : rest -> joinLines newline rest
    '\\' : c : rest -> '\\' : c : joinLines newline rest
    '\n' : rest -> newline ++ joinLines newline rest
    c : rest -> c : joinLines newline rest
    [] -> []

-- | Splice a token in which the whitespace between its parts has no meaning.
spliceSpaced :: Env -> Token -> Result String
spliceSpaced env = splice env Bare (pure . squeeze . joinLines " ")
  where
    squeeze ('\\' : c : rest) = '\\' : c : squeeze rest
    squeeze (c : rest)
        | c `elem` " \t" = ' ' : squeeze (dropWhile (`elem` " \t") rest)
        | otherwise = c : squeeze rest
    squeeze [] = []

-- | Render the parts of a token, passing the text between them to a function.
splice :: Env -> Quoting -> (String -> Result String) -> Token -> Result String
splice env quoting between token = go start . sortOn (spanOf env) $ parts token
  where
    (start, end) = spanOf env token
    go position [] = between $ slice env (position, end)
    go position (part : rest)
        | from < position || to > end = Left "internal error: overlapping tokens"
        | otherwise = do
            gap <- between $ slice env (position, from)
            rendered <- renderWord env quoting part
            (gap ++) . (rendered ++) <$> go to rest
      where
        (from, to) = spanOf env part

{- | The nearest descendants that have a meaningful span. Operators only span
their symbol, and words only group their parts, so look inside those.
-}
parts :: Token -> [Token]
parts (OuterToken _ inner) = concatMap expand inner
  where
    expand token
        | isTransparent token = parts token
        | otherwise = [token]
    isTransparent token = case token of
        T_NormalWord{} -> True
        TA_Assignment{} -> True
        TA_Binary{} -> True
        TA_Expansion{} -> True
        TA_Parenthesis{} -> True
        TA_Sequence{} -> True
        TA_Trinary{} -> True
        TA_Unary{} -> True
        TA_Variable{} -> True
        TC_And{} -> True
        TC_Binary{} -> True
        TC_Empty{} -> True
        TC_Group{} -> True
        TC_Nullary{} -> True
        TC_Or{} -> True
        TC_Unary{} -> True
        _ -> False

-- Helpers ------------------------------------------------------------------

spanOf :: Env -> Token -> (Int, Int)
spanOf env token = Map.findWithDefault (0, 0) (getId token) (spans env)

slice :: Env -> (Int, Int) -> String
slice env (start, end) = [source env ! i | i <- [start .. end - 1]]

unsupported :: Env -> Token -> String -> Result a
unsupported env token what =
    Left $ show line ++ ": not POSIX sh: " ++ what
  where
    line = 1 + length (filter (== '\n') $ slice env (0, fst $ spanOf env token))

splitOn :: Char -> String -> [String]
splitOn separator text = case break (== separator) text of
    (first, _ : rest) -> first : splitOn separator rest
    (first, []) -> [first]

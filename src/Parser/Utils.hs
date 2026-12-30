module Parser.Utils where


import Scanner.Token
import Parser.AST

data ParseError = ParseError String Int Int
    deriving (Show, Eq)

type ParserState = ([LocatedToken], [ParseError])

type Result a = (Maybe a, ParserState)

type Parser a = ParserState -> Result a

type Recovery = [LocatedToken] -> [LocatedToken]


-- Skip tokens up to and including t, but never consume TkEOF
readUntil :: Token -> [LocatedToken] -> [LocatedToken]
readUntil _ [] = []
readUntil t (LocatedToken x line col : rest)
    | x == TkEOF = LocatedToken x line col : rest
    | x == t = rest
    | otherwise = readUntil t rest


expect :: Token -> ParserState -> (Bool, ParserState)
expect t (LocatedToken x line col : rest, errors)
    | x == t = (True, (rest, errors))
    | otherwise = (False, (LocatedToken x line col : rest, ParseError ("Expected " ++ show t) line col : errors))
expect t ([], errors) = (False, ([], ParseError ("Expected " ++ show t ++ ", got end of input") 0 0 : errors))


-- Require a token, then continue
eat :: Token -> ParserState -> Parser b -> Result b
eat t state next =
    case expect t state of
        (True, state1) -> next state1
        (False, state1) -> (Nothing, state1)


-- Look at the next token's kind without consuming it
-- Used with a dummy value if constructor uses it. Eg. TkIdentifier "", TkInteger 0
nextIs :: Token -> ParserState -> Bool
nextIs expected (LocatedToken actual _ _ : _, _) = sameKind expected actual
nextIs _ _ = False

-- True if both tokens use the same constructor, ignoring any value
sameKind :: Token -> Token -> Bool
sameKind (TkIdentifier _) (TkIdentifier _) = True
sameKind (TkInteger _) (TkInteger _) = True
sameKind (TkBoolean _) (TkBoolean _) = True
sameKind (TkChar _) (TkChar _) = True
sameKind (TkString _) (TkString _) = True
sameKind a b = a == b


-- Drop the next token (after checking it with nextIs)
advance :: ParserState -> ParserState
advance (tokens, errors) = (drop 1 tokens, errors)


-- Return the result tuple 
result :: a -> Parser a
result x state = (Just x, state)


-- Reports an error for the current token and returns the result with Nothing
errorResult :: String -> Parser a
errorResult expected (LocatedToken x line col : rest, errors) =
    (Nothing, (LocatedToken x line col : rest, ParseError expected line col : errors))
errorResult expected ([], errors) = 
    (Nothing, ([], ParseError (expected ++ ", got end of input") 0 0 : errors))


-- If a is nothing, propagater error.
-- Else, calls next parsing step
andThen :: Result a -> (a -> Parser b) -> Result b
andThen (Nothing, state) _ = (Nothing, state)
andThen (Just x, state) next = next x state


-- Zero or more items separated by 'sep'; empty if 'end' is next (not consumed)
parseList :: Token -> Token -> Parser a -> Parser [a]
parseList sep end parser state
    | nextIs end state = result [] state
    | otherwise = items state
    where
        items state0 =
            parser state0 `andThen` \x state1 ->
            more x state1
        more x state
            | nextIs sep state =
                items (advance state) `andThen` \xs state1 ->
                result (x : xs) state1
            | otherwise = result [x] state


-- Parse only if 'start' is next; 'start' is consumed
optionalAfter :: Token -> Parser a -> Parser (Maybe a)
optionalAfter start parser state
    | nextIs start state = just parser (advance state)
    | otherwise = result Nothing state


-- Parse unless 'end' is next; 'end' is not consumed
optionalUnless :: Token -> Parser a -> Parser (Maybe a)
optionalUnless end parser state
    | nextIs end state = result Nothing state
    | otherwise = just parser state


-- Run a parser and wrap its value in Just
just :: Parser a -> Parser (Maybe a)
just parser state0 =
    parser state0 `andThen` \x state1 ->
    result (Just x) state1


-- Parses the productions { x }, locating each 'x' while recovering from errors. 
-- Used to parse Program and parse Block. The result is always (Just ..., state)
parseContiguousLocated :: Parser a -> Recovery -> (Token -> Bool) -> Parser [Located a]
parseContiguousLocated parser recovery isEnd (tokens, errors) =
     case tokens of
        -- Base cases
        [] -> (Just [], ([], ParseError "Expected EOF." 0 0 : errors))
        (LocatedToken TkEOF _ _ : _) -> (Just [], (tokens, errors))

        (LocatedToken t line col : _)
            | isEnd t -> (Just [], (tokens, errors))
            | otherwise ->
                let (maybeObj, (rest, errors1)) = parser (tokens, errors)
                in case maybeObj of

                    -- Recover from error
                    Nothing -> again (recovery rest, errors1)

                    -- Parse next items
                    Just x ->
                        let (Just xs, finalState) = again (rest, errors1)
                        in (Just (Located x line col : xs), finalState)

                where again = parseContiguousLocated parser recovery isEnd

-- Skips through the next top-level ';' or closing '}'; never skips EOF
skipDeclaration :: Recovery
skipDeclaration tokens = skipDecl 0 tokens

skipDecl :: Int -> [LocatedToken] -> [LocatedToken]
skipDecl _ [] = []
skipDecl depth (LocatedToken t line col : rest)
    | t == TkEOF = LocatedToken t line col : rest
    | t == TkSemicolon, depth == 0 = rest
    | t == TkLBrace = skipDecl (depth + 1) rest
    | t == TkRBrace, depth <= 1 = dropSemicolon rest
    | t == TkRBrace = skipDecl (depth - 1) rest
    | otherwise = skipDecl depth rest


-- Skips through the broken statement's ';' or '}'; never skips EOF or the enclosing block's '}'
skipStatement :: Recovery
skipStatement tokens = skip 0 tokens

skip :: Int -> [LocatedToken] -> [LocatedToken]
skip _ [] = []
skip 0 (LocatedToken TkRBrace _ _ : LocatedToken TkSemicolon _ _ : rest) = rest
skip depth (LocatedToken t line col : rest)
    | t == TkEOF = LocatedToken t line col : rest
    | t == TkSemicolon, depth == 0 = rest
    | t == TkLBrace = skip (depth + 1) rest
    | t == TkRBrace, depth == 0 = LocatedToken t line col : rest
    | t == TkRBrace, depth == 1 = dropSemicolon rest
    | t == TkRBrace = skip (depth - 1) rest
    | otherwise = skip depth rest

dropSemicolon :: [LocatedToken] -> [LocatedToken]
dropSemicolon (LocatedToken TkSemicolon _ _ : rest) = rest
dropSemicolon tokens = tokens


nextToken :: ParserState -> Token
nextToken ([], _) = error "Tokens cant be empty"
nextToken ((LocatedToken t _ _):_, _) = t


parseOptionalBinary :: Expression -> [(Token, BinaryOperator)] -> Parser Expression -> Parser Expression
parseOptionalBinary left operators parser state0 =
    case lookup (nextToken state0) operators of
        Nothing -> result left state0
        Just op ->
            parser (advance state0) `andThen` \right state1 ->
            result (BinaryExpression op left right) state1


parseRepeatedBinary :: Expression -> [(Token, BinaryOperator)] -> Parser Expression -> Parser Expression
parseRepeatedBinary left operators parser state0 =
    case lookup (nextToken state0) operators of
        Nothing -> result left state0
        Just op ->
            parser (advance state0) `andThen` \right state1 ->
            parseRepeatedBinary (BinaryExpression op left right) operators parser state1


isDeclaration :: ParserState -> Bool
isDeclaration (LocatedToken (TkIdentifier _) _ _ : LocatedToken TkColon _ _ : _, _) = True
isDeclaration _ = False
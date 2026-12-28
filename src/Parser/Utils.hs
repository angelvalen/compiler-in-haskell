module Parser.Utils where


import Scanner.Token


data ParseError = ParseError String Int Int

type ParserState = ([LocatedToken], [ParseError])

type Result a = (Maybe a, ParserState)

type Parser a = ParserState -> Result a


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


-- Look at the next token without consuming it
nextIs :: Token -> ParserState -> Bool
nextIs t (LocatedToken x _ _ : _, _) = x == t
nextIs _ _ = False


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


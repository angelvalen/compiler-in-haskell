module Parser.Utils where


import Scanner.Token


-- ParseError(msg, line, column)
data ParseError = ParseError String Int Int


-- ParserState(remaining tokens, found errors)
type ParserState = ([LocatedToken], [ParseError])


isNothing :: Maybe a -> Bool
isNothing x = case x of
    Nothing -> True
    _ -> False


get :: Maybe a -> a
get x = case x of
    Just y -> y
    _ -> error "Input was Nothing"


readUntil :: Token -> [LocatedToken] -> [LocatedToken]
readUntil t tokens = 
    let rest = dropWhile (\(LocatedToken x _ _) -> x /= t) tokens
    in case rest of
        [] -> []
        (_:xs) -> xs


expect :: Token -> ParserState -> (Bool, ParserState)
expect t (LocatedToken x line col : rest, errors)
    | x == t    = (True, (rest, errors))
    | otherwise = (False, (LocatedToken x line col : rest, ParseError ("Expected " ++ show t ++ "got " ++ show x) line col : errors))
expect t ([], errs) =
    (False, ([], ParseError ("Expected " ++ show t ++ ", got end of input") 0 0 : errs))

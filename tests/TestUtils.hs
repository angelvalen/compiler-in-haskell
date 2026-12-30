module TestUtils where


import Scanner.Token
import Scanner.Scanner
import Parser.AST
import Parser.Utils
import Parser.Parser


assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual name expected actual =
    if expected == actual
        then putStrLn ("[PASS] " ++ name)
        else putStrLn ("[FAIL] " ++ name ++ "\nExpected: " ++ show expected ++ "\nActual:   " ++ show actual)


getTypes :: [LocatedToken] -> [Token]
getTypes ts = [t | LocatedToken t _ _ <- ts]


getTokensType :: String -> [Token]
getTokensType source = getTypes tokens
    where (tokens, _) = scan source


-- All tokens on line 1; the column is the token's position. Appends TkEOF
locatedLine :: [Token] -> [LocatedToken]
locatedLine ts = zipWith (\t col -> LocatedToken t 1 col) (ts ++ [TkEOF]) [1 ..]


-- Result of a parser, only if it consumed everything without errors
parseAll :: Parser a -> [Token] -> Maybe a
parseAll parser ts =
    case parser (locatedLine ts, []) of
        (value, ([LocatedToken TkEOF _ _], [])) -> value
        _ -> Nothing


-- Errors reported by a parser, in source order.
-- parseProgram already reverses errors, so it cant be used with this function.
errorsOf :: Parser a -> [Token] -> [ParseError]
errorsOf parser ts = reverse errors
    where (_, (_, errors)) = parser (locatedLine ts, [])


parserIntegration :: String -> String -> (Program, [ParseError]) -> IO ()
parserIntegration path name expected = do
    source <- readFile path
    let (tokens, errors) = scan source
    if null errors
        then assertEqual name expected (parse tokens)
        else putStrLn ("[FAIL] " ++ name ++ "\nScanner found unexpected errors: " ++ show errors)


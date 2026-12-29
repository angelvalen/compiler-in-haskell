module TestScanner where


import Scanner.Scanner
import Scanner.Token
import ExpectedScanner

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual name expected actual =
    if expected == actual
        then putStrLn ("[PASS] " ++ name)
        else putStrLn ("[FAIL] " ++ name ++ "\nExpected: " ++ show expected ++ "\nActual:   " ++ show actual)


getTokensType :: String -> [Token]
getTokensType source = map getType tokens
    where (tokens, _) = scan source
          getType (LocatedToken token _ _) = token


-- Test all

testScanner :: IO ()
testScanner = do
    putStrLn "\n=== Unit tests ==="
    unitTests

    putStrLn "\n=== Integration tests ==="
    integrationTests


-- Unit tests

unitTests :: IO ()
unitTests = do
    testWhitespace
    testIdentifiers
    testKeywords
    testIntegers
    testCharacterLiterals
    testStringLiterals
    testOperators
    testDelimiters
    testErrors
    testPositions


testWhitespace :: IO ()
testWhitespace =
    assertEqual "Whitespace, new-lines and comments"
        [TkIdentifier "x", TkIdentifier "y", TkEOF]
        (getTokensType "  // comment\nx  \n  y")


testIdentifiers :: IO ()
testIdentifiers = do
    assertEqual "Identifiers"
        [ 
            TkIdentifier "abc",
            TkIdentifier "abc123",
            TkIdentifier "a_b",
            TkEOF
        ]
        (getTokensType "abc abc123 a_b")
    assertEqual "Reject unicode"
        [LexError "Unexpected character: ñ" 1 2]
        (snd (scan "añb"))


testKeywords :: IO ()
testKeywords =
    assertEqual "Keywords"
        [
            TkIf,
            TkElse,
            TkFor,
            TkWhile,
            TkReturn,
            TkPrint,
            TkIntegerType,
            TkBooleanType,
            TkCharType,
            TkStringType,
            TkArrayType,
            TkFunctionType,
            TkVoid,
            TkBoolean True,
            TkBoolean False,
            TkEOF
        ]
        (getTokensType "if else for while return print integer boolean char string array function void true false")


testIntegers :: IO ()
testIntegers =
    assertEqual "Integer literals"
        [ 
            TkInteger 0,
            TkInteger 123,
            TkInteger 456,
            TkEOF
        ]
        (getTokensType "0 123 456")


testCharacterLiterals :: IO ()
testCharacterLiterals =
    assertEqual "Character literals"
        [ 
            TkChar 'a',
            TkChar 'Z',
            TkChar '\n',
            TkEOF
        ]
        (getTokensType "'a' 'Z' '\\n'")


testStringLiterals :: IO ()
testStringLiterals =
    assertEqual "String literals"
        [ 
            TkString "hello",
            TkString "hello world",
            TkEOF
        ]
        (getTokensType "\"hello\" \"hello world\"")


testOperators :: IO ()
testOperators =
    assertEqual "Operators"
        [ 
            TkPlus,
            TkIncrement,
            TkMinus,
            TkDecrement,
            TkMult,
            TkDiv,
            TkMod,
            TkExp,
            TkOr,
            TkAnd,
            TkNotEqual,
            TkNot,
            TkEqual,
            TkAssign,
            TkLessEqual,
            TkLessThan,
            TkGreaterEqual,
            TkGreaterThan,
            TkEOF
        ]
        (getTokensType "+ ++ - -- * / % ^ || && != ! == = <= < >= >")


testDelimiters :: IO ()
testDelimiters =
    assertEqual "Delimiters"
        [ 
            TkComma,
            TkSemicolon,
            TkColon,
            TkLParenthesis,
            TkRParenthesis,
            TkLBracket,
            TkRBracket,
            TkLBrace,
            TkRBrace,
            TkEOF
        ]
        (getTokensType ", ; : ( ) [ ] { }")


testErrors :: IO ()
testErrors = do
    assertEqual "Unexpected character"
        [LexError "Unexpected character: @" 1 1]
        (snd (scan "@"))

    assertEqual "Unterminated string"
        [LexError "Quotation not closed (string)." 1 1]
        (snd (scan "\"hello"))

    assertEqual "Invalid character literal"
        [LexError "Invalid character literal: abc" 1 1]
        (snd (scan "'abc'"))


testPositions :: IO ()
testPositions =
    assertEqual "Line and column tracking"
        [
            LocatedToken (TkIdentifier "x") 1 1,
            LocatedToken (TkIdentifier "y") 2 3,
            LocatedToken TkEOF 2 4
        ]
        (fst (scan "x\n  y"))


-- Integration tests

integrationTests :: IO ()
integrationTests = do
    testBasicProgram
    testComplexProgram
    testInvalidProgram


testBasicProgram :: IO()
testBasicProgram = do
    source <- readFile "tests/programs/basic.src"
    assertEqual "Complete token match" expectedBasicProgram (scan source)


testComplexProgram :: IO ()
testComplexProgram = do
    source <- readFile "tests/programs/complex.src"
    assertEqual "Complete token match" expectedComplexProgram (scan source)


testInvalidProgram :: IO()
testInvalidProgram = do
    source <- readFile "tests/programs/lexical-error.src"
    let (tokens, errors) = scan source
    let (expTokens, expErrors) = expectedInvalidProgram

    assertEqual "Correct error diagnosis"  expErrors errors
    assertEqual "Correct recovery" expTokens tokens


module TestScanner where


import Scanner.Scanner
import Scanner.Token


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
    source <- readFile "tests/scanner/programs/basic.src"
    
    assertEqual "Complete token match" expectedBasicProgram (scan source)


expectedBasicProgram :: ([LocatedToken], [LexError])
expectedBasicProgram =
    (
        [
            LocatedToken (TkIdentifier "suma") 2 1,
            LocatedToken TkColon 2 5,
            LocatedToken TkFunctionType 2 7,
            LocatedToken TkIntegerType 2 16,
            LocatedToken TkLParenthesis 2 24,
            LocatedToken (TkIdentifier "a") 2 25,
            LocatedToken TkColon 2 26,
            LocatedToken TkIntegerType 2 28,
            LocatedToken TkComma 2 35,
            LocatedToken (TkIdentifier "b") 2 37,
            LocatedToken TkColon 2 38,
            LocatedToken TkIntegerType 2 40,
            LocatedToken TkRParenthesis 2 47,
            LocatedToken TkAssign 2 49,
            LocatedToken TkLBrace 2 51,
            LocatedToken TkReturn 2 53,
            LocatedToken (TkIdentifier "a") 2 60,
            LocatedToken TkPlus 2 62,
            LocatedToken (TkIdentifier "b") 2 64,
            LocatedToken TkSemicolon 2 65,
            LocatedToken TkRBrace 2 67,
            LocatedToken (TkIdentifier "x") 4 1,
            LocatedToken TkColon 4 2,
            LocatedToken TkIntegerType 4 4,
            LocatedToken TkAssign 4 12,
            LocatedToken (TkInteger 5) 4 14,
            LocatedToken TkSemicolon 4 15,
            LocatedToken (TkIdentifier "y") 5 1,
            LocatedToken TkColon 5 2,
            LocatedToken TkIntegerType 5 4,
            LocatedToken TkAssign 5 12,
            LocatedToken (TkInteger 7) 5 14,
            LocatedToken TkSemicolon 5 15,
            LocatedToken (TkIdentifier "z") 7 1,
            LocatedToken TkColon 7 2,
            LocatedToken TkIntegerType 7 4,
            LocatedToken TkAssign 7 12,
            LocatedToken (TkIdentifier "suma") 7 14,
            LocatedToken TkLParenthesis 7 18,
            LocatedToken (TkIdentifier "x") 7 19,
            LocatedToken TkComma 7 20,
            LocatedToken (TkIdentifier "y") 7 22,
            LocatedToken TkRParenthesis 7 23,
            LocatedToken TkSemicolon 7 24,
            LocatedToken TkPrint 9 1,
            LocatedToken TkLParenthesis 9 6,
            LocatedToken (TkIdentifier "z") 9 7,
            LocatedToken TkRParenthesis 9 8,
            LocatedToken TkSemicolon 9 9,
            LocatedToken (TkIdentifier "r") 11 1,
            LocatedToken TkAssign 11 3,
            LocatedToken (TkIdentifier "s") 12 1,
            LocatedToken TkAssign 12 3,
            LocatedToken TkSemicolon 12 12,
            LocatedToken (TkIdentifier "t") 13 1,
            LocatedToken TkAssign 13 3,
            LocatedToken (TkChar '\n') 13 5,
            LocatedToken TkSemicolon 13 9,
            LocatedToken TkEOF 13 18
        ],
        [
            LexError "Quotation not closed (string)." 11 5,
            LexError "Invalid character literal: hello" 12 5
        ]
    )


testComplexProgram :: IO ()
testComplexProgram = do
    source <- readFile "tests/scanner/programs/complex.src"
    let (tokens, errors) = scan source

    assertEqual "No lexical errors" [] errors
    assertEqual "Correct EOF" (LocatedToken TkEOF 47 16) (last tokens)


testInvalidProgram :: IO()
testInvalidProgram = do
    source <- readFile "tests/scanner/programs/invalid.src"
    let (tokens, errors) = scan source
    let (expTokens, expErrors) = expectedInvalidProgram

    assertEqual "Correct error diagnosis"  expErrors errors
    assertEqual "Correct recovery" expTokens tokens


expectedInvalidProgram :: ([LocatedToken], [LexError])
expectedInvalidProgram =
    (
        [
            LocatedToken (TkIdentifier "x") 2 1,
            LocatedToken TkColon 2 2,
            LocatedToken TkIntegerType 2 4,
            LocatedToken TkAssign 2 12,
            LocatedToken (TkInteger 10) 2 14,
            LocatedToken TkSemicolon 2 16,
            LocatedToken (TkIdentifier "a") 5 1,
            LocatedToken TkColon 5 2,
            LocatedToken TkIntegerType 5 4,
            LocatedToken TkAssign 5 12,
            LocatedToken (TkInteger 5) 5 14,
            LocatedToken (TkInteger 3) 5 18,
            LocatedToken TkSemicolon 5 19,
            LocatedToken (TkIdentifier "nvalid") 8 2,
            LocatedToken TkColon 8 8,
            LocatedToken TkIntegerType 8 10,
            LocatedToken TkAssign 8 18,
            LocatedToken (TkInteger 5) 8 20,
            LocatedToken TkSemicolon 8 21,
            LocatedToken (TkIdentifier "message") 11 1,
            LocatedToken TkColon 11 8,
            LocatedToken TkStringType 11 10,
            LocatedToken TkAssign 11 17,
            LocatedToken (TkIdentifier "letter") 14 1,
            LocatedToken TkColon 14 7,
            LocatedToken TkCharType 14 9,
            LocatedToken TkAssign 14 14,
            LocatedToken TkSemicolon 14 21,
            LocatedToken (TkIdentifier "newline") 17 1,
            LocatedToken TkColon 17 8,
            LocatedToken TkCharType 17 10,
            LocatedToken TkAssign 17 15,
            LocatedToken TkSemicolon 17 21,
            LocatedToken (TkIdentifier "result") 20 1,
            LocatedToken TkColon 20 7,
            LocatedToken TkIntegerType 20 9,
            LocatedToken TkAssign 20 17,
            LocatedToken (TkIdentifier "x") 20 19,
            LocatedToken TkPlus 20 21,
            LocatedToken (TkInteger 5) 20 23,
            LocatedToken TkSemicolon 20 24,
            LocatedToken TkPrint 21 1,
            LocatedToken TkLParenthesis 21 6,
            LocatedToken (TkIdentifier "result") 21 7,
            LocatedToken TkRParenthesis 21 13,
            LocatedToken TkSemicolon 21 14,
            LocatedToken TkEOF 21 15
        ],
        [
            LexError "Unexpected character: @" 5 16,
            LexError "Unexpected character: I" 8 1,
            LexError "Quotation not closed (string)." 11 19,
            LexError "Invalid character literal: abc" 14 16,
            LexError "Invalid character literal: \\t" 17 17
        ]
    )
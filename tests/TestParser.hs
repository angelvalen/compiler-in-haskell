module TestParser where


import Scanner.Token
import Parser.AST
import Parser.Parser
import Parser.Utils
import TestUtils
import ExpectedParser


-- Test all

testParser :: IO ()
testParser = do
    putStrLn "\n=== Unit tests ==="
    unitTests

    putStrLn "\n=== Integration tests ==="
    integrationTests


-- Unit tests

unitTests :: IO ()
unitTests = do
    testLiterals
    testPrecedence
    testAssociativity
    testUnaryAndPostfix
    testDeclarations
    testFunctions
    testStatements
    testRejectedForms
    testErrors
    testRecovery


testLiterals :: IO ()
testLiterals =
    assertEqual "Literals and identifiers"
        [ Just (IntegerLiteral 5), Just (BooleanLiteral True), Just (CharLiteral 'a')
        , Just (StringLiteral "hi"), Just (Variable "x") ]
        (map (parseAll parseExpression)
            [[TkInteger 5], [TkBoolean True], [TkChar 'a'], [TkString "hi"], [TkIdentifier "x"]])


testPrecedence :: IO ()
testPrecedence = do
    -- 2 + 3 * 4
    assertEqual "Multiplication binds tighter than addition"
        (Just (BinaryExpression Plus (IntegerLiteral 2) (BinaryExpression Mult (IntegerLiteral 3) (IntegerLiteral 4))))
        (parseAll parseExpression [TkInteger 2, TkPlus, TkInteger 3, TkMult, TkInteger 4])

    -- (2 + 3) * 4
    assertEqual "Parentheses"
        (Just (BinaryExpression Mult (BinaryExpression Plus (IntegerLiteral 2) (IntegerLiteral 3)) (IntegerLiteral 4)))
        (parseAll parseExpression
            [TkLParenthesis, TkInteger 2, TkPlus, TkInteger 3, TkRParenthesis, TkMult, TkInteger 4])

    -- a || b && c
    assertEqual "AND binds tighter than OR"
        (Just (BinaryExpression Or (Variable "a") (BinaryExpression And (Variable "b") (Variable "c"))))
        (parseAll parseExpression [TkIdentifier "a", TkOr, TkIdentifier "b", TkAnd, TkIdentifier "c"])


testAssociativity :: IO ()
testAssociativity = do
    -- a - b - c
    assertEqual "Subtraction is left associative"
        (Just (BinaryExpression Minus (BinaryExpression Minus (Variable "a") (Variable "b")) (Variable "c")))
        (parseAll parseExpression [TkIdentifier "a", TkMinus, TkIdentifier "b", TkMinus, TkIdentifier "c"])

    -- 2 ^ 3 ^ 2
    assertEqual "Exponentiation is right associative"
        (Just (BinaryExpression Exp (IntegerLiteral 2) (BinaryExpression Exp (IntegerLiteral 3) (IntegerLiteral 2))))
        (parseAll parseExpression [TkInteger 2, TkExp, TkInteger 3, TkExp, TkInteger 2])

    -- a = b = c
    assertEqual "Assignment is right associative"
        (Just (Assignment (Variable "a") (Assignment (Variable "b") (Variable "c"))))
        (parseAll parseExpression [TkIdentifier "a", TkAssign, TkIdentifier "b", TkAssign, TkIdentifier "c"])


testUnaryAndPostfix :: IO ()
testUnaryAndPostfix = do
    -- -x ^ 2
    assertEqual "Unary binds tighter than exponentiation"
        (Just (BinaryExpression Exp (UnaryExpression Negative (Variable "x")) (IntegerLiteral 2)))
        (parseAll parseExpression [TkMinus, TkIdentifier "x", TkExp, TkInteger 2])

    -- f(1, x)[0]++
    assertEqual "Chained postfix operators"
        (Just (PostfixExpression Increment
            (ArrayIndexing (FunctionCall (Variable "f") [IntegerLiteral 1, Variable "x"]) (IntegerLiteral 0))))
        (parseAll parseExpression
            [ TkIdentifier "f", TkLParenthesis, TkInteger 1, TkComma, TkIdentifier "x", TkRParenthesis
            , TkLBracket, TkInteger 0, TkRBracket, TkIncrement ])


testDeclarations :: IO ()
testDeclarations = do
    -- x : integer;
    assertEqual "Variable without initializer"
        (Just (VariableDecl "x" (Primitive IntegerType) Nothing))
        (parseAll parseDeclaration [TkIdentifier "x", TkColon, TkIntegerType, TkSemicolon])

    -- a : array [2] integer = {1, 2};
    assertEqual "Array with initializer"
        (Just (VariableDecl "a" (ArrayType (IntegerLiteral 2) (Primitive IntegerType))
            (Just (ArrayInitializer [ExprInitializer (IntegerLiteral 1), ExprInitializer (IntegerLiteral 2)]))))
        (parseAll parseDeclaration
            [ TkIdentifier "a", TkColon, TkArrayType, TkLBracket, TkInteger 2, TkRBracket, TkIntegerType
            , TkAssign, TkLBrace, TkInteger 1, TkComma, TkInteger 2, TkRBrace, TkSemicolon ])


testFunctions :: IO ()
testFunctions = do
    -- f : function void ();
    assertEqual "Prototype"
        (Just (FunctionDecl "f" VoidType [] Nothing))
        (parseAll parseDeclaration
            [TkIdentifier "f", TkColon, TkFunctionType, TkVoid, TkLParenthesis, TkRParenthesis, TkSemicolon])

    -- f : function integer (n : integer, v : array [] char) = {}
    assertEqual "Definition with parameters"
        (Just (FunctionDecl "f" (PrimitiveReturnType IntegerType)
            [PrimitiveParam "n" IntegerType, ArrayParam "v" (Primitive CharType)]
            (Just (Block []))))
        (parseAll parseDeclaration
            [ TkIdentifier "f", TkColon, TkFunctionType, TkIntegerType, TkLParenthesis
            , TkIdentifier "n", TkColon, TkIntegerType, TkComma
            , TkIdentifier "v", TkColon, TkArrayType, TkLBracket, TkRBracket, TkCharType
            , TkRParenthesis, TkAssign, TkLBrace, TkRBrace ])


testStatements :: IO ()
testStatements = do
    -- if (x) {} else {}
    assertEqual "If with else"
        (Just (IfStatement (Variable "x") (Block []) (Just (Block []))))
        (parseAll parseStatement
            [ TkIf, TkLParenthesis, TkIdentifier "x", TkRParenthesis, TkLBrace, TkRBrace
            , TkElse, TkLBrace, TkRBrace ])

    -- for (;;) {}
    assertEqual "Empty for"
        (Just (ForStatement Nothing Nothing Nothing (Block [])))
        (parseAll parseStatement
            [ TkFor, TkLParenthesis, TkSemicolon, TkSemicolon, TkRParenthesis
            , TkLBrace, TkRBrace ])

    -- print x, 1;
    assertEqual "Print list"
        (Just (PrintStatement [Variable "x", IntegerLiteral 1]))
        (parseAll parseStatement [TkPrint, TkIdentifier "x", TkComma, TkInteger 1, TkSemicolon])

    -- { return; }
    assertEqual "Block with empty return"
        (Just (BlockStatement (Block [Located (ReturnStatement Nothing) 1 2])))
        (parseAll parseStatement [TkLBrace, TkReturn, TkSemicolon, TkRBrace])


testRejectedForms :: IO ()
testRejectedForms = do
    -- a < b < c;
    assertEqual "Relational operators do not chain"
        [ParseError "Expected TkSemicolon" 1 4]
        (errorsOf parseStatement
            [TkIdentifier "a", TkLessThan, TkIdentifier "b", TkLessThan, TkIdentifier "c", TkSemicolon])

    -- print ;
    assertEqual "Print needs an expression"
        [ParseError "Expected an expression" 1 2]
        (errorsOf parseStatement [TkPrint, TkSemicolon])


testErrors :: IO ()
testErrors = do
    assertEqual "Invalid type"
        [ParseError "Expected a valid type" 1 3]
        (errorsOf parseDeclaration [TkIdentifier "x", TkColon, TkSemicolon])

    assertEqual "Missing closing brace"
        [ParseError "Expected TkRBrace" 1 4]
        (errorsOf parseBlock [TkLBrace, TkReturn, TkSemicolon])


testRecovery :: IO ()
testRecovery = do
    assertEqual "skipStatement keeps the closing brace"
        [TkRBrace, TkEOF]
        (getTypes (skipStatement (locatedLine [TkPlus, TkRBrace])))

    assertEqual "skipDeclaration skips a whole body"
        [TkIdentifier "x", TkEOF]
        (getTypes (skipDeclaration (locatedLine [TkLBrace, TkSemicolon, TkRBrace, TkIdentifier "x"])))

    -- x : integer = ; y : integer;
    let (Program decls, errors) = parse (locatedLine
            [ TkIdentifier "x", TkColon, TkIntegerType, TkAssign, TkSemicolon
            , TkIdentifier "y", TkColon, TkIntegerType, TkSemicolon ])
    assertEqual "Recovery reports one error"
        [ParseError "Expected an expression" 1 5]
        errors
    assertEqual "Recovery parses the next declaration"
        [Located (VariableDecl "y" (Primitive IntegerType) Nothing) 1 6]
        decls


-- Integration tests

integrationTests :: IO ()
integrationTests = do
    testBasicProgram
    testComplexProgram
    testInvalidProgram


testBasicProgram :: IO ()
testBasicProgram =
    parserIntegration "tests/programs/basic.src" "Parse basic program" expectedBasicProgram


testComplexProgram :: IO ()
testComplexProgram =
    parserIntegration "tests/programs/complex.src" "Parse complex program" expectedComplexProgram


testInvalidProgram :: IO ()
testInvalidProgram =
    parserIntegration "tests/programs/syntax-error.src" "Parse program with syntax errors" expectedErrorProgram
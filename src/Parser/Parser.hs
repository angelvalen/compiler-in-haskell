module Parser.Parser where


import Parser.AST
import Parser.Utils
import Scanner.Token


parse :: [LocatedToken] -> (Program, [ParseError])
parse tokens =
    let (Just ast, (_, errors)) = parseProgram (tokens, [])
    in  (ast, reverse (errors))
    

parseProgram :: Parser Program
parseProgram state0 = 
    parseContiguousLocated parseDeclaration skipDeclaration (==TkEOF) state0 `andThen` \decls state1 ->
    result (Program decls) state1


-- Declarations

parseDeclaration :: Parser Declaration
parseDeclaration state0 =
    parseIdentifier state0 `andThen` \name state1 ->
    eat TkColon state1 $ \state2 ->
    parseDeclarationBody name state2


parseDeclarationBody :: String -> Parser Declaration
parseDeclarationBody name state

    -- Function
    | nextIs TkFunctionType state = parseFunction name (advance state)

    -- Variable
    | otherwise = parseVariable name state


parseVariable :: String -> Parser Declaration
parseVariable name state0 =
    parseType state0 `andThen` \varType state1 ->
    optionalAfter TkAssign parseInitializer state1 `andThen` \initial state2 ->
    eat TkSemicolon state2 $ \state3 ->
    result (VariableDecl name varType initial) state3


parseFunction :: String -> Parser Declaration
parseFunction name state0 =
    parseReturnType state0 `andThen` \returnType state1 ->
    parseParameters state1 `andThen` \params state2 ->
    parseFunctionBody state2 `andThen` \body state3 ->
    result (FunctionDecl name returnType params body) state3
    

parseParameters :: Parser [Parameter]
parseParameters state0 =
    eat TkLParenthesis state0 $ \state1 ->
    parseList TkComma TkRParenthesis parseParameter state1 `andThen` \params state2 ->
    eat TkRParenthesis state2 $ \state3 ->
    result params state3


parseFunctionBody :: Parser (Maybe Block)
parseFunctionBody state0

    -- Prototype
    | nextIs TkSemicolon state0 = result Nothing (advance state0)

    -- Definition
    | otherwise =
        eat TkAssign state0 $ \state1 ->
        parseBlock state1 `andThen` \block state2 ->
        result (Just block) state2


parseParameter :: Parser Parameter
parseParameter state0 =
    parseIdentifier state0 `andThen` \name state1 ->
    eat TkColon state1 $ \state2 -> 
    parseParameterType name state2


parseParameterType :: String -> Parser Parameter
parseParameterType name state

    -- Array: "array" "[" "]" type
    | nextIs TkArrayType state =
        eat TkLBracket (advance state) $ \state1 ->
        eat TkRBracket state1 $ \state2 ->
        parseType state2 `andThen` \elemType state3 ->
        result (ArrayParam name elemType) state3

    -- Primitive
    | otherwise =
        parsePrimitiveType state `andThen` \primType state1 ->
        result (PrimitiveParam name primType) state1



parseInitializer :: Parser Initializer
parseInitializer state0
    | nextIs TkLBrace state0 = parseArrayInit state0
    | otherwise = parseExpression state0 `andThen` \expr state1 ->
        result (ExprInitializer expr) state1


parseArrayInit :: Parser Initializer
parseArrayInit state0 = 
    eat TkLBrace state0 $ \state1 ->
    parseList TkComma TkRBrace parseInitializer state1 `andThen` \inits state2 ->
    eat TkRBrace state2 $ \state3 ->
    result (ArrayInitializer inits) state3


-- Types

parseType :: Parser Type
parseType state0
    | nextIs TkArrayType state0 = parseArrayType (advance state0)
    | otherwise = 
        parsePrimitiveType state0 `andThen` \pType state1 ->
        result (Primitive pType) state1


parseArrayType :: Parser Type
parseArrayType state0 =
    eat TkLBracket state0 $ \state1 ->
    parseExpression state1 `andThen` \expr state2 ->
    eat TkRBracket state2 $ \state3 ->
    parseType state3 `andThen` \subType state4 ->
    result (ArrayType expr subType) state4


parsePrimitiveType :: Parser PrimitiveType
parsePrimitiveType state0
    | nextIs TkIntegerType state0 = result IntegerType (advance state0)
    | nextIs TkBooleanType state0 = result BooleanType (advance state0)
    | nextIs TkCharType state0 = result CharType (advance state0)
    | nextIs TkStringType state0 = result StringType (advance state0)
    | otherwise = errorResult "Expected a valid type" state0


parseReturnType :: Parser ReturnType
parseReturnType state0
    | nextIs TkVoid state0 = result VoidType (advance state0)
    | otherwise = 
        parsePrimitiveType state0 `andThen` \pType state1 ->
        result (PrimitiveReturnType pType) state1


-- Statements

parseStatement :: Parser Statement
parseStatement state0
    | isDeclaration state0 = parseDeclarationStatement state0
    | nextIs TkIf state0 = parseIfStatement (advance state0)
    | nextIs TkFor state0 = parseForStatement (advance state0)
    | nextIs TkPrint state0 = parsePrintStatement (advance state0)
    | nextIs TkReturn state0 = parseReturnStatement (advance state0)
    | nextIs TkLBrace state0 = parseBlockStatement state0 
    | otherwise = parseExpressionStatement state0


parseDeclarationStatement :: Parser Statement
parseDeclarationStatement state0 =
    parseIdentifier state0 `andThen` \name state1 ->
    eat TkColon state1 $ \state2 ->
    parseVariable name state2 `andThen` \decl state3 ->
    result (DeclStatement decl) state3


parseExpressionStatement :: Parser Statement
parseExpressionStatement state0 =
    parseExpression state0 `andThen` \expr state1 ->
    eat TkSemicolon state1 $ \state2 ->
    result (ExprStatement expr) state2


parseIfStatement :: Parser Statement
parseIfStatement state0 =
    eat TkLParenthesis state0 $ \state1 ->
    parseExpression state1 `andThen` \expr state2 ->
    eat TkRParenthesis state2 $ \state3 ->
    parseBlock state3 `andThen` \block state4 ->
    optionalAfter TkElse parseBlock state4 `andThen` \elseBlock state5 ->
    result (IfStatement expr block elseBlock) state5
    

parseForStatement :: Parser Statement
parseForStatement state0 =
    eat TkLParenthesis state0 $ \state1 ->
    optionalUnless TkSemicolon parseExpression state1 `andThen` \expr1 state2 ->
    eat TkSemicolon state2 $ \state3 ->
    optionalUnless TkSemicolon parseExpression state3 `andThen` \expr2 state4 ->
    eat TkSemicolon state4 $ \state5 ->
    optionalUnless TkRParenthesis parseExpression state5 `andThen` \expr3 state6 ->
    eat TkRParenthesis state6 $ \state7 ->
    parseBlock state7 `andThen` \block state8 ->
    result (ForStatement expr1 expr2 expr3 block) state8
 


parsePrintStatement :: Parser Statement
parsePrintStatement state0 =  
    parseList TkComma TkSemicolon parseExpression state0 `andThen` \exprs state1 ->
    case exprs of
        [] -> errorResult "Expected an expression" state1
        _ -> 
            eat TkSemicolon state1 $ \state2 -> 
            result (PrintStatement exprs) state2
    

parseReturnStatement :: Parser Statement
parseReturnStatement state0 = 
    optionalUnless TkSemicolon parseExpression state0 `andThen` \expr state1 ->
    eat TkSemicolon state1 $ \state2 ->
    result (ReturnStatement expr) state2


parseBlockStatement :: Parser Statement
parseBlockStatement state0 =
    parseBlock state0 `andThen` \block state1 ->
    result (BlockStatement block) state1


parseBlock :: Parser Block
parseBlock state0 = 
    eat TkLBrace state0 $ \state1 ->
    parseContiguousLocated parseStatement skipStatement (==TkRBrace) state1 `andThen` \stmts state2 ->
    eat TkRBrace state2 $ \state3 ->
    result (Block stmts) state3


-- Expressions
parseExpression :: Parser Expression
parseExpression = parseAssignment

parseAssignment :: Parser Expression
parseAssignment state0 = 
    parseLogicalOr state0 `andThen` \left state1 ->
    optionalAfter TkAssign parseAssignment state1 `andThen` \value state2 ->
    case value of
        Nothing -> result left state2
        Just right -> result (Assignment left right) state2


parseLogicalOr :: Parser Expression
parseLogicalOr state0 = 
    parseLogicalAnd state0 `andThen` \left state1 ->
    parseRepeatedBinary left [(TkOr, Or)] parseLogicalAnd state1


parseLogicalAnd :: Parser Expression
parseLogicalAnd state0 = 
    parseEquality state0 `andThen` \left state1 ->
    parseRepeatedBinary left [(TkAnd, And)] parseEquality state1


parseEquality :: Parser Expression
parseEquality state0 =
    parseRelational state0 `andThen` \left state1 ->
    parseOptionalBinary left [(TkEqual, Equal), (TkNotEqual, NotEqual)] parseRelational state1


parseRelational :: Parser Expression
parseRelational state0 =
    parseAdd state0 `andThen` \left state1 ->
    parseOptionalBinary left [
        (TkLessThan, LessThan), 
        (TkLessEqual, LessEqual), 
        (TkGreaterThan, GreaterThan), 
        (TkGreaterEqual, GreaterEqual)
        ] parseAdd state1


parseAdd :: Parser Expression
parseAdd state0 =
    parseMult state0 `andThen` \left state1 ->
    parseRepeatedBinary left [(TkPlus, Plus), (TkMinus, Minus)] parseMult state1


parseMult :: Parser Expression
parseMult state0 =
    parseExp state0 `andThen` \left state1 ->
    parseRepeatedBinary left [
        (TkMult, Mult),
        (TkDiv, Div),
        (TkMod, Mod)
        ] parseExp state1


parseExp :: Parser Expression
parseExp state0 =
    parseUnary state0 `andThen` \left state1 ->
    parseOptionalBinary left [(TkExp, Exp)] parseExp state1


parseUnary :: Parser Expression
parseUnary state0
    | nextIs TkMinus state0 = 
        parseUnary (advance state0) `andThen` \expr state1 ->
        result (UnaryExpression Negative expr) state1
    | nextIs TkNot state0 = 
        parseUnary (advance state0) `andThen` \expr state1 ->
        result (UnaryExpression Not expr) state1
    | otherwise = parsePostfix state0
    

parsePostfix :: Parser Expression
parsePostfix state0 = 
    parsePrimary state0 `andThen` \prim state1 ->
    parsePostfixTail prim state1


parsePostfixTail :: Expression -> Parser Expression
parsePostfixTail expr state0 
    | nextIs TkLParenthesis state0 = 
        parseCallSuffix expr state0 `andThen` \expr1 state1 ->
        parsePostfixTail expr1 state1
    | nextIs TkLBracket state0 =
        parseIndexSuffix expr state0 `andThen` \expr1 state1 ->
        parsePostfixTail expr1 state1
    | nextIs TkIncrement state0 = 
        result (PostfixExpression Increment expr) (advance state0)
    | nextIs TkDecrement state0 = 
        result (PostfixExpression Decrement expr) (advance state0)
    | otherwise = result expr state0


parseCallSuffix :: Expression -> Parser Expression
parseCallSuffix expr state0 =
    eat TkLParenthesis state0 $ \state1 ->
    parseArgumentList state1 `andThen` \args state2 ->
    eat TkRParenthesis state2 $ \state3 ->
    result (FunctionCall expr args) state3


parseIndexSuffix :: Expression -> Parser Expression
parseIndexSuffix expr state0 =
    eat TkLBracket state0 $ \state1 ->
    parseExpression state1 `andThen` \expr1 state2 ->
    eat TkRBracket state2 $ \state3 ->
    result (ArrayIndexing expr expr1) state3


parseArgumentList :: Parser [Expression]
parseArgumentList state = 
    parseList TkComma TkRParenthesis parseExpression state


parsePrimary :: Parser Expression
parsePrimary state0
    | nextIs (TkIdentifier "") state0 = 
        parseIdentifier state0 `andThen` \name state1 ->
        result (Variable name Nothing) state1
    | nextIs TkLParenthesis state0 =
        eat TkLParenthesis state0 $ \state1 ->
        parseExpression state1 `andThen` \expr state2 ->
        eat TkRParenthesis state2 $ \state3 -> 
        result expr state3
    | otherwise = 
        case nextToken state0 of
            TkInteger value -> result (IntegerLiteral value) (advance state0)
            TkBoolean value -> result (BooleanLiteral value) (advance state0)
            TkChar value -> result (CharLiteral value) (advance state0)
            TkString value -> result (StringLiteral value) (advance state0)
            _ -> errorResult "Expected an expression" state0


parseIdentifier :: Parser String
parseIdentifier (LocatedToken (TkIdentifier name) _ _ : rest, errors) =
    (Just name, (rest, errors))
parseIdentifier state = errorResult "Expected an identifier" state

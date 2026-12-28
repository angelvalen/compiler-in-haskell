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
    | nextIs (TkIdentifier "") state0 = 
        parseIdentifier state0 `andThen` \name state1 ->
        parseIdStatementRest name state1 
    | nextIs TkIf state0 = parseIfStatement (advance state0)
    | nextIs TkFor state0 = parseForStatement (advance state0)
    | nextIs TkPrint state0 = parsePrintStatement (advance state0)
    | nextIs TkReturn state0 = parseReturnStatement (advance state0)
    | nextIs TkLBrace state0 = parseBlockStatement state0 
    | otherwise = errorResult "Expected an statement" state0


parseIdStatementRest :: String -> Parser Statement
parseIdStatementRest name state0 

    -- Local variable declaration
    | nextIs TkColon state0 =
        eat TkColon state0 $ \state1 ->
        parseVariable name state1 `andThen` \decl state2 ->
        result (DeclStatement decl) state2
    
    -- Expression as statement
    | otherwise = undefined
        -- VUELVO CUANDO SEPA COMO PARSEO LAS EXPR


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
parseAssignment = undefined

parseLogicalOr :: Parser Expression
parseLogicalOr = undefined

parseLogicalAnd :: Parser Expression
parseLogicalAnd = undefined

parseEquality :: Parser Expression
parseEquality = undefined

parseRelational :: Parser Expression
parseRelational = undefined

parseAdd :: Parser Expression
parseAdd = undefined

parseMult :: Parser Expression
parseMult = undefined

parseExp :: Parser Expression
parseExp = undefined

parseUnary :: Parser Expression
parseUnary = undefined

parsePostfix :: Parser Expression
parsePostfix = undefined

parsePostfixTail :: Expression -> Parser Expression
parsePostfixTail = undefined

parseCallSuffix :: Expression -> Parser Expression
parseCallSuffix = undefined

parseIndexSuffix :: Expression -> Parser Expression
parseIndexSuffix = undefined

parseArgumentList :: Parser [Expression]
parseArgumentList = undefined

parsePrimary :: Parser Expression
parsePrimary = undefined


parseIdentifier :: Parser String
parseIdentifier (LocatedToken (TkIdentifier name) _ _ : rest, errors) =
    (Just name, (rest, errors))
parseIdentifier state = errorResult "Expected an identifier" state

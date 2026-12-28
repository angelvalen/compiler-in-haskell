module Parser.Parser where


import Parser.AST
import Parser.Utils
import Scanner.Token


parse :: [LocatedToken] -> (Program, [ParseError])
parse tokens =
    let (ast, (_, errors)) = parseProgram (tokens, [])
    in  (ast, reverse (errors))


parseProgram :: ParserState -> (Program, ParserState)
parseProgram (tokens, errors) =

    case tokens of
        -- Base cases
        [] -> ([], ([], ParseError "Expected EOF." 0 0 : errors))
        (LocatedToken TkEOF _ _ : _) -> ([], ([], errors))

        (LocatedToken _ line col : _) ->
            let (maybeDecl, (rest, errors1)) = parseDeclaration (tokens, errors)
            in case maybeDecl of

                -- Recover from error
                Nothing -> parseProgram (readUntil TkSemicolon rest, errors1)
                
                -- Parse next declarations
                Just decl -> 
                    let (decls, finalState) = parseProgram (rest, errors1)
                    in (Located decl line col : decls, finalState)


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
    optionalAfter TkSemicolon parseInitializer state1 `andThen` \initial state2 ->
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

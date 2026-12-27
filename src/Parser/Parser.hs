module Parser.Parser where


import Scanner.Token
import Parser.AST
import Parser.Utils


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


parseDeclaration :: ParserState -> (Maybe Declaration, ParserState)
parseDeclaration state0 =

    let (maybeName, state1) = parseIdentifier state0
    in case maybeName of

        -- Error if identifier fails
        Nothing -> (Nothing, state1)

        -- Valid identifier
        Just name ->

            let (found, (rest, errors)) = expect TkColon state1
            in case found of

                -- Error if missing colon
                False -> (Nothing, (rest, errors))

                True ->
                    case rest of

                        -- Parse function
                        (LocatedToken TkFunctionType _ _ : remaining) ->
                            parseFunction name (remaining, errors)

                        -- Parse variable
                        _ -> parseVariable name (rest, errors)


parseFunction :: String -> ParserState -> (Maybe Declaration, ParserState)
parseFunction name state0 =

    let (maybeType, state1) = parseReturnType state0
    in case maybeType of

        Nothing -> (Nothing, state1)

        Just returnType ->

            let (maybeParams, state2) = parseParameters state1
            in case maybeParams of

                Nothing -> (Nothing, state2)

                Just params -> case fst state2 of
                    
                    -- Prototype
                    (LocatedToken TkSemicolon _ _:rest) -> (Just (FunctionDecl name returnType params Nothing), (rest, snd state2))

                    -- Function definition
                    _ -> 

                        let (found, state3) = expect TkAssign state2
                        in case found of

                            -- Error if missing '='
                            False -> (Nothing, state3)
                            True ->
                                let (maybeBlock, state4) = parseBlock state3
                                in case maybeBlock of
                                    Nothing -> (Nothing, state4)
                                    Just block ->(Just (FunctionDecl name returnType params (Just block)), state4)


parseVariable :: String -> ParserState -> (Maybe Declaration, ParserState)
parseVariable name state0 =

    let (maybeType, state1) = parseType state0
    in case maybeType of

        Nothing -> (Nothing, state1)

        Just varType -> case fst state1 of

            -- No initialization
            (LocatedToken TkSemicolon _ _:rest) -> (Just (VariableDecl name varType Nothing), (rest, snd state1))

            _ ->
                let (found, state2) = expect TkAssign state1
                in case found of

                    -- Error if missing '='
                    False -> (Nothing, state2)
                    True ->

                        let (maybeInit, state3) = parseInitializer state2
                        in case maybeInit of

                            Nothing -> (Nothing, state3)

                            Just initial ->
                                let (found, state4) = expect TkSemicolon state3
                                in case found of
                                    False -> (Nothing, state4)
                                    True -> (Just (VariableDecl name varType (Just initial)), state4)

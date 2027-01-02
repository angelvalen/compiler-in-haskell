module Semantic.NameResolution where


import Semantic.ResolverState
import Parser.AST


resolveNames :: Program -> Either [SemanticError] (Program, SymbolRegister)
resolveNames program =
    let (program', ResolverState _ register _ errors) = resolveProgram program emptyResolverState
    in case errors of
        [] -> Right (program', register)
        _ -> Left (reverse errors)


resolveProgram :: Resolver Program
resolveProgram (Program decls) state0 =
    let (decls', state1) = resolveList resolveDeclaration decls state0
    in (Program decls', state1)


resolveDeclaration :: Resolver (Located Declaration)

resolveDeclaration (Located (VariableDecl name varType maybeInit) line col) state0 =
    let (varType', state1) = resolveType line col varType state0
        (init', state2) = resolveMaybe (resolveInitializer line col) maybeInit state1
        symbol = Symbol (deduceKind state2) (fromType varType') name line col
        decl' = Located (VariableDecl name varType' init') line col
        state3 = scopeBind symbol state2
    in (decl', state3)

resolveDeclaration (Located (FunctionDecl name rType params maybeBlock) line col) state0 =
    
    -- Declare function name before params and block, to allow recursive calls and keep global scope
    let symbol = Symbol Global (fromFunction rType params maybeBlock) name line col
        state1 = scopeBind symbol state0
    
    -- Resolve params and block
        (params', state2) = resolveList (resolveParam line col) params (scopeEnter state1)
        (block', state3) = resolveMaybe resolveBlock maybeBlock state2
        decl' = Located (FunctionDecl name rType params' block') line col
    in (decl', scopeExit state3)


resolveType :: Int -> Int -> Resolver Type
resolveType line col t state0 =
    case t of
        Primitive _ -> (t, state0)
        ArrayType expr subType -> 
            let (expr', state1) = resolveExpression line col expr state0
                (subType', state2) = resolveType line col subType state1
            in (ArrayType expr' subType', state2)


resolveInitializer :: Int -> Int -> Resolver Initializer
resolveInitializer line col (ExprInitializer expr) state0 = 
    let (expr', state1) = resolveExpression line col expr state0
    in (ExprInitializer expr', state1)
resolveInitializer line col (ArrayInitializer inits) state0 =
    let (inits', state1) = resolveList (resolveInitializer line col) inits state0
    in (ArrayInitializer inits', state1)


resolveParam :: Int -> Int -> Resolver Parameter
resolveParam line col (PrimitiveParam name pType) state0 =
    let symbol = Symbol Param (fromPrimitive pType) name line col
        state1 = scopeBind symbol state0
    in (PrimitiveParam name pType, state1)
resolveParam line col (ArrayParam name subType) state0 =
    let (subType', state1) = resolveType line col subType state0
        symbol = Symbol Param (fromType subType') name line col
        state2 = scopeBind symbol state1
    in (ArrayParam name subType', state2)


resolveBlock :: Resolver Block
resolveBlock (Block stmts) state0 =
    let (stmts', state1) = resolveList resolveStatement stmts state0
    in (Block stmts', state1)


resolveStatement :: Resolver (Located Statement)
resolveStatement (Located stmt line col) state0 =
    case stmt of

        DeclStatement decl ->
            let (Located decl' _ _, state1) = resolveDeclaration (Located decl line col) state0
            in (locate (DeclStatement decl'), state1)

        ExprStatement expr ->
            let (expr', state1) = resolveExpression line col expr state0
            in (locate (ExprStatement expr'), state1)

        IfStatement expr block maybeBlock ->
            let (expr', state1) = resolveExpression line col expr state0
                (block', state2) = scoped resolveBlock block state1
                (maybeBlock', state3) = resolveMaybe (scoped resolveBlock) maybeBlock state2
            in (locate (IfStatement expr' block' maybeBlock'), state3)

        ForStatement expr1 expr2 expr3 block ->
            let (expr1', state1) = resolveMaybe rExpr expr1 state0
                (expr2', state2) = resolveMaybe rExpr expr2 state1
                (expr3', state3) = resolveMaybe rExpr expr3 state2
                (block', state4) = scoped resolveBlock block state3
            in (locate (ForStatement expr1' expr2' expr3' block'), state4)

        PrintStatement exprs ->
            let (exprs', state1) = resolveList rExpr exprs state0
            in (locate (PrintStatement exprs'), state1)

        ReturnStatement maybeExpr ->
            let (maybeExpr', state1) = resolveMaybe rExpr maybeExpr state0
            in (locate (ReturnStatement maybeExpr'), state1)
            
        BlockStatement block ->
            let (block', state1) = scoped resolveBlock block state0
            in (locate (BlockStatement block'), state1)

    where locate x = Located x line col
          rExpr = resolveExpression line col


resolveExpression :: Int -> Int -> Resolver Expression
resolveExpression line col expr state0 =
    case expr of
        Assignment left right -> two Assignment left right
        BinaryExpression op left right -> two (BinaryExpression op) left right
        UnaryExpression op operand -> one (UnaryExpression op) operand
        PostfixExpression op operand -> one (PostfixExpression op) operand
        FunctionCall callee args ->
            let (callee', state1) = rExpr callee state0
                (args', state2) = resolveList rExpr args state1
            in (FunctionCall callee' args', state2)
        ArrayIndexing array index -> two ArrayIndexing array index
        Variable name _ ->
            case scopeLookup name state0 of
                Just varId -> (Variable name (Just varId), state0)
                Nothing ->
                    let msg = "Undeclared identifier '" ++ name ++ "'"
                        state1 = addError msg line col state0
                    in (expr, state1)
        _ -> (expr, state0)

    where 
        rExpr = resolveExpression line col
        one build x =
            let (x', state1) = rExpr x state0
            in (build x', state1)
        two build x y =
            let (x', state1) = rExpr x state0
                (y', state2) = rExpr y state1
            in (build x' y', state2)
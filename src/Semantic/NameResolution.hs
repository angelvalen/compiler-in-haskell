module Semantic.NameResolution where


import Semantic.ResolverState
import Parser.AST


resolveDeclaration :: Resolver (Located Declaration)

resolveDeclaration (Located (VariableDecl name varType maybeInit) line col) state0 =
    let (varType', state1) = resolveType varType state0
        (init', state2) = resolveMaybe resolveInitializer maybeInit state1
        symbol = Symbol (deduceKind state2) (fromType varType') name line col
        decl' = Located (VariableDecl name varType' init') line col
        state3 = scopeBind symbol state2
    in (decl', state3)

resolveDeclaration (Located (FunctionDecl name rType params maybeBlock) line col) state0 =
    
    -- Declare function name before params and block, to allow recursive calls and keep global scope
    let symbol = Symbol Global (fromFunction rType params maybeBlock) name line col
        state1 = scopeBind symbol state0
    
    -- Resolve params and block
        (params', state2) = resolveList resolveParam params (scopeEnter state1)
        (block', state3) = resolveMaybe resolveBlock maybeBlock state2
        decl' = Located (FunctionDecl name rType params' block') line col
    in (decl', scopeExit state3)


resolveType :: Resolver Type
resolveType = undefined

resolveInitializer :: Resolver Initializer
resolveInitializer = undefined

resolveParam :: Resolver Parameter
resolveParam = undefined

resolveBlock :: Resolver Block
resolveBlock = undefined

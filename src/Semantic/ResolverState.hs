module Semantic.ResolverState where


import qualified Data.Map as Map
import Parser.AST
import Control.Monad.RWS (MonadState(state))


data SKind = Local | Param | Global

data SType
    = Integer
    | Boolean
    | Char
    | String
    | Void
    | Array (Maybe Integer) SType
    | Function [SType] SType Bool
    | Invalid
    deriving (Eq, Show)


-- Kind of symbol, type, name, line, column
data Symbol = Symbol SKind SType String Int Int

type Scope = Map.Map String SymbolId

-- type SymbolId = Integer -- Imported from AST

type SymbolRegister = Map.Map SymbolId Symbol

data SemanticError = SemanticError String Int Int

-- Stack of scope tables, symbool register, counter to generate unique IDs, errors found
data ResolverState = ResolverState [Scope] SymbolRegister SymbolId [SemanticError]

type Resolver a = a -> ResolverState -> (a, ResolverState)


emptyResolverState :: ResolverState
emptyResolverState = ResolverState [Map.empty] Map.empty 0 []

scopes :: ResolverState -> [Scope]
scopes (ResolverState s _ _ _) = s

register :: ResolverState -> SymbolRegister
register (ResolverState _ r _ _) = r

nextId :: ResolverState -> SymbolId
nextId (ResolverState _ _ n _) = n

errors :: ResolverState -> [SemanticError]
errors (ResolverState _ _ _ e) = e

getName :: Symbol -> String
getName (Symbol _ _ name _ _) = name

getType :: Symbol -> SType
getType (Symbol _ t _ _ _) = t


addError :: String -> Int -> Int -> ResolverState -> ResolverState
addError msg line col (ResolverState scopes register nextId errors) = 
    (ResolverState scopes register nextId ((SemanticError msg line col):errors))


scopeEnter :: ResolverState -> ResolverState
scopeEnter (ResolverState scopes register nextId errors) =
    ResolverState (Map.empty:scopes) register nextId errors


scopeExit :: ResolverState -> ResolverState
-- Cant exit global scope
scopeExit (ResolverState (_:next:scopes) register nextId errors) = 
    ResolverState (next:scopes) register nextId errors
scopeExit _ = error "No scopes to exit"


scopeLevel :: ResolverState -> Int
scopeLevel = length . scopes


globalScope :: ResolverState -> Bool
globalScope state = scopeLevel state == 1


deduceKind :: ResolverState -> SKind
deduceKind state
    | globalScope state = Global
    | otherwise = Local


scopeBind :: Symbol -> ResolverState -> ResolverState
scopeBind _ (ResolverState [] _ _ _) = error "No scopes to bind"
scopeBind symbol (ResolverState (scope:rest) register nextId errors) =
    let name = getName symbol
    in case Map.lookup name scope of 

        -- No previous declaration
        Nothing ->
            let newScopes = (Map.insert name nextId scope):rest
                newRegister = Map.insert nextId symbol register
            in ResolverState newScopes newRegister (nextId + 1) errors

        Just prevId ->
            let Just prevSymbol = Map.lookup prevId register
            in case rebindingPrototype symbol prevSymbol of

                -- Allow redeclaration after function prototypes
                True -> 
                    let newRegister = Map.insert prevId symbol register
                    in ResolverState (scope:rest) newRegister nextId errors

                False -> 
                    let (prevL, prevC) = getPos prevSymbol
                        msg = name ++ " is already declared in this scope (previously declared at " ++ show prevL ++ ":" ++ show prevC ++ ")." 
                        (line, col) = getPos symbol
                        state = (ResolverState (scope:rest) register nextId errors)
                    in addError msg line col state


rebindingPrototype :: Symbol -> Symbol -> Bool
rebindingPrototype 
    (Symbol _ (Function newParams newRType _) _ _ _)
    (Symbol _ (Function oldParams oldRType True) _ _ _) =
        newParams == oldParams && newRType == oldRType
rebindingPrototype _ _ = False


scopeLookupCurrent :: String -> ResolverState -> Maybe (SymbolId, Symbol)
scopeLookupCurrent name (ResolverState [] _ _ _) = error "No scopes to search"
scopeLookupCurrent name (ResolverState (scope:rest) register _ _) = 
    case Map.lookup name scope of 
        Nothing -> Nothing
        Just id -> 
            let Just symbol = Map.lookup id register
            in Just (id, symbol)


scopeLookup :: String -> ResolverState -> Maybe (SymbolId, Symbol)
scopeLookup name (ResolverState [] _ _ _) = Nothing
scopeLookup name (ResolverState (scope:rest) register n e) = 
    case Map.lookup name scope of
        Nothing -> scopeLookup name (ResolverState rest register n e)
        Just id ->  
            let Just symbol = Map.lookup id register
            in Just (id, symbol)


getPos :: Symbol -> (Int, Int)
getPos (Symbol _ _ _ line col) = (line, col)


-- Symbol types 

fromPrimitive :: PrimitiveType -> SType
fromPrimitive IntegerType = Integer
fromPrimitive BooleanType = Boolean
fromPrimitive CharType = Char
fromPrimitive StringType = String

fromType :: Type -> SType
fromType (Primitive primitive) = fromPrimitive primitive
fromType (ArrayType (IntegerLiteral n) element) =
    Array (Just (fromIntegral n)) (fromType element)
fromType (ArrayType _ _) = Invalid

fromReturnType :: ReturnType -> SType
fromReturnType VoidType = Void
fromReturnType (PrimitiveReturnType primitive) = fromPrimitive primitive

fromParameter :: Parameter -> SType
fromParameter (PrimitiveParam _ primitive) = fromPrimitive primitive
fromParameter (ArrayParam _ element) = Array Nothing (fromType element)

fromFunction :: ReturnType -> [Parameter] -> Maybe Block -> SType
fromFunction returnType parameters maybeBlock =
    let prototype = case maybeBlock of
            Nothing -> True
            _ -> False
    in Function (map fromParameter parameters) (fromReturnType returnType) prototype

-- Can a value of type 'actual' be passed where 'expected' is required?
compatible :: SType -> SType -> Bool
compatible Invalid _ = True
compatible _ Invalid = True
compatible (Array size element) (Array size' element') =
    (size == Nothing || size == size') && compatible element element'
compatible expected actual = expected == actual


scoped :: Resolver a -> Resolver a
scoped resolver node state0 =
    let (node', state1) = resolver node (scopeEnter state0)
    in (node', scopeExit state1)


resolveMaybe :: Resolver a -> Resolver (Maybe a)
resolveMaybe = undefined


resolveList :: Resolver a -> Resolver [a]
resolveList = undefined


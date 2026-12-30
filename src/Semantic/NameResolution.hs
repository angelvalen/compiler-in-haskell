module Semantic.NameResolution where


import Semantic.ResolverState
import Parser.AST


type Resolver a = a -> ResolverState -> (a, ResolverState)


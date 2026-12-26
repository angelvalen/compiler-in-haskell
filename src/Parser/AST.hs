module Parser.AST where


data Located a = Located a Int Int
    deriving (Show)


type Program = [Located Declaration]


-- Declarations

data Declaration
    = VariableDecl (Located String) (Located Type) (Maybe (Located Initializer))
    | FunctionDecl (Located String) (Located ReturnType) [Located Parameter] (Maybe (Located Block))

data Initializer
    = ExprInitializer (Located Expression)
    | ArrayInitializer [Located Initializer]

data Parameter
    = PrimitiveParam (Located String) (Located PrimitiveType)
    | ArrayParam (Located String) (Located Type)


-- Types

data Type
    = Primitive (Located PrimitiveType)
    | ArrayType (Located Expression) (Located Type)

data PrimitiveType
    = IntegerType
    | BooleanType
    | CharType
    | StringType

data ReturnType
    = PrimitiveReturnType (Located PrimitiveType)
    | VoidType


-- Statements

data Statement
    = DeclStatement (Located Declaration)
    | ExprStatement (Located Expression)
    | IfStatement (Located Expression) (Located Block) (Maybe (Located Block))
    | ForStatement (Maybe (Located Expression))
                   (Maybe (Located Expression))
                   (Maybe (Located Expression))
                   (Located Block)
    | PrintStatement [Located Expression]
    | ReturnStatement (Maybe (Located Expression))
    | BlockStatement (Located Block)

data Block = Block [Located Statement]


-- Expressions

data Expression
    = Assignment (Located Expression) (Located Expression)
    | BinaryExpression BinaryOperator (Located Expression) (Located Expression)
    | UnaryExpression UnaryOperator (Located Expression)
    | PostfixExpression PostfixOperator (Located Expression)
    | FunctionCall (Located Expression) [Located Expression]
    | ArrayIndexing (Located Expression) (Located Expression)
    | IntegerLiteral Int
    | BooleanLiteral Bool
    | CharLiteral Char
    | StringLiteral String
    | Variable String


data BinaryOperator
    = Plus
    | Minus
    | Mult
    | Div
    | Mod
    | Exp
    | Or
    | And
    | Equal
    | NotEqual
    | LessThan
    | LessEqual
    | GreaterThan
    | GreaterEqual

data UnaryOperator
    = Not
    | Negative

data PostfixOperator
    = Increment
    | Decrement

module Parser.AST where


type SymbolId = Integer


data Located a = Located a Int Int
    deriving (Show, Eq)


data Program = Program [Located Declaration]
    deriving (Show, Eq)


-- Declarations

data Declaration
    = VariableDecl String Type (Maybe Initializer)
    | FunctionDecl String ReturnType [Parameter] (Maybe Block)
    deriving (Show, Eq)

data Initializer
    = ExprInitializer Expression
    | ArrayInitializer [Initializer]
    deriving (Show, Eq)

data Parameter
    = PrimitiveParam String PrimitiveType
    | ArrayParam String Type
    deriving (Show, Eq)


-- Types

data Type
    = Primitive PrimitiveType
    | ArrayType Expression Type
    deriving (Show, Eq)

data PrimitiveType
    = IntegerType
    | BooleanType
    | CharType
    | StringType
    deriving (Show, Eq)

data ReturnType
    = PrimitiveReturnType PrimitiveType
    | VoidType
    deriving (Show, Eq)


-- Statements

data Statement
    = DeclStatement Declaration
    | ExprStatement Expression
    | IfStatement Expression Block (Maybe Block)
    | ForStatement (Maybe Expression)
                   (Maybe Expression)
                   (Maybe Expression)
                   Block
    | PrintStatement [Expression]
    | ReturnStatement (Maybe Expression)
    | BlockStatement Block
    deriving (Show, Eq)

data Block = Block [Located Statement]
    deriving (Show, Eq)


-- Expressions

data Expression
    = Assignment Expression Expression
    | BinaryExpression BinaryOperator Expression Expression
    | UnaryExpression UnaryOperator Expression
    | PostfixExpression PostfixOperator Expression
    | FunctionCall Expression [Expression]
    | ArrayIndexing Expression Expression
    | IntegerLiteral Integer
    | BooleanLiteral Bool
    | CharLiteral Char
    | StringLiteral String
    | Variable String (Maybe SymbolId)
    deriving (Show, Eq)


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
    deriving (Show, Eq)

data UnaryOperator
    = Not
    | Negative
    deriving (Show, Eq)

data PostfixOperator
    = Increment
    | Decrement
    deriving (Show, Eq)
    
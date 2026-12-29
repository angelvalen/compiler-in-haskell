module Parser.AST where


data Located a = Located a Int Int
    deriving (Show)


data Program = Program [Located Declaration]
    deriving (Show)


-- Declarations

data Declaration
    = VariableDecl String Type (Maybe Initializer)
    | FunctionDecl String ReturnType [Parameter] (Maybe Block)
    deriving (Show)

data Initializer
    = ExprInitializer Expression
    | ArrayInitializer [Initializer]
    deriving (Show)

data Parameter
    = PrimitiveParam String PrimitiveType
    | ArrayParam String Type
    deriving (Show)


-- Types

data Type
    = Primitive PrimitiveType
    | ArrayType Expression Type
    deriving (Show)

data PrimitiveType
    = IntegerType
    | BooleanType
    | CharType
    | StringType
    deriving (Show)

data ReturnType
    = PrimitiveReturnType PrimitiveType
    | VoidType
    deriving (Show)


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
    deriving (Show)

data Block = Block [Located Statement]
    deriving (Show)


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
    | Variable String
    deriving (Show)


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
    deriving (Show)

data UnaryOperator
    = Not
    | Negative
    deriving (Show)

data PostfixOperator
    = Increment
    | Decrement
    deriving (Show)
    
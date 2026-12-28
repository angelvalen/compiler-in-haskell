module Parser.AST where


data Located a = Located a Int Int
    deriving (Show)


data Program = Program [Located Declaration]


-- Declarations

data Declaration
    = VariableDecl String Type (Maybe Initializer)
    | FunctionDecl String ReturnType [Parameter] (Maybe Block)

data Initializer
    = ExprInitializer Expression
    | ArrayInitializer [Initializer]

data Parameter
    = PrimitiveParam String PrimitiveType
    | ArrayParam String Type


-- Types

data Type
    = Primitive PrimitiveType
    | ArrayType Expression Type

data PrimitiveType
    = IntegerType
    | BooleanType
    | CharType
    | StringType

data ReturnType
    = PrimitiveReturnType PrimitiveType
    | VoidType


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

data Block = Block [Located Statement]


-- Expressions

data Expression
    = Assignment Expression Expression
    | BinaryExpression BinaryOperator Expression Expression
    | UnaryExpression UnaryOperator Expression
    | PostfixExpression PostfixOperator Expression
    | FunctionCall Expression [Expression]
    | ArrayIndexing Expression Expression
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
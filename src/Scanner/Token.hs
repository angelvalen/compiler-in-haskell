module Scanner.Token where


data LexError = LexError String Int Int
    deriving (Show, Eq)


data Token
    
    -- Statements
    = TkIf
    | TkElse
    | TkFor
    | TkWhile
    | TkReturn
    | TkPrint
    
    -- Types
    | TkIntegerType
    | TkBooleanType
    | TkCharType
    | TkStringType
    | TkArrayType
    | TkFunctionType
    | TkVoid

    -- Literals
    | TkInteger Integer
    | TkBoolean Bool
    | TkChar Char
    | TkString String

    -- Operators
    | TkPlus
    | TkMinus
    | TkMult
    | TkDiv
    | TkMod
    | TkExp
    | TkOr
    | TkAnd
    | TkNot
    | TkEqual
    | TkNotEqual
    | TkLessThan
    | TkLessEqual
    | TkGreaterThan
    | TkGreaterEqual
    | TkAssign
    | TkIncrement
    | TkDecrement
    
    -- Delimeters
    | TkComma
    | TkSemicolon
    | TkColon
    | TkRParenthesis
    | TkLParenthesis
    | TkRBracket
    | TkLBracket
    | TkRBrace
    | TkLBrace

    -- Identifiers
    | TkIdentifier String

    -- Special Tokens
    | TkEOF
    
    deriving (Show, Eq)


keywords :: [(String, Token)]
keywords = [ 

    -- Statements
    ("if", TkIf),
    ("else", TkElse),
    ("for", TkFor),
    ("while", TkWhile),
    ("return", TkReturn),
    ("print", TkPrint),

    -- Types
    ("integer", TkIntegerType),
    ("boolean", TkBooleanType),
    ("char", TkCharType),
    ("string", TkStringType),
    ("array", TkArrayType),
    ("function", TkFunctionType),
    ("void", TkVoid),

    -- Boolean literals
    ("true", TkBoolean True),
    ("false", TkBoolean False)
    ]


data LocatedToken = LocatedToken Token Int Int
    deriving (Show, Eq)


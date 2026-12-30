module ExpectedParser where

import Parser.AST
import Parser.Utils

-- Shorthands

int :: Type
int = Primitive IntegerType

value :: Expression -> Maybe Initializer
value = Just . ExprInitializer

local :: String -> Type -> Maybe Initializer -> Statement
local name varType initial = DeclStatement (VariableDecl name varType initial)

intF :: String -> [Parameter] -> Maybe Block -> Declaration
intF name = FunctionDecl name (PrimitiveReturnType IntegerType)

var :: String -> Expression
var s = Variable s Nothing


-- basic.src

expectedBasicProgram :: (Program, [ParseError])
expectedBasicProgram = (Program
    [
      Located (VariableDecl "limit" int (value (IntegerLiteral 5))) 2 1,
      Located (intF "main" [] (Just (Block
        [
          Located (local "i" int Nothing) 5 5,
          Located (local "sum" int (value (IntegerLiteral 0))) 6 5,
          Located (ForStatement
            (Just (Assignment (var "i") (IntegerLiteral 1)))
            (Just (BinaryExpression LessEqual (var "i") (var "limit")))
            (Just (PostfixExpression Increment (var "i")))
            (Block
                [
                  Located (ExprStatement (Assignment (var "sum")
                    (BinaryExpression Plus (var "sum") (var "i")))) 8 9
                ])) 7 5,
          Located (IfStatement (BinaryExpression GreaterThan (var "sum") (IntegerLiteral 10))
            (Block
                [
                  Located (PrintStatement
                    [StringLiteral "sum: ", var "sum", StringLiteral "\\n"]) 11 9
                ])
            (Just (Block
                [ Located (PrintStatement [StringLiteral "small\\n"]) 13 9 ]))) 10 5,
          Located (ReturnStatement (Just (IntegerLiteral 0))) 15 5
        ]))) 4 1
    ], [])


-- complex.src

expectedComplexProgram :: (Program, [ParseError])
expectedComplexProgram = (Program
    [
      Located (VariableDecl "size" int (value (IntegerLiteral 3))) 2 1,
      Located (VariableDecl "grid" (ArrayType (IntegerLiteral 2) (ArrayType (IntegerLiteral 2) int))
        (Just (ArrayInitializer
            [
              ArrayInitializer [ExprInitializer (IntegerLiteral 1), ExprInitializer (IntegerLiteral 2)],
              ArrayInitializer [ExprInitializer (IntegerLiteral 3), ExprInitializer (IntegerLiteral 4)]
            ]))) 3 1,
      Located (VariableDecl "name" (Primitive StringType) (value (StringLiteral "test"))) 4 1,
      Located (intF "fact" [PrimitiveParam "n" IntegerType] Nothing) 6 1,
      Located total 8 1,
      Located showFunction 17 1,
      Located fact 24 1,
      Located mainFunction 31 1
    ], [])

total :: Declaration
total = intF "total"
    [ArrayParam "values" int, PrimitiveParam "n" IntegerType]
    (Just (Block
        [
          Located (local "i" int Nothing) 9 5,
          Located (local "acc" int (value (IntegerLiteral 0))) 10 5,
          Located (ForStatement
            (Just (Assignment (var "i") (IntegerLiteral 0)))
            (Just (BinaryExpression LessThan (var "i") (var "n")))
            (Just (PostfixExpression Increment (var "i")))
            (Block
                [
                  Located (ExprStatement (Assignment (var "acc")
                    (BinaryExpression Plus (var "acc")
                        (ArrayIndexing (var "values") (var "i"))))) 12 9
                ])) 11 5,
          Located (ReturnStatement (Just (var "acc"))) 14 5
        ]))

showFunction :: Declaration
showFunction = FunctionDecl "show" VoidType
    [PrimitiveParam "c" CharType, PrimitiveParam "ok" BooleanType]
    (Just (Block
        [
          Located (IfStatement
            (BinaryExpression Or
                (BinaryExpression And (var "ok")
                    (UnaryExpression Not
                        (BinaryExpression Equal (var "c") (CharLiteral 'x'))))
                (BinaryExpression NotEqual (var "c") (CharLiteral '\n')))
            (Block
                [ Located (PrintStatement [var "name", var "c", var "ok"]) 19 9 ])
            Nothing) 18 5,
          Located (ReturnStatement Nothing) 21 5
        ]))

fact :: Declaration
fact = intF "fact" [PrimitiveParam "n" IntegerType] (Just (Block
    [
      Located (IfStatement (BinaryExpression LessEqual (var "n") (IntegerLiteral 1))
        (Block [ Located (ReturnStatement (Just (IntegerLiteral 1))) 26 9 ])
        Nothing) 25 5,
      Located (ReturnStatement (Just (BinaryExpression Mult (var "n")
        (FunctionCall (var "fact") [BinaryExpression Minus (var "n") (IntegerLiteral 1)])))) 28 5
    ]))

mainFunction :: Declaration
mainFunction = intF "main" [] (Just (Block
    [
      Located (local "list" (ArrayType (IntegerLiteral 3) int)
        (Just (ArrayInitializer (map (ExprInitializer . IntegerLiteral) [4, 5, 6])))) 32 5,
      Located (local "a" int Nothing) 33 5,
      Located (local "b" int Nothing) 34 5,
      -- a = b = -total(list, size) % 7 + 2 ^ 3 ^ 1 / 4;
      Located (ExprStatement (Assignment (var "a") (Assignment (var "b")
        (BinaryExpression Plus
            (BinaryExpression Mod
                (UnaryExpression Negative
                    (FunctionCall (var "total") [var "list", var "size"]))
                (IntegerLiteral 7))
            (BinaryExpression Div
                (BinaryExpression Exp (IntegerLiteral 2) (BinaryExpression Exp (IntegerLiteral 3) (IntegerLiteral 1)))
                (IntegerLiteral 4)))))) 35 5,
      Located (BlockStatement (Block
        [
          Located (local "flag" (Primitive BooleanType)
            (value (BinaryExpression GreaterEqual (var "a") (var "b")))) 37 9,
          Located (ExprStatement
            (FunctionCall (var "show") [CharLiteral 'y', var "flag"])) 38 9
        ])) 36 5,
      Located (ExprStatement (PostfixExpression Decrement gridElement)) 40 5,
      Located (ForStatement Nothing Nothing Nothing (Block
        [
          Located (ReturnStatement (Just (FunctionCall (var "fact") [gridElement]))) 42 9
        ])) 41 5
    ]))
  where
    gridElement = ArrayIndexing (ArrayIndexing (var "grid") (IntegerLiteral 1)) (IntegerLiteral 0)


-- syntax-error.src

expectedErrorProgram :: (Program, [ParseError])
expectedErrorProgram = (Program
    [
      Located (intF "main" [] (Just (Block
        [ Located (local "x" int (value (IntegerLiteral 1))) 8 5 ]))) 7 1,
      Located (VariableDecl "ok" (Primitive BooleanType) (value (BooleanLiteral True))) 14 1
    ],
    [
      ParseError "Expected an expression" 1 14,
      ParseError "Expected a valid type" 3 25,
      ParseError "Expected an expression" 9 9,
      ParseError "Expected TkSemicolon" 11 5,
      ParseError "Expected TkRBrace" 18 1
    ])
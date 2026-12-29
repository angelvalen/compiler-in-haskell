module TestParser where


import Parser.Parser
import Scanner.Token


-- Builds one source line
line :: Int -> [Token] -> [LocatedToken]
line n ts = zipWith (\col t -> LocatedToken t n col) [1 ..] ts


program :: [LocatedToken]
program = concat
    -- x : integer = 2 + 3 * 4;
    [ line 1 [TkIdentifier "x", TkColon, TkIntegerType, TkAssign, TkInteger 2, TkPlus,
              TkInteger 3, TkMult, TkInteger 4, TkSemicolon],
    -- main : function void () = {
      line 2 [TkIdentifier "main", TkColon, TkFunctionType, TkVoid, TkLParenthesis,
              TkRParenthesis, TkAssign, TkLBrace],
    -- a : array [3] integer = {1, 2, 3};
      line 3 [TkIdentifier "a", TkColon, TkArrayType, TkLBracket, TkInteger 3, TkRBracket,
              TkIntegerType, TkAssign, TkLBrace, TkInteger 1, TkComma, TkInteger 2,
              TkComma, TkInteger 3, TkRBrace, TkSemicolon],
    -- a[0] = 2 ^ 3 ^ 2;
      line 4 [TkIdentifier "a", TkLBracket, TkInteger 0, TkRBracket, TkAssign, TkInteger 2,
              TkExp, TkInteger 3, TkExp, TkInteger 2, TkSemicolon],
    -- print a[0], x;
      line 5 [TkPrint, TkIdentifier "a", TkLBracket, TkInteger 0, TkRBracket, TkComma,
              TkIdentifier "x", TkSemicolon],
    -- return; }
      line 6 [TkReturn, TkSemicolon, TkRBrace],
    -- y : integer = ;
      line 7 [TkIdentifier "y", TkColon, TkIntegerType, TkAssign, TkSemicolon],
    -- z : boolean = true;
      line 8 [TkIdentifier "z", TkColon, TkBooleanType, TkAssign, TkBoolean True,
              TkSemicolon, TkEOF]
    ]


main :: IO ()
main = do
    print (parse program)
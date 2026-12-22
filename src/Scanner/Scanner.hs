module Scanner.Scanner where


import Scanner.Token
import Data.Char (isAsciiLower, isDigit)


isIdentifierChar :: Char -> Bool
isIdentifierChar c =
    ('a' <= c && c <= 'z') ||
    ('A' <= c && c <= 'Z') ||
    ('0' <= c && c <= '9') ||
    c == '_'
    

scan :: String -> ([LocatedToken], [LexError])
scan source = scanTokens source 1 1


scanTokens :: String -> Int -> Int -> ([LocatedToken], [LexError])
scanTokens [] row col = ([LocatedToken TkEOF row col],[])
scanTokens xs row col = 

    case tokenOrError of
        Right (LocatedToken TkEOF row col) -> ([LocatedToken TkEOF row col], errors)
        Right tk -> (tk:tokens, errors)
        Left err -> (tokens, err:errors)

    where (tokenOrError, remaining, nextRow, nextCol) = nextToken xs row col
          (tokens, errors) = scanTokens remaining nextRow nextCol


nextToken :: String -> Int -> Int -> (Either LexError LocatedToken, String, Int, Int)

nextToken [] row col = (Right (LocatedToken TkEOF row col), [], row, col)

-- Whitespaces, new-line and comments (skip them)
nextToken (' ':xs)     row col = nextToken xs row (col + 1)
nextToken ('\n':xs)    row col = nextToken xs (row + 1) 1
nextToken ('/':'/':xs) row col = nextToken rest row (col + charsRead)
    where (read, rest) = span (\x -> x /= '\n') xs
          charsRead = length read + 2

-- Operators
nextToken ('+':'+':xs) row col = (Right (LocatedToken TkIncrement row col), xs, row, col + 2)
nextToken ('+':xs)     row col = (Right (LocatedToken TkPlus row col), xs, row, col + 1)
nextToken ('-':'-':xs) row col = (Right (LocatedToken TkDecrement row col), xs, row, col + 2)
nextToken ('-':xs)     row col = (Right (LocatedToken TkMinus row col), xs, row, col + 1)
nextToken ('*':xs)     row col = (Right (LocatedToken TkMult row col), xs, row, col + 1)
nextToken ('/':xs)     row col = (Right (LocatedToken TkDiv row col), xs, row, col + 1)
nextToken ('%':xs)     row col = (Right (LocatedToken TkMod row col), xs, row, col + 1)
nextToken ('^':xs)     row col = (Right (LocatedToken TkExp row col), xs, row, col + 1)
nextToken ('|':'|':xs) row col = (Right (LocatedToken TkOr row col), xs, row, col + 2)
nextToken ('&':'&':xs) row col = (Right (LocatedToken TkAnd row col), xs, row, col + 2)
nextToken ('!':'=':xs) row col = (Right (LocatedToken TkNotEqual row col), xs, row, col + 2)
nextToken ('!':xs)     row col = (Right (LocatedToken TkNot row col), xs, row, col + 1)
nextToken ('=':'=':xs) row col = (Right (LocatedToken TkEqual row col), xs, row, col + 2)
nextToken ('=':xs)     row col = (Right (LocatedToken TkAssign row col), xs, row, col + 1)
nextToken ('<':'=':xs) row col = (Right (LocatedToken TkLessEqual row col), xs, row, col + 2)
nextToken ('<':xs)     row col = (Right (LocatedToken TkLessThan row col), xs, row, col + 1)
nextToken ('>':'=':xs) row col = (Right (LocatedToken TkGreaterEqual row col), xs, row, col + 2)
nextToken ('>':xs)     row col = (Right (LocatedToken TkGreaterThan row col), xs, row, col + 1)

-- Delimiters
nextToken (',':xs) row col = (Right (LocatedToken TkComma row col), xs, row, col + 1)
nextToken (';':xs) row col = (Right (LocatedToken TkSemicolon row col), xs, row, col + 1)
nextToken (':':xs) row col = (Right (LocatedToken TkColon row col), xs, row, col + 1)
nextToken ('(':xs) row col = (Right (LocatedToken TkLParenthesis row col), xs, row, col + 1)
nextToken (')':xs) row col = (Right (LocatedToken TkRParenthesis row col), xs, row, col + 1)
nextToken ('[':xs) row col = (Right (LocatedToken TkLBracket row col), xs, row, col + 1)
nextToken (']':xs) row col = (Right (LocatedToken TkRBracket row col), xs, row, col + 1)
nextToken ('{':xs) row col = (Right (LocatedToken TkLBrace row col), xs, row, col + 1)
nextToken ('}':xs) row col = (Right (LocatedToken TkRBrace row col), xs, row, col + 1)

-- Literal string
nextToken ('"':xs) row col =
    case rest of 
        ('"':remaining) -> (Right (LocatedToken (TkString name) row col), remaining, row, col + charsRead + 1)
        _ -> (Left (LexError "Quotation not closed (string)." row col), rest, row, col + charsRead)
    -- Stops on next ", new line or EOF
    where (name, rest) = span (\x -> x /= '"' && x /= '\n') xs
          charsRead = 1 + length name

-- Literal char (including '\n')
nextToken ('\'':xs) row col =

    case rest of 
        ('\'':remaining)
            | length name == 1 -> (Right (LocatedToken (TkChar (last name)) row col), remaining, row, col + charsRead + 1)
            | name == "\\n" -> (Right (LocatedToken (TkChar '\n') row col), remaining, row, col + charsRead + 1)
            | otherwise -> (Left (LexError ("Invalid character literal: " ++ name) row col), remaining, row, col + charsRead + 1)
        _ -> (Left (LexError "Quotation not closed (char)." row col), rest, row, col + charsRead)
    -- Stops on next ", new line or EOF
    where (name, rest) = span (\x -> x /= '\'' && x /= '\n') xs
          charsRead = 1 + length name

-- Other symbols
nextToken (c:xs) row col

    -- Literal integer
    | isDigit(c) = 

        let (name, rest) = span isDigit (c:xs)
            charsRead = length name
            number = read name 
        in (Right (LocatedToken (TkInteger number) row col), rest, row, col + charsRead)
    
    -- Identifier or keyword
    | isAsciiLower(c) =

        let (name, rest) = span isIdentifierChar (c:xs)
            charsRead = length name
        in case lookup name keywords of
            Just token -> (Right (LocatedToken token row col), rest, row, col + charsRead)
            Nothing -> (Right (LocatedToken (TkIdentifier name) row col), rest, row, col + charsRead)

    -- Invalid character
    | otherwise = (Left (LexError ("Unexpected character: " ++ [c]) row col), xs, row, col + 1)


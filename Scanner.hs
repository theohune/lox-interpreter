module Scanner (scanTokens) where

import Data.Maybe
import Data.Char

import Tokens
import System.IO
import Debug.Trace (trace)

scanTokens :: [Char] -> [Token]
scanTokens str = scanTokens' 1 str []


-- Function to run the scanner with a .lox file to read.  Usage: runScannerFromFile "filename.lox"
runScannerFromFile :: FilePath -> IO ()
runScannerFromFile filename = do
    content <- readFile filename
    let tokens = scanTokens content
    mapM_ print tokens

-- Scans tokens while keeping track of line number by doing recursive calls
scanTokens' :: Int -> [Char] -> [Token] -> [Token]
scanTokens' line [] tokens = reverse(TOKEN EOF "" NONE line : tokens) -- Adds EOF last and reverse the list
scanTokens' line (c:cs) tokens -- Recursive case: scan the next character
    | c == '('  = scanTokens' line cs (singleToken LEFT_PAREN tokens)
    | c == ')'  = scanTokens' line cs (singleToken RIGHT_PAREN tokens)
    | c == '{'  = scanTokens' line cs (singleToken LEFT_BRACE tokens)
    | c == '}'  = scanTokens' line cs (singleToken RIGHT_BRACE tokens)
    | c == ','  = scanTokens' line cs (singleToken COMMA tokens)
    | c == '.'  = scanTokens' line cs (singleToken DOT tokens)
    | c == '-'  = scanTokens' line cs (singleToken MINUS tokens)
    | c == '+'  = scanTokens' line cs (singleToken PLUS tokens)
    | c == ';'  = scanTokens' line cs (singleToken SEMICOLON tokens)
    | c == '*'  = scanTokens' line cs (singleToken STAR tokens)
    -- Two-char-tokens, possibly a !=:
    | c == '!'  = matchToken '=' BANG_EQUAL BANG cs tokens
    | c == '='  = matchToken '=' EQUAL_EQUAL EQUAL cs tokens
    | c == '<'  = matchToken '=' LESS_EQUAL LESS cs tokens
    | c == '>'  = matchToken '=' GREATER_EQUAL GREATER cs tokens
    -- Special case for '/':
    | c == '/'  = if startsWith "/" cs  -- Check if the next character is '/'
                then scanComment line cs tokens
                else scanTokens' line cs (singleToken SLASH tokens)
    -- Scan a string, number or identifier:
    | c == '"'  = scanString line cs tokens
    | isDigit c = scanNumber line (c:cs) tokens
    | isAlphaChar c = scanIdentifier line (c:cs) tokens
    -- New line:
    | c == '\n' = scanTokens' (line + 1) cs tokens
    -- Ignore whitespaces:
    | isSpace c = scanTokens' line cs tokens
    -- Not a valid TokenType:
    | otherwise = error $ "scanner error line " ++ show line ++ " - '" ++ [c] ++ "' is not a valid TokenType"
  where
    -- Function to add a single token to the list
    singleToken :: TokenType -> [Token] -> [Token]
    singleToken ttype tokens = TOKEN ttype [c] NONE line : tokens
    
    -- Function to match and add match token based on the next character
    matchToken :: Char -> TokenType -> TokenType -> [Char] -> [Token] -> [Token]
    matchToken current expectedTokenType fallbackTokenType remainingChars tokens = 
        if startsWith [current] remainingChars
        then scanTokens' line (tail remainingChars) (TOKEN expectedTokenType [c, current] NONE line : tokens)
        else scanTokens' line remainingChars (TOKEN fallbackTokenType [c] NONE line : tokens)

-- Function for "scanning" a comment
scanComment :: Int -> [Char] -> [Token] -> [Token]
scanComment line [] tokens = scanTokens' line [] tokens -- Comment at last line
scanComment line ('\n':cs) tokens = scanTokens' (line + 1) cs tokens  -- '\n'
scanComment line (_:cs) tokens = scanComment line cs tokens  -- Recursive case

-- Function to scan a string
scanString :: Int -> [Char] -> [Token] -> [Token]
scanString line input tokens = scanString' line "" input
    where
        scanString' line accStr [] = error "Unterminated string."  -- Handle EOF with no closing quote
        scanString' line accStr ('"':rest) = scanTokens' line rest (TOKEN STRING accStr (STR accStr) line : tokens)  -- End of string
        scanString' line accStr ('\n':rest) = scanString' (line + 1) (accStr ++ "\n") rest  -- Track new lines
        scanString' line accStr (c:rest) = scanString' line (accStr ++ [c]) rest  -- Continue scanning

-- Function to scan a number
scanNumber :: Int -> [Char] -> [Token] -> [Token]
scanNumber line input tokens =
    let (num, rest) = span isDigit input -- Find the end of the number
        (fraction, rest') = if startsWith "." rest && isDigit (head (tail rest))-- Check if the next character is a '.' (fractional part) and a number comes after
                            then let (frac, rest'') = span isDigit (tail rest) -- Find the end of the fractional part
                                 in ('.' : frac, rest'') -- Add the '.' to the fractional part
                            else ("", rest) -- No fractional part
        number = num ++ fraction -- Combine the number and the potentially fractional part
    in scanTokens' line rest' (TOKEN NUMBER number (NUM (read number)) line : tokens) -- Add the number token to the list

-- Function to scan an identifier
scanIdentifier :: Int -> [Char] -> [Token] -> [Token]
scanIdentifier line input tokens =
    let (ident, rest) = span isAlphaNumericChar input
        (ttype, literal) = case ident of
            "true"   -> (TRUE, TRUE_LIT)
            "false"  -> (FALSE, FALSE_LIT)
            "nil"    -> (NIL, NIL_LIT)
            "and"    -> (AND, NONE)
            "class"  -> (CLASS, NONE)
            "else"   -> (ELSE, NONE)
            "fun"    -> (FUN, NONE)
            "for"    -> (FOR, NONE)
            "if"     -> (IF, NONE)
            "or"     -> (OR, NONE)
            "print"  -> (PRINT, NONE)
            "return" -> (RETURN, NONE)
            "super"  -> (SUPER, NONE)
            "this"   -> (THIS, NONE)
            "var"    -> (VAR, NONE)
            "while"  -> (WHILE, NONE)
            _        -> (IDENTIFIER, ID ident) -- Identifiers should store their name as a literal
    in scanTokens' line rest (TOKEN ttype ident literal line : tokens)

-- Function to check if a string starts with another string
startsWith :: [Char] -> [Char] -> Bool
startsWith startstr str = startstr == take (length startstr) str

-- Function to identify Identifier char such as Alpha or '_'
isAlphaChar :: Char -> Bool
isAlphaChar c = isAlpha c || c == '_'

-- Function to identify Alpha Numeric chars including '_'
isAlphaNumericChar :: Char -> Bool
isAlphaNumericChar c = isAlphaChar c || isDigit c
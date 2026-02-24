module Parser (parse) where

import Scanner (scanTokens)
import Tokens
import ParseTreeTypes

-- Parse a list of tokens into a parse tree
parse :: [Token] -> ParseTree
parse tokens = 
    case parseDeclarations tokens of
        (declarations, []) -> ParseTree(declarations)
        (_, remaining) -> error $ "Unexpected amount of tokens remaining: " ++ show remaining

-- Function to parse a file by first scanning it
runParserFromFile :: FilePath -> IO ()
runParserFromFile filename = do
    content <- readFile filename
    let tokens = scanTokens content
    let parseTree = parse tokens
    print parseTree

-- Function to consume a specific token type, returning the token and the rest of the tokens
consume :: TokenType -> String -> [Token] -> (Token, [Token])
consume expectedType errorMsg tokens =
    case tokens of
        (token@(TOKEN t _ _ _) : rest) | t == expectedType -> (token, rest)
        (TOKEN _ lexeme _ line : _) -> error $ parserError line lexeme errorMsg
        _ -> error errorMsg
        
-- Function to match a list of token types, returning the rest of the tokens if they match
match :: [TokenType] -> [Token] -> Maybe [Token]
match expectedTypes tokens =
    case tokens of
        (TOKEN t _ _ _ : rest) | t `elem` expectedTypes -> Just rest
        _ -> Nothing

-- Helper function to get the line number from a list of tokens
getLineNumber :: [Token] -> Int
getLineNumber (TOKEN _ _ _ line : _) = line
getLineNumber _ = error "No line number available"

-- Function to format parser error messages
parserError :: Int -> String -> String -> String
parserError line lexeme errorMsg = "Parser error at line " ++ show line ++ " - \"" ++ lexeme ++ "\" - " ++ errorMsg

-- Parse declarations
parseDeclarations :: [Token] -> ([Declaration], [Token])
parseDeclarations tokens =
    case tokens of
        [] -> ([], []) -- Empty
        (TOKEN EOF _ _ _: rest) -> ([], rest) -- EOF
        _  -> let (declaration, rest) = parseDeclaration tokens
                  (declarations, restTokens) = parseDeclarations rest
              in (declaration : declarations, restTokens)

-- Parse a declaration
parseDeclaration :: [Token] -> (Declaration, [Token])
parseDeclaration tokens =
    case tokens of
        (TOKEN VAR _ _ _ : rest) -> parseVarDeclaration rest
        (TOKEN FUN _ _ _ : rest) -> parseFunDeclaration rest
        _ -> let (stmt, rest) = parseStatement tokens
             in (Statement stmt, rest)  -- Wrap statements inside a Declaration

-- Parse a function declaration
parseFunDeclaration :: [Token] -> (Declaration, [Token])
parseFunDeclaration tokens =
    let (name, rest) = consume IDENTIFIER "Expected function name." tokens
        (_, rest1) = consume LEFT_PAREN "Expected '(' after function name." rest
        (params, rest2) = parseParams rest1
        (_, rest3) = consume RIGHT_PAREN "Expected ')' after function parameters." rest2
        (_, rest4) = consume LEFT_BRACE "Expected '{' before function body." rest3
        (body, rest5) = buildBlock rest4
        (_, rest6) = consume RIGHT_BRACE "Expected '}' after function body." rest5
    in (FunDecl name params body, rest6)

-- Parse function parameters
parseParams :: [Token] -> ([Token], [Token])
parseParams tokens =
    case tokens of
        (TOKEN RIGHT_PAREN _ _ _: rest) -> ([], tokens)  -- No parameters
        _ -> 
            let (param, rest1) = consume IDENTIFIER "Expected parameter name." tokens
            in case match [COMMA] rest1 of
                Just rest2 -> let (params, rest3) = parseParams rest2
                              in (param : params, rest3)
                Nothing -> ([param], rest1)

-- Parse a variable declaration
parseVarDeclaration :: [Token] -> (Declaration, [Token])
parseVarDeclaration tokens =
    case tokens of
        (token@(TOKEN IDENTIFIER _ _ line) : TOKEN EQUAL _ _ _: rest) ->
            let (expr, remaining) = parseExpression rest
            in case remaining of
                (TOKEN SEMICOLON _ _ _: rest2) -> (VarDecl token (Just expr), rest2)
                (TOKEN _ lexeme _ _ : _) -> error $ parserError line lexeme "Expected ';' after variable declaration"
                _ -> error "Expected ';' after variable declaration"
        (token@(TOKEN IDENTIFIER _ _ line) : TOKEN SEMICOLON _ lexeme _: rest) -> (VarDecl token Nothing, rest)
        (TOKEN _ lexeme _ line : _) -> error $ parserError line lexeme "Invalid variable declaration"
        _ -> error "Invalid variable declaration"


-- Parse a single statement
parseStatement :: [Token] -> (Stmt, [Token])
parseStatement tokens =
    case tokens of
        (TOKEN FOR _ _ _: rest) -> parseForStatement rest
        (TOKEN IF _ _ _: rest) -> parseIfStatement rest
        (TOKEN PRINT _ _ _: rest) -> parsePrintStatement rest
        (TOKEN RETURN _ _ _ : rest) -> parseReturnStatement rest
        (TOKEN WHILE _ _ _: rest) -> parseWhileStatement rest
        (TOKEN LEFT_BRACE _ _ _: rest) -> parseBlockStatement rest
        _ -> parseExpressionStatement tokens -- Default to expression statement

-- Parse a for statement
parseForStatement :: [Token] -> (Stmt, [Token])
parseForStatement tokens =
    let (_, tokens1) = consume LEFT_PAREN "Expected '(' after 'for'." tokens
        -- Handle initializer
        (init, tokens2) = 
            case tokens1 of
                (TOKEN SEMICOLON _ _ _: rest) -> (Nothing, rest)  -- No initializer
                (TOKEN VAR _ _ _: rest) -> 
                    let (varDecl, rest') = parseVarDeclaration rest
                    in (Just varDecl, rest')
                _ -> 
                    let (exprStmt, rest') = parseExpressionStatement tokens1
                    in (Just (Statement exprStmt), rest')
        -- Handle condition
        (cond, tokens3) =
            case tokens2 of
                (TOKEN SEMICOLON _ _ _: rest) -> (Nothing, tokens2)  -- No condition
                _ -> 
                    let (expr, rest') = parseExpression tokens2
                    in (Just expr, rest')
        (_, tokens4) = consume SEMICOLON "Expected ';' after loop condition." tokens3
        -- Handle update expression
        (update, tokens5) =
            case tokens4 of
                (TOKEN RIGHT_PAREN _ _ _: rest) -> (Nothing, tokens4)  -- No update expression
                _ -> 
                    let (expr, rest') = parseExpression tokens4
                    in (Just expr, rest')
        (_, tokens6) = consume RIGHT_PAREN "Expected ')' after for clauses." tokens5
        -- Parse loop body
        (body, tokens7) = parseStatement tokens6
    in (For init cond update body, tokens7)

-- Parse an if statement
parseIfStatement :: [Token] -> (Stmt, [Token])
parseIfStatement tokens =
    let (_, tokens1) = consume LEFT_PAREN "Expected '(' after 'if'." tokens
        (condition, tokens2) = parseExpression tokens1
        (_, tokens3) = consume RIGHT_PAREN "Expected ')' after if condition." tokens2
        (thenBranch, tokens4) = parseStatement tokens3
        (elseBranch, tokens5) =
            case match [ELSE] tokens4 of
                Just tokensAfterElse ->
                    let (stmt, tokensAfterElse') = parseStatement tokensAfterElse
                    in (Just stmt, tokensAfterElse')
                Nothing -> (Nothing, tokens4)
    in (If condition thenBranch elseBranch, tokens5)


-- Parse a print statement
parsePrintStatement :: [Token] -> (Stmt, [Token])
parsePrintStatement tokens =
    let (expr, tokens1) = parseExpression tokens
        (_, tokens2) = consume SEMICOLON "Expected ';' after print expression." tokens1
    in (Print expr, tokens2)

-- Parse a return statement.
parseReturnStatement :: [Token] -> (Stmt, [Token])
parseReturnStatement tokens =
    let (value, tokens1) =
            case tokens of
                (TOKEN SEMICOLON _ _ _ : _) -> (Nothing, tokens)  -- No return value
                _ -> let (expr, tokens') = parseExpression tokens in (Just expr, tokens')
        (_, tokens2) = consume SEMICOLON "Expected ';' after return value." tokens1
    in (Return value, tokens2)

-- Parse a while statement
parseWhileStatement :: [Token] -> (Stmt, [Token])
parseWhileStatement tokens =
    let (_, tokens1) = consume LEFT_PAREN "Expected '(' after 'while'." tokens
        (condition, tokens2) = parseExpression tokens1
        (_, tokens3) = consume RIGHT_PAREN "Expected ')' after while condition." tokens2
        (body, tokens4) = parseStatement tokens3
    in (While condition body, tokens4)

-- Parse a block statement, which contains multiple statements
parseBlockStatement :: [Token] -> (Stmt, [Token])
parseBlockStatement tokens =
    let (decls, tokens1) = buildBlock tokens
        (_, tokens2) = consume RIGHT_BRACE "Expected '}' after block." tokens1
    in (Block decls, tokens2)

-- Helper: Parse multiple statements inside a block
buildBlock :: [Token] -> ([Declaration], [Token])
buildBlock tokens =
    case tokens of
        (TOKEN RIGHT_BRACE _ _ _ : rest) -> ([], tokens)  -- Stop at '}'
        (TOKEN EOF lexeme _ line : _) -> error $ parserError line lexeme "Unexpected EOF inside block"  -- Handle EOF
        _ -> 
            let (decl, tokens1) = parseDeclaration tokens  -- Parse declaration
                (decls, tokens2) = buildBlock tokens1
            in (decl : decls, tokens2)


-- Parse an expression statement
parseExpressionStatement :: [Token] -> (Stmt, [Token])
parseExpressionStatement tokens =
    let (expr, rest1) = parseExpression tokens
        (_, rest2) = consume SEMICOLON "Expected ';' after expression." rest1
    in (Expression expr, rest2)

-- Expression parsing (recursive descent approach)
parseExpression :: [Token] -> (Expr, [Token])
parseExpression tokens = parseAssignment tokens

-- Assignment expression
parseAssignment :: [Token] -> (Expr, [Token])
parseAssignment tokens =
    let (expr, rest) = parseLogicOr tokens
    in case match [EQUAL] rest of
        Just rest2 -> 
            let (value, rest3) = parseAssignment rest2
            in case expr of
                Variable name -> (Assign name value, rest3)
                _ -> error $ parserError (getLineNumber tokens) (show expr) "Invalid assignment target"
        Nothing -> (expr, rest)

-- Helper function for left-associative binary expressions
parseBinaryExpression :: (TokenType -> Bool) -> ([Token] -> (Expr, [Token])) -> Expr -> [Token] -> (Expr, [Token])
parseBinaryExpression isOp next left tokens =
    case tokens of
        (token@(TOKEN t _ _ _): rest) | isOp t ->
            let (right, rest2) = next rest
            in parseBinaryExpression isOp next (Binary left token right) rest2
        _ -> (left, tokens)

-- Logical OR expression
parseLogicOr :: [Token] -> (Expr, [Token])
parseLogicOr tokens =
    let (left, rest) = parseLogicAnd tokens
    in parseBinaryExpression (`elem` [OR]) parseLogicAnd left rest

-- Logical AND expression
parseLogicAnd :: [Token] -> (Expr, [Token])
parseLogicAnd tokens =
    let (left, rest) = parseEquality tokens
    in parseBinaryExpression (`elem` [AND]) parseEquality left rest

-- Equality expression
parseEquality :: [Token] -> (Expr, [Token])
parseEquality tokens =
    let (left, rest) = parseComparison tokens
    in parseBinaryExpression (`elem` [EQUAL_EQUAL, BANG_EQUAL]) parseComparison left rest

-- Comparison expression
parseComparison :: [Token] -> (Expr, [Token])
parseComparison tokens =
    let (left, rest) = parseTerm tokens
    in parseBinaryExpression (`elem` [GREATER, GREATER_EQUAL, LESS, LESS_EQUAL]) parseTerm left rest

-- Term
parseTerm :: [Token] -> (Expr, [Token])
parseTerm tokens =
    let (left, rest) = parseFactor tokens
    in parseBinaryExpression (`elem` [PLUS, MINUS]) parseFactor left rest

-- Factor
parseFactor :: [Token] -> (Expr, [Token])
parseFactor tokens =
    let (left, rest) = parseUnary tokens
    in parseBinaryExpression (`elem` [STAR, SLASH]) parseUnary left rest

-- Unary
parseUnary :: [Token] -> (Expr, [Token])
parseUnary tokens =
    case match [MINUS, BANG] tokens of
        Just rest -> 
            let (right, remaining) = parseUnary rest
            in (Unary (head tokens) right, remaining)
        Nothing -> parseCall tokens

-- Call
parseCall :: [Token] -> (Expr, [Token])
parseCall tokens =
    let (left, rest) = parsePrimary tokens
    in parseCallLoop left rest

parseCallLoop :: Expr -> [Token] -> (Expr, [Token])
parseCallLoop expr tokens =
    case match [LEFT_PAREN] tokens of
        Just rest -> 
            let (args, rest1) = parseCallArguments [] rest
                (_, rest2) = consume RIGHT_PAREN "Expected ')' after function arguments." rest1
            in parseCallLoop (Call expr (head tokens) args) rest2
        Nothing -> (expr, tokens)

-- Parse function call arguments
parseCallArguments :: [Expr] -> [Token] -> ([Expr], [Token])
parseCallArguments args tokens =
    case match [RIGHT_PAREN] tokens of
        Just rest -> (args, tokens)
        Nothing -> 
            let (arg, rest1) = parseExpression tokens
            in case match [COMMA] rest1 of
                Just rest2 -> parseCallArguments (args ++ [arg]) rest2
                Nothing -> (args ++ [arg], rest1)
        
-- Primary
parsePrimary :: [Token] -> (Expr, [Token])
parsePrimary tokens =
    case tokens of
        (TOKEN FALSE _ _ _: rest) -> (Literal FALSE_LIT, rest)
        (TOKEN TRUE _ _ _: rest) -> (Literal TRUE_LIT, rest)
        (TOKEN NIL _ _ _: rest) -> (Literal NIL_LIT, rest)
        (TOKEN NUMBER _ n _: rest) -> (Literal n, rest)
        (TOKEN STRING _ s _: rest) -> (Literal s, rest)
        (TOKEN IDENTIFIER _ _ _: rest) -> (Variable (head tokens), rest)
        (TOKEN LEFT_PAREN _ _ _: rest) -> 
            let (expr, rest1) = parseExpression rest
                (_, rest2) = consume RIGHT_PAREN "Expected ')' after expression." rest1
            in (Grouping expr, rest2)
        (TOKEN _ lexeme _ line : _) -> error $ parserError line lexeme "Invalid syntax, expected literal, identifier, or '('"
        _ -> error $ "Unexpected token: " ++ show tokens

module ParseTreeTypes where
import Tokens
import Data.List (intercalate) -- Handles lists

-- Declaration data type
data Declaration
    = FunDecl Token [Token] [Declaration]
    | VarDecl Token (Maybe Expr)
    | Statement Stmt
-- Show instance for Declaration
instance Show Declaration where
    show (FunDecl name params body) = 
        "F DEC -> " ++ showToken name ++ "(" ++ intercalate "," (map showToken params) ++ "){" ++ unwords (map show body) ++ "}"
    show (VarDecl token (Just expr)) = "V DEC -> " ++ showToken token ++ "=" ++ show expr ++ ";"
    show (VarDecl token Nothing) = "V DEC -> " ++ showToken token ++ ";"
    show (Statement stmt) = show stmt

-- Statement data type
data Stmt
    = Expression Expr                                   -- expression statement
    | For (Maybe Declaration) (Maybe Expr) (Maybe Expr) Stmt   -- for loop
    | If Expr Stmt (Maybe Stmt)                         -- if statement
    | Print Expr                                        -- print statement
    | Return (Maybe Expr)                               -- return statement
    | While Expr Stmt                                   -- while loop
    | Block [Declaration]                               -- block               

-- Show instance for Stmt
instance Show Stmt where
    show (Expression expr) = show expr ++ ";"
    show (For init cond update body) =
        "for(" ++ maybe ";" show init ++ maybe "" ((" " ++) . show) cond ++ ";" ++ maybe "" ((" " ++) . show) update ++ ")" ++ show body
    show (If cond thenBranch elseBranch) = "if(" ++ show cond ++ ") " ++ show thenBranch ++ maybe ""(("else" ++) . show) elseBranch
    show (Print expr) = "print " ++ show expr ++ ";"
    show (Return expr) = "return" ++ maybe ""(("" ++) . show) expr ++ ";"
    show (While cond body) = "while(" ++ show cond ++ ") " ++ show body
    show (Block decls) = "{" ++ unwords (map show decls) ++ "}"

-- Expression data type
data Expr
    = Assign Token Expr               -- assignment: a = b
    | Logical Expr Token Expr         -- logical operations: a and b
    | Binary Expr Token Expr          -- binary operation: a + b
    | Call Expr Token [Expr]          -- function call: foo(a, b)
    | Grouping Expr                   -- grouping: (a)
    | Literal Literal                 -- literals: numbers, strings, etc.
    | Unary Token Expr                -- unary operation: -a
    | Variable Token                  -- variable access

-- Show instance for Expr
instance Show Expr where
    show (Assign target value) = showToken target ++ "=" ++ show value
    show (Logical left op right) = "(" ++ show left ++ showLogicalOp op ++ show right ++ ")"
    show (Binary left op right) = "(" ++ show left ++ showLogicalOp op ++ show right ++ ")"
    show (Call callee _ args) = show callee ++ "(" ++ intercalate "," (map show args) ++ ")"
    show (Grouping expr) = "(" ++ show expr ++ ")"
    show (Literal lit) = showLiteral lit
    show (Unary op expr) = "(" ++ showToken op ++ show expr ++ ")"
    show (Variable name) = showToken name

-- ParseTree representing a list of declarations
data ParseTree = ParseTree [Declaration]

-- Show instance for ParseTree, first line is the number of declarations
instance Show ParseTree where
    show (ParseTree decls) = (show $ length decls) ++ "\n" ++ (unlines $ map show decls)

-- Helper functions
showLiteral :: Literal -> String
showLiteral (STR s) = "\"" ++ s ++ "\""
showLiteral (NUM n) = show n
showLiteral TRUE_LIT = "TRUE_LIT"
showLiteral FALSE_LIT = "FALSE_LIT"
showLiteral NIL_LIT = "NIL_LIT"

showToken :: Token -> String
showToken (TOKEN _ s _ _) = s

showLogicalOp :: Token -> String
showLogicalOp (TOKEN AND _ _ _) = "&&"
showLogicalOp (TOKEN OR _ _ _) = "||"
showLogicalOp token = showToken token
module Interpreter where

import Data.Map
import Tokens
import ParseTreeTypes
import qualified Data.Map as Map

-- Value representation
data Value 
    = VNum Double 
    | VStr String
    | VBool Bool 
    | VNil
    deriving (Show, Eq)

type Env = Map.Map String Value

-- Evaluation state: stack of environments + output buffer
data EvalState = EvalState 
    { 
        environment :: [Env],
        output :: [String]
    }
instance Show EvalState where
    show (EvalState _ out) = ""++ unlines out ++"";

-- Interpret the parse tree
interpret :: ParseTree -> EvalState
interpret (ParseTree decl) = do
    let evalState = EvalState [Map.empty] [] -- Initialize with a single empty environment
    evalDeclarations decl evalState

-- Evaluate a list of declarations
evalDeclarations :: [Declaration] -> EvalState -> EvalState
evalDeclarations [] state = state
evalDeclarations (firstDec:restDecs) state =
    let newState = evalDec state firstDec
    in evalDeclarations restDecs newState 

-- Evaluate a single declaration, updating the state
evalDec :: EvalState -> Declaration -> EvalState
-- Variable declaration
evalDec state (VarDecl token (Just expr)) =
    let str = case token of
            TOKEN IDENTIFIER s _ _ -> s
            _ -> error "Invalid variable name"
        (value, state1) = evalExpr expr state
        (currentEnv:restEnv) = environment state1
        newEnv = Map.insert str value currentEnv
    in state1 {environment = newEnv : restEnv}

evalDec state (VarDecl token Nothing) =
    let str = case token of
            TOKEN IDENTIFIER s _ _ -> s
            _ -> error "Invalid variable name"
        (currentEnv:restEnv) = environment state
        newEnv = Map.insert str VNil currentEnv
    in state {environment = newEnv : restEnv}
evalDec state (Statement stmt) = evalStmt stmt state -- Evaluate a statement
evalDec _ _ = error "Not implemented."

-- Evaluate an expression
evalExpr :: Expr -> EvalState -> (Value, EvalState)
-- Assign
evalExpr (Assign token expr) state =
    let str = case token of
            TOKEN IDENTIFIER s _ _ -> s
            _ -> error "Invalid variable name"
        (value, state1) = evalExpr expr state
        newEnvStack = assignVariable str value (environment state1)
    in (value, state1 {environment = newEnvStack})
-- Logical
evalExpr (Logical left op right) state =
    let (leftVal, state1) = evalExpr left state
        (rightVal, state2) = evalExpr right state1
    in case op of
        TOKEN AND _ _ _ -> (VBool (isTruthy leftVal && isTruthy rightVal), state2)
        TOKEN OR _ _ _ -> (VBool (isTruthy leftVal || isTruthy rightVal), state2)
        _ -> error "Invalid logical operator"
-- Binary
evalExpr (Binary left op right) state =
    let (leftVal, state1) = evalExpr left state
        (rightVal, state2) = evalExpr right state1
    in case op of
        TOKEN OR _ _ _ ->
            if isTruthy leftVal
                then (leftVal, state1)
                else (rightVal, state2)
        TOKEN AND _ _ _ ->
            if isTruthy leftVal
                then (rightVal, state1)
                else (leftVal, state2)
        _ -> 
            case op of
                TOKEN PLUS _ _ _ -> case (leftVal, rightVal) of
                    (VNum l, VNum r) -> (VNum (l + r), state2)
                    (VStr l, VStr r) -> (VStr (l ++ r), state2)
                    _ -> error "Invalid operand types"
                TOKEN MINUS _ _ _-> (VNum (toNum leftVal - toNum rightVal), state2)
                TOKEN STAR _ _ _ -> (VNum (toNum leftVal * toNum rightVal), state2)
                TOKEN SLASH _ _ _ -> (VNum (toNum leftVal / toNum rightVal), state2)
                TOKEN GREATER _ _ _ -> (VBool (toNum leftVal > toNum rightVal), state2)
                TOKEN GREATER_EQUAL _ _ _ -> (VBool (toNum leftVal >= toNum rightVal), state2)
                TOKEN LESS _ _ _ -> (VBool (toNum leftVal < toNum rightVal), state2)
                TOKEN LESS_EQUAL _ _ _ -> (VBool (toNum leftVal <= toNum rightVal), state2)
                TOKEN BANG_EQUAL _ _ _ -> (VBool (leftVal /= rightVal), state2)
                TOKEN EQUAL_EQUAL _ _ _ -> (VBool (leftVal == rightVal), state2)
                TOKEN _ _ _ n -> error ("Invalid binary operator on line: " ++ show n ++ "")
-- Grouping
evalExpr (Grouping expr) state = evalExpr expr state
-- Literal
evalExpr (Literal lit) state =
    case lit of
        NONE -> (VNil, state)
        STR s -> (VStr s, state)
        NUM n -> (VNum (realToFrac n), state)
        TRUE_LIT -> (VBool True, state)
        FALSE_LIT -> (VBool False, state)
        NIL_LIT -> (VNil, state)
        _ -> error "Unknown literal"
-- Unary
evalExpr (Unary op expr) state =
    let (value, state1) = evalExpr expr state
    in case op of
        TOKEN MINUS _ _ _ -> (VNum (- toNum value), state1)
        TOKEN BANG _ _ _ -> (VBool (not (isTruthy value)), state1)
        TOKEN _ _ _ n -> error ("Invalid unary operator on line: " ++ show n ++ "")
-- Variable
evalExpr (Variable token) state =
    let str = case token of
            TOKEN IDENTIFIER str _ _ -> str
            _ -> error "Invalid variable name"
        value = lookupVariable str (environment state)
    in (value, state)

-- Helper function to look up a variable in the stack of environments
lookupVariable :: String -> [Env] -> Value
lookupVariable _ [] = error "Variable not found"
lookupVariable name (env:rest) =
    case Map.lookup name env of
        Just value -> value
        Nothing -> lookupVariable name rest

-- Helper function to assign a variable in the stack of environments
assignVariable :: String -> Value -> [Env] -> [Env]
assignVariable _ _ [] = error "Variable not found"
assignVariable name value (env:rest) =
    if Map.member name env
        then Map.insert name value env : rest
        else env : assignVariable name value rest

-- Evaluate a statement
evalStmt :: Stmt -> EvalState -> EvalState
-- Expression
evalStmt (Expression expr) state =
    let (_, state1) = evalExpr expr state
    in state1
-- If
evalStmt (If cond thenBranch (Just elseBranch)) state =
    let (condVal, state1) = evalExpr cond state
    in if isTruthy condVal
        then evalStmt thenBranch state1
        else evalStmt elseBranch state1
-- If without else
evalStmt (If cond thenBranch Nothing) state =
    let (condVal, state1) = evalExpr cond state
    in if isTruthy condVal
        then evalStmt thenBranch state1
        else state1
-- Print
evalStmt (Print expr) state =
    let (value, state1) = evalExpr expr state
    in state1 {output = output state1 ++ [stringify value]}
-- While
evalStmt (While cond body) state =
    let (condVal, state1) = evalExpr cond state
    in if isTruthy condVal
        then evalStmt (While cond body) (evalStmt body state1)
        else state1
-- Block
evalStmt (Block decls) state = evalBlock decls state
-- Unimplemented
evalStmt _ _ = error "Not yet implemented for this statement type"

-- Evaluate a block of declarations
evalBlock :: [Declaration] -> EvalState -> EvalState
evalBlock decls state =
    let originalEnv = environment state
        -- Create a new scope by starting with an empty environment
        newState = state {environment = Map.empty : environment state}
        -- Evaluate the declarations in the block
        updatedState = evalDeclarations decls newState
    in updatedState {environment = tail (environment updatedState)}

-- Helper functions
toNum :: Value -> Double
toNum (VNum n) = n
toNum _ = error "Not a number"

isTruthy :: Value -> Bool
isTruthy VNil = False
isTruthy (VBool False) = False
isTruthy _ = True

stringify :: Value -> String
stringify VNil = "nil"
stringify (VBool True) = "true"
stringify (VBool False) = "false"
stringify (VNum n) = 
    if n == fromInteger (round n)
        then show (round n)
        else show n
stringify (VStr s) = s
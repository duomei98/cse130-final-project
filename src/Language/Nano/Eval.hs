{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Language.Nano.Eval
  ( execFile, execString, execExpr
  , eval, lookupId, prelude
  , parse
  , env0
  , typeInfer
  , typeCheckExpr
  )
  where

import Control.Exception (throw, catch)
import Language.Nano.Types
import Language.Nano.Parser


--------------------------------------------------------------------------------
execFile :: FilePath -> IO Value
--------------------------------------------------------------------------------
execFile f = (readFile f >>= execString) `catch` exitError

--------------------------------------------------------------------------------
execString :: String -> IO Value
--------------------------------------------------------------------------------
-- execString s = execExpr (parseExpr s) `catch` exitError
execString s = execExpr (parseExpr s)
--------------------------------------------------------------------------------
execExpr :: Expr -> IO Value
--------------------------------------------------------------------------------
execExpr e =
  case eval prelude e of
    Right v -> return v
    Left err -> exitError err

--------------------------------------------------------------------------------
parse :: String -> Expr
parse = parseExpr

exitError :: Error -> IO Value
exitError (Error msg) = return (VErr msg)

--------------------------------------------------------------------------------
-- | `eval env e` evaluates the Nano expression `e` in the environment `env`
--   and throws an `Error` for unbound variables or type errors at runtime.
--------------------------------------------------------------------------------
eval :: Env -> Expr -> Either Error Value
--------------------------------------------------------------------------------
eval env (EInt n)        = return (VInt n)
eval env (EBool b)       = return (VBool b)
eval env ENil            = return VNil
eval env (EVar x)        = return (lookupId x env)
eval env (EBin op e1 e2) = do 
                            v1 <- eval env e1
                            v2 <- eval env e2
                            return (evalOp op v1 v2)
  -- return (evalOp op (eval env e1) (eval env e2))
eval env (EIf p t f) = do
                          cond <- eval env p
                          case cond of 
                            VBool True -> eval env t
                            VBool False -> eval env f
                            _ -> Left (Error "type error: if statement does not evaluate to bool")
  -- | eval env p == VBool True    = eval env t
  -- | eval env p == VBool False   = eval env f
  -- | otherwise                   = throw (Error "type error: if statement does not evaluate to bool")
eval env (ELet x e1 e2)  = case e1 of
                            ELam arg body ->
                              let val = VRec x env arg body
                              in eval ((x, val) : env) e2
                            _ -> do 
                              val <- eval env e1
                              eval ((x, val): env) e2
  -- eval env' e2
--   where 
--     val = case e1 of
--       ELam arg body -> VRec x env arg body
--       _ -> eval env e1
--     env' = (x, val) : env
eval env (ELam x body)   = return (VClos env x body)
eval env (EApp e1 e2)    = do 
                            f <- eval env e1
                            v <- eval env e2
                            evalApp f v
                            where 
                              evalApp (VClos env x body) v = eval ((x, v) : env) body
                              evalApp (VRec f env' x body) v = 
                                let env'' = (x, v) : (f, VRec f env' x body) : env'
                                in eval env'' body
                              evalApp (VPrim f) v = return (f v)
                              evalApp _ _ = Left (Error "type error: Cannot apply non-function value")

  -- evalApp (eval env e1) (eval env e2)
  -- where 
  --   evalApp :: Value -> Value -> Value
  --   evalApp (VClos env x body) v   = eval ((x,v):env) body
  --   evalApp (VRec f env' x body) v = 
  --     let env'' = (f, VRec f env' x body) : (x, v) : env'
  --     in eval env'' body
  --   evalApp (VPrim f) v            = f v 
  -- 
eval env (ECase e branch) = do 
  v <- eval env e
  tryBranches v branch
    where 
      tryBranches _ [] = Left (Error "type error: This does not work. No Matching patterns... :(")
      tryBranches v ((x, xval):rest) = case match x v of 
        Just binding -> eval (binding ++ env) xval
        Nothing -> tryBranches v rest 


match :: Pattern -> Value -> Maybe [(Id, Value)]
match PNil VNil = Just []
match (PVar x) v = Just [(x,v)]
match (PCons x  xs) (VCons v vs) = Just [(x, v), (xs, vs)]
match _ _ = Nothing

--------------------------------------------------------------------------------
evalOp :: Binop -> Value -> Value -> Value
--------------------------------------------------------------------------------
evalOp Eq   (VInt x)         (VInt y)         = VBool (x == y)
evalOp Eq   (VBool x)        (VBool y)        = VBool (x == y)
evalOp Eq   (VCons xh xrest) (VCons yh yrest) = VBool (xh == yh)
evalOp Eq    VNil             VNil            = VBool True
evalOp Eq    _                VNil            = VBool False
evalOp Eq    VNil             _               = VBool False
evalOp Eq    _                _               = throw (Error "type error: Eq")

evalOp Ne   (VInt x)         (VInt y)         = VBool (x /= y)
evalOp Ne   (VBool x)        (VBool y)        = VBool (x /= y)
evalOp Ne   (VCons xh xrest) (VCons yh yrest) = VBool (xh /= yh)
evalOp Ne    VNil             VNil            = VBool False
evalOp Ne    _                VNil            = VBool True
evalOp Ne    VNil             _               = VBool True
evalOp Ne    _                _               = throw (Error "type error: Ne")

evalOp Lt    (VInt x)  (VInt y)  = VBool (x <  y)
evalOp Le    (VInt x)  (VInt y)  = VBool (x <= y)
evalOp And   (VBool x) (VBool y) = VBool (x && y)
evalOp Or    (VBool x) (VBool y) = VBool (x || y)
evalOp Plus  (VInt x)  (VInt y)  = VInt (x + y)
evalOp Minus (VInt x)  (VInt y)  = VInt (x - y)
evalOp Mul   (VInt x)  (VInt y)  = VInt (x * y)
evalOp Cons  x         y         = VCons x y
evalOp _     _         _         = throw (Error "type error: binop")

--------------------------------------------------------------------------------
lookupId :: Id -> Env -> Value
--------------------------------------------------------------------------------
lookupId x [] = throw (Error ("type error: unbound variable: " ++ x))
lookupId x ((y, v): env)
  | x == y    = v
  | otherwise = lookupId x env

--------------------------------------------------------------------------------
prelude :: Env
prelude =
  [ ("head", VPrim vHead),
    ("tail", VPrim vTail)
  ]

vHead :: Value -> Value
vHead (VCons xh _) = xh
vHead  _           = throw (Error "type error: head")

vTail :: Value -> Value
vTail (VCons _ xt) = xt
vTail  _           = throw (Error "type error: tail")

env0 :: Env
env0 =  [ ("z1", VInt 0)
        , ("x" , VInt 1)
        , ("y" , VInt 2)
        , ("z" , VInt 3)
        , ("z1", VInt 4)
        ]

--------------------------------------------------------------------------------
-- Type checking and inference
--------------------------------------------------------------------------------

type TypeEnv = [(Id, Type)]

-- Main type inference function (added)
typeInfer :: TypeEnv -> Expr -> Either String Type
typeInfer env (EInt _) = Right TInt
typeInfer env (EBool _) = Right TBool
typeInfer env ENil = Right (TList TInt)  
typeInfer env (EVar x) =
  case Prelude.lookup x env of
    Just t  -> Right t
    Nothing -> Left ("type error: unbound variable " ++ x)
typeInfer env (EBin op e1 e2) = do
  t1 <- typeInfer env e1
  t2 <- typeInfer env e2
  inferBinOp op t1 t2
typeInfer env (EIf cond t f) = do
  tCond <- typeInfer env cond
  if tCond /= TBool
    then Left "type error: if condition must be boolean"
    else do
      tThen <- typeInfer env t
      tElse <- typeInfer env f
      if tThen == tElse
        then Right tThen
        else Left "type error: branches of if must have same type"
typeInfer env (ELet x e1 e2) = do
  t1 <- typeInfer env e1
  typeInfer ((x,t1):env) e2
typeInfer env (ELam x body) = do
  let tv = TVar "a" -- simplified: no real polymorphism, just a type variable placeholder
  tBody <- typeInfer ((x, tv):env) body
  Right (TFun tv tBody)
typeInfer env (EApp e1 e2) = do
  tFun <- typeInfer env e1
  tArg <- typeInfer env e2
  case tFun of
    TFun tParam tRes
      | tArg == tParam -> Right tRes
      | otherwise -> Left "type error: function argument type mismatch"
    _ -> Left "type error: trying to apply non-function"

-- Helper for binary operators
inferBinOp :: Binop -> Type -> Type -> Either String Type
inferBinOp Eq t1 t2
  | t1 == t2 && elem t1 [TInt, TBool, TList TInt] = Right TBool
  | otherwise = Left "type error: Eq"
inferBinOp Ne t1 t2 = inferBinOp Eq t1 t2
inferBinOp Lt t1 t2
  | t1 == TInt && t2 == TInt = Right TBool
  | otherwise = Left "type error: Lt"
inferBinOp Le t1 t2
  | t1 == TInt && t2 == TInt = Right TBool
  | otherwise = Left "type error: Le"
inferBinOp And t1 t2
  | t1 == TBool && t2 == TBool = Right TBool
  | otherwise = Left "type error: And"
inferBinOp Or t1 t2
  | t1 == TBool && t2 == TBool = Right TBool
  | otherwise = Left "type error: Or"
inferBinOp Plus t1 t2
  | t1 == TInt && t2 == TInt = Right TInt
  | otherwise = Left "type error: Plus"
inferBinOp Minus t1 t2
  | t1 == TInt && t2 == TInt = Right TInt
  | otherwise = Left "type error: Minus"
inferBinOp Mul t1 t2
  | t1 == TInt && t2 == TInt = Right TInt
  | otherwise = Left "type error: Mul"
inferBinOp Cons t1 t2 =
  case t2 of
    TList tElem | t1 == tElem -> Right (TList tElem)
    _ -> Left "type error: Cons"
inferBinOp _ _ _ = Left "type error: unknown binop"

-- Needed helper function
lookup :: Eq a => a -> [(a,b)] -> Maybe b
lookup _ [] = Nothing
lookup x ((y,v):ys)
  | x == y    = Just v
  | otherwise = Prelude.lookup x ys

-- Convenience function to type check an expression from an empty environment
typeCheckExpr :: Expr -> Either String Type
typeCheckExpr = typeInfer []

--------------------------------------------------------------------------------

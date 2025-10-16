{-# LANGUAGE FlexibleContexts #-}

module Language.Nano.TypeCheck
  ( infer  -- entrypoint for `:type`
  ) where

import Control.Monad.Except  (ExceptT, runExceptT, throwError)
import Control.Monad.State   (State, evalState, get, put)
import qualified Data.Map  as Map
import Data.List             (nub)

import Language.Nano.Types   (Expr(..), Value(..))

-- | Hindley–Milner types
data Type
  = TyInt
  | TyBool
  | TyFun Type Type
  | TyVar String
  deriving (Eq, Show)

type TypeEnv = Map.Map String Type
type Subst   = Map.Map String Type
type TI a    = ExceptT String (State Int) a

-- | Run a TI computation, fresh counter = 0
runTI :: TI a -> Either String a
runTI t = evalState (runExceptT t) 0

-- | Generate a fresh type-variable
newTyVar :: TI Type
newTyVar = do
  n <- get
  put (n+1)
  return (TyVar ("a" ++ show n))

-- | Things that support substitutions & free vars
class Types a where
  apply :: Subst -> a -> a
  ftv   :: a -> [String]

instance Types Type where
  apply s (TyVar v)   = Map.findWithDefault (TyVar v) v s
  apply s (TyFun a b) = TyFun (apply s a) (apply s b)
  apply _ t           = t

  ftv (TyVar v)    = [v]
  ftv (TyFun a b)  = ftv a ++ ftv b
  ftv _            = []

instance Types a => Types [a] where
  apply s = map (apply s)
  ftv     = nub . concatMap ftv

-- | Compose two substitutions (s1 ∘ s2)
compose :: Subst -> Subst -> Subst
compose s1 s2 = Map.map (apply s1) s2 `Map.union` s1

-- | Unification
unify :: Type -> Type -> TI Subst
unify (TyFun a b) (TyFun c d) = do
  s1 <- unify a c
  s2 <- unify (apply s1 b) (apply s1 d)
  return (compose s2 s1)
unify (TyVar v) t    = bindVar v t
unify t (TyVar v)    = bindVar v t
unify TyInt TyInt    = return Map.empty
unify TyBool TyBool  = return Map.empty
unify t1 t2          = throwError $ "Cannot unify: " ++ show t1 ++ " vs " ++ show t2

-- | Occurs‐check when binding a type variable
bindVar :: String -> Type -> TI Subst
bindVar v t
  | t == TyVar v    = return Map.empty
  | v `elem` ftv t  = throwError $ "Occurs check: " ++ v ++ " in " ++ show t
  | otherwise       = return (Map.singleton v t)

-- | Apply a substitution to the entire environment
applyEnv :: Subst -> TypeEnv -> TypeEnv
applyEnv s = Map.map (apply s)

-- | Core inference (no built‐in ops beyond literals, vars, lam, app, let, if)
inferExpr :: TypeEnv -> Expr -> TI (Type, Subst)
inferExpr env expr = case expr of
  EInt _       -> return (TyInt, Map.empty)
  EBool _      -> return (TyBool, Map.empty)
  EVar x       -> case Map.lookup x env of
                    Just t  -> return (t, Map.empty)
                    Nothing -> throwError $ "Unbound variable: " ++ x
  ELam x body  -> do
    tv       <- newTyVar
    let env' = Map.insert x tv env
    (tBody,s) <- inferExpr env' body
    return (TyFun (apply s tv) tBody, s)
  EApp f a     -> do
    (tF,s1) <- inferExpr env f
    (tA,s2) <- inferExpr (applyEnv s1 env) a
    tv      <- newTyVar
    s3      <- unify (apply s2 tF) (TyFun tA tv)
    return (apply s3 tv, compose s3 (compose s2 s1))
  ELet x e1 e2 -> do
    (t1,s1) <- inferExpr env e1
    let env' = Map.insert x t1 (applyEnv s1 env)
    (t2,s2) <- inferExpr env' e2
    return (t2, compose s2 s1)
  EIf c t e    -> do
    (tc,s1) <- inferExpr env c
    s2      <- unify tc TyBool
    (tt,s3) <- inferExpr (applyEnv (compose s2 s1) env) t
    (te,s4) <- inferExpr (applyEnv (compose s3 (compose s2 s1)) env) e
    s5      <- unify (apply s4 tt) te
    let s = foldl compose Map.empty [s5,s4,s3,s2,s1]
    return (apply s te, s)
  _            -> throwError "Unsupported expression form"

-- | Map Nano.Value to Type
valToType :: Value -> Type
valToType (VInt _)  = TyInt
valToType (VBool _) = TyBool
valToType _         = error "No type for this value"

-- | Entry point used by your REPL
infer :: [(String, Value)] -> Expr -> Either String Type
infer valEnv expr = runTI $ do
  let env0 = Map.fromList [(n, valToType v) | (n,v) <- valEnv]
  (t,_) <- inferExpr env0 expr
  return t

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import           Control.Monad (foldM)
import           Control.Monad.Trans (liftIO)
import           System.Console.Haskeline
import qualified Control.Exception      as E
import           Data.Char (isSpace)
import           Data.List (isPrefixOf)

import qualified Language.Nano.Types   as Nano
import qualified Language.Nano.Eval    as Nano
import qualified Language.Nano.Parser  as NanoParser

import qualified Language.Nano.TypeCheck as TC

-- | Entry point: start REPL with initial environment (prelude)
main :: IO ()
main = runInputT defaultSettings (repl Nano.prelude)

-- | REPL loop maintaining current environment
typedefault :: IO Nano.Value
typedefault = undefined

repl :: Nano.Env -> InputT IO ()
repl env = do
  minput <- getInputLine "nano> "
  case minput of
    Nothing -> outputStrLn "Goodbye."
    Just input
      | ":" `isPrefixOf` input -> do
          newEnv <- handleCommand env input
          case words input of
            (":quit":_) -> return ()
            _            -> repl newEnv
      | otherwise -> do
          -- Evaluate expression in current environment
          let expr = NanoParser.parseExpr input
          val <- liftIO $ E.catch (evaluateNano env expr) handlerError
          outputStrLn (show val)
          repl env
  where
    handlerError (err :: Nano.Error) = return (Nano.VErr (Nano.errMsg err))

-- | Safely evaluate an expression under IO
evaluateNano :: Nano.Env -> Nano.Expr -> IO Nano.Value
evaluateNano env expr = case Nano.eval env expr of
  Right val -> return val
  Left err  -> error ("Evaluation error: " ++ show err)

-- | Handle REPL commands; returns updated environment
handleCommand :: Nano.Env -> String -> InputT IO Nano.Env
handleCommand env input =
  case words input of
    (":load":fname:_) -> do
      content <- liftIO $ readFile fname
      case parseDefs content of
        Left err -> outputStrLn ("Error: " ++ err) >> return env
        Right defs -> do
          (newEnv, names) <- liftIO $ loadDefs defs env
          outputStrLn ("Ok, loaded definitions: " ++ unwords names)
          return newEnv
    (":type":rest) -> do
      let exprStr = unwords rest
          expr    = NanoParser.parseExpr exprStr
      case TC.infer env expr of
        Left err -> outputStrLn ("Type error: " ++ err)
        Right ty -> outputStrLn (show ty)
      return env   
    (":env":_) -> do
      -- print the current environment bindings
      let names = map fst env
      outputStrLn $ "In-scope names: " ++ unwords names
      return env   
    (":quit":_) -> do
      outputStrLn "Goodbye."
      return env
    _ -> do
      outputStrLn ("Unknown command: " ++ input)
      return env

-- | Parse definitions from file content: "id = expr" separated by commas
parseDefs :: String -> Either String [(String, Nano.Expr)]
parseDefs input = mapM parseDef (splitDefs input)
  where
    parseDef defStr =
      let s = trim defStr
          (lhs, rest) = break (=='=') s
      in case rest of
           ('=':rhs) ->
             let name = trim lhs
                 expr = NanoParser.parseExpr rhs
             in Right (name, expr)
           _ -> Left ("Invalid definition: " ++ s)

-- | Split on top-level commas, ignoring commas inside parentheses or brackets
splitDefs :: String -> [String]
splitDefs s = go s 0 "" []
  where
    go [] _ acc accs = accs ++ [acc]
    go (c:cs) lvl acc accs
      | c == '[' || c == '(' = go cs (lvl + 1) (acc ++ [c]) accs
      | c == ']' || c == ')' = go cs (lvl - 1) (acc ++ [c]) accs
      | c == ',' && lvl == 0 = go cs lvl "" (accs ++ [acc])
      | otherwise            = go cs lvl (acc ++ [c]) accs

-- | Load definitions into environment by evaluating each in order
loadDefs :: [(String, Nano.Expr)] -> Nano.Env
         -> IO (Nano.Env, [String])
loadDefs defs initEnv =
  foldM addDef (initEnv, []) defs
  where
    addDef (eEnv, names) (name, expr) = do
      val <- E.catch (evaluateNano eEnv expr) handlerError
      let newEnv = (name, val) : eEnv
      return (newEnv, names ++ [name])
    handlerError (err :: Nano.Error) = return (Nano.VErr (Nano.errMsg err))

-- | Trim whitespace
trim :: String -> String
trim = f . f
  where f = reverse . dropWhile isSpace
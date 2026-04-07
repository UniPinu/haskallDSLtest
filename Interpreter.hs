module Interpreter where

import AST
import qualified Data.Map.Strict as Map
import System.Directory
  ( listDirectory
  , copyFile
  , renameFile
  , removeFile
  , doesFileExist
  , doesDirectoryExist
  )
import System.FilePath (takeExtension, takeFileName, (</>))
import Data.List       (sort)

-- ── Environment ──────────────────────────────────────────────────────────────

data Mutability = Const | Mutable deriving (Show, Eq)

type Env = Map.Map String (String, Mutability)

emptyEnv :: Env
emptyEnv = Map.empty

-- ── Expression evaluation ────────────────────────────────────────────────────

evalExpr :: Env -> Expr -> Either String String
evalExpr _   (StringLit s) = Right s
evalExpr env (VarRef    v) =
  case Map.lookup v env of
    Just (val, _) -> Right val
    Nothing       -> Left ("[error] undefined variable: " ++ v)

-- Evaluate or die (for IO context)
evalExprIO :: Env -> Expr -> IO String
evalExprIO env expr =
  case evalExpr env expr of
    Right v -> return v
    Left  e -> fail e

-- ── Entry point ──────────────────────────────────────────────────────────────

runProgram :: Program -> IO ()
runProgram stmts = runStatements emptyEnv stmts >> return ()

runStatements :: Env -> [Statement] -> IO Env
runStatements env []     = return env
runStatements env (s:ss) = do
  env' <- runStatement env s
  runStatements env' ss

-- ── Statement dispatch ───────────────────────────────────────────────────────

runStatement :: Env -> Statement -> IO Env
runStatement env (CmdStmt cmd) = do
  runCommand env cmd
  return env

runStatement env (ConstDecl name expr) = do
  val <- evalExprIO env expr
  case Map.lookup name env of
    Just (_, Const) -> fail ("[error] cannot reassign const: " ++ name)
    _               -> do
      putStrLn $ "[const] " ++ name ++ " = \"" ++ val ++ "\""
      return (Map.insert name (val, Const) env)

runStatement env (LetDecl name expr) = do
  val <- evalExprIO env expr
  putStrLn $ "[let] " ++ name ++ " = \"" ++ val ++ "\""
  return (Map.insert name (val, Mutable) env)

runStatement env (IfStmt cond thenBody elseBody) = do
  -- If we are inside a for-loop the "__current_file" var gives context.
  -- Outside a loop, conditions on fields like "ext" have no file to test
  -- against so we fall through to the else branch.
  let result = evalCondition env cond
  if result
    then runStatements env thenBody >> return env
    else runStatements env elseBody >> return env

runStatement env (ForStmt var dirExpr body) = do
  dirPath <- evalExprIO env dirExpr
  isDir   <- doesDirectoryExist dirPath
  if not isDir
    then do putStrLn $ "[for] directory not found: " ++ dirPath
            return env
    else do
      entries <- sort <$> listDirectory dirPath
      let fullPaths = map (dirPath </>) entries
      putStrLn $ "[for] iterating over " ++ show (length entries)
              ++ " entries in " ++ dirPath
      mapM_ (runIteration env var body) fullPaths
      return env

-- Run the body of a for-loop with the loop variable bound
runIteration :: Env -> String -> [Statement] -> FilePath -> IO ()
runIteration env var body filePath = do
  let env' = Map.insert var (filePath, Const) env
      -- Also set __current_file so if-conditions can resolve against it
      env'' = Map.insert "__current_file" (filePath, Const) env'
  runStatements env'' body
  return ()

-- ── Condition evaluation ─────────────────────────────────────────────────────

evalCondition :: Env -> Condition -> Bool
evalCondition env cond =
  case Map.lookup "__current_file" env of
    Just (fp, _) -> matchCond env cond (takeFileName fp)
    Nothing      -> False   -- no file context → condition is false

-- ── Command dispatch ─────────────────────────────────────────────────────────

runCommand :: Env -> Command -> IO ()
runCommand env (ListDir  pathE mcond) = do
  path <- evalExprIO env pathE
  runList env path mcond
runCommand env (CopyFile srcE dstE) = do
  src <- evalExprIO env srcE
  dst <- evalExprIO env dstE
  runCopy src dst
runCommand env (MoveFile srcE dstE) = do
  src <- evalExprIO env srcE
  dst <- evalExprIO env dstE
  runMove src dst
runCommand env (DeleteFile pathE) = do
  path <- evalExprIO env pathE
  runDelete path

-- ── list <path> [where <cond>] ───────────────────────────────────────────────

runList :: Env -> String -> Maybe Condition -> IO ()
runList env path mcond = do
  isDir <- doesDirectoryExist path
  if not isDir
    then putStrLn $ "[list] directory not found: " ++ path
    else do
      entries  <- sort <$> listDirectory path
      let filtered = maybe entries (\c -> filter (matchCond env c) entries) mcond
      let hdr = "[list] " ++ path
             ++ maybe "" (\c -> "  (where " ++ showCond env c ++ ")") mcond
      putStrLn hdr
      if null filtered
        then putStrLn "        (no matching files)"
        else mapM_ (\f -> putStrLn $ "        " ++ f) filtered

-- Apply a where-condition to a filename
matchCond :: Env -> Condition -> FilePath -> Bool
matchCond env (Equals    field valE) f =
  case evalExpr env valE of
    Right val -> resolveField field f == val
    Left  _   -> False
matchCond env (NotEquals field valE) f =
  case evalExpr env valE of
    Right val -> resolveField field f /= val
    Left  _   -> False

-- Map a field name to the relevant part of a filename
resolveField :: String -> FilePath -> String
resolveField "ext"  f = stripDot (takeExtension f)
resolveField "name" f = takeFileName f
resolveField _      _ = ""

stripDot :: String -> String
stripDot ('.':xs) = xs
stripDot xs       = xs

showCond :: Env -> Condition -> String
showCond env (Equals    f valE) =
  f ++ " == \"" ++ either id id (evalExpr env valE) ++ "\""
showCond env (NotEquals f valE) =
  f ++ " != \"" ++ either id id (evalExpr env valE) ++ "\""

-- ── copy <src> to <dst> ─────────────────────────────────────────────────────

runCopy :: String -> String -> IO ()
runCopy src dst = do
  ok <- doesFileExist src
  if not ok
    then putStrLn $ "[copy] source not found: " ++ src
    else do
      copyFile src dst
      putStrLn $ "[copy] " ++ src ++ "\n        -> " ++ dst

-- ── move <src> to <dst> ─────────────────────────────────────────────────────

runMove :: String -> String -> IO ()
runMove src dst = do
  ok <- doesFileExist src
  if not ok
    then putStrLn $ "[move] source not found: " ++ src
    else do
      renameFile src dst
      putStrLn $ "[move] " ++ src ++ "\n        -> " ++ dst

-- ── delete <path> ───────────────────────────────────────────────────────────

runDelete :: String -> IO ()
runDelete path = do
  ok <- doesFileExist path
  if not ok
    then putStrLn $ "[delete] file not found: " ++ path
    else do
      removeFile path
      putStrLn $ "[delete] removed " ++ path

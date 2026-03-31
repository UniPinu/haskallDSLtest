module Interpreter where

import AST
import System.Directory
  ( listDirectory
  , copyFile
  , renameFile
  , removeFile
  , doesFileExist
  , doesDirectoryExist
  )
import System.FilePath (takeExtension, takeFileName)
import Data.List       (sort)

-- ── Entry point ───────────────────────────────────────────────────────────────

runProgram :: Program -> IO ()
runProgram = mapM_ runCommand

-- ── Dispatch ──────────────────────────────────────────────────────────────────

runCommand :: Command -> IO ()
runCommand (ListDir  path mcond) = runList   path mcond
runCommand (CopyFile src  dst)   = runCopy   src  dst
runCommand (MoveFile src  dst)   = runMove   src  dst
runCommand (DeleteFile path)     = runDelete path

-- ── list <path> [where <cond>] ────────────────────────────────────────────────

runList :: Path -> Maybe Condition -> IO ()
runList path mcond = do
  isDir <- doesDirectoryExist path
  if not isDir
    then putStrLn $ "[list] directory not found: " ++ path
    else do
      entries  <- sort <$> listDirectory path
      let filtered = maybe entries (\c -> filter (matchCond c) entries) mcond
      let header   = "[list] " ++ path
                  ++ maybe "" (\c -> "  (where " ++ showCond c ++ ")") mcond
      putStrLn header
      if null filtered
        then putStrLn "        (no matching files)"
        else mapM_ (\f -> putStrLn $ "        " ++ f) filtered

-- Apply a where-condition to a filename
matchCond :: Condition -> FilePath -> Bool
matchCond (Equals    field val) f = resolveField field f == val
matchCond (NotEquals field val) f = resolveField field f /= val

-- Map a field name to the relevant part of a filename
resolveField :: String -> FilePath -> String
resolveField "ext"  f = stripDot (takeExtension  f)
resolveField "name" f = takeFileName f
resolveField _      _ = ""           -- unknown field never matches

stripDot :: String -> String
stripDot ('.':xs) = xs
stripDot xs       = xs

showCond :: Condition -> String
showCond (Equals    f v) = f ++ " == \"" ++ v ++ "\""
showCond (NotEquals f v) = f ++ " != \"" ++ v ++ "\""

-- ── copy <src> to <dst> ───────────────────────────────────────────────────────

runCopy :: Path -> Path -> IO ()
runCopy src dst = do
  ok <- doesFileExist src
  if not ok
    then putStrLn $ "[copy] source not found: " ++ src
    else do
      copyFile src dst
      putStrLn $ "[copy] " ++ src ++ "\n        -> " ++ dst

-- ── move <src> to <dst> ───────────────────────────────────────────────────────

runMove :: Path -> Path -> IO ()
runMove src dst = do
  ok <- doesFileExist src
  if not ok
    then putStrLn $ "[move] source not found: " ++ src
    else do
      renameFile src dst
      putStrLn $ "[move] " ++ src ++ "\n        -> " ++ dst

-- ── delete <path> ─────────────────────────────────────────────────────────────

runDelete :: Path -> IO ()
runDelete path = do
  ok <- doesFileExist path
  if not ok
    then putStrLn $ "[delete] file not found: " ++ path
    else do
      removeFile path
      putStrLn $ "[delete] removed " ++ path

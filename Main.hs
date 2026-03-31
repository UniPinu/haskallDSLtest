module Main where

import Lexer        (tokenise)
import Parser       (parseProgram)
import AST          (Program)
import Interpreter  (runProgram)
import System.Environment (getArgs)
import System.Exit        (exitFailure)

compile :: String -> Either String Program
compile src = tokenise src >>= parseProgram

main :: IO ()
main = do
  args <- getArgs
  src  <- case args of
    ["--stdin"] -> getContents
    [file]      -> readFile file
    []          -> return $ unlines
            [ "list \"/home/user/docs\""
            , "copy \"/src/file.txt\" to \"/dst/file.txt\""
            , "move \"/tmp/old.log\" to \"/archive/old.log\""
            , "delete \"/tmp/junk.txt\""
            , "list \"/home/user\" where ext == \"hs\""
            ]
    _ -> do
           putStrLn "Usage: file-mgmt-parser [<script.dsl> | --stdin]"
           exitFailure
  case compile src of
    Left  e    -> do putStrLn ("Parse error: " ++ e)
                     exitFailure
    Right prog -> runProgram prog

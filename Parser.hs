module Parser where

import AST
import Lexer

type ParseResult a = Either String (a, [Token])

-- Entry point: parse a full program (list of commands)
parseProgram :: [Token] -> Either String Program
parseProgram [] = Right []
parseProgram tokens = do
  (cmd,  rest)  <- parseCommand tokens
  cmds          <- parseProgram rest
  return (cmd : cmds)

-- Dispatch on the first keyword token
parseCommand :: [Token] -> ParseResult Command
parseCommand (TKeyword "list"   : rest) = parseList    rest
parseCommand (TKeyword "copy"   : rest) = parseCopy    rest
parseCommand (TKeyword "move"   : rest) = parseMoveCmd rest
parseCommand (TKeyword "delete" : rest) = parseDelete  rest
parseCommand (tok : _) = Left ("Unknown command starting with: " ++ show tok)
parseCommand []        = Left "Unexpected end of input while parsing command"

-- list <path> [where <cond>]
parseList :: [Token] -> ParseResult Command
parseList tokens = do
  (path, rest) <- parsePath tokens
  case rest of
    (TKeyword "where" : rest') -> do
      (cond, rest'') <- parseCondition rest'
      return (ListDir path (Just cond), rest'')
    _ ->
      return (ListDir path Nothing, rest)

-- copy <src> to <dst>
parseCopy :: [Token] -> ParseResult Command
parseCopy tokens = do
  (src, rest)   <- parsePath tokens
  rest'         <- expect (TKeyword "to") rest
  (dst, rest'') <- parsePath rest'
  return (CopyFile src dst, rest'')

-- move <src> to <dst>
parseMoveCmd :: [Token] -> ParseResult Command
parseMoveCmd tokens = do
  (src, rest)   <- parsePath tokens
  rest'         <- expect (TKeyword "to") rest
  (dst, rest'') <- parsePath rest'
  return (MoveFile src dst, rest'')

-- delete <path>
parseDelete :: [Token] -> ParseResult Command
parseDelete tokens = do
  (path, rest) <- parsePath tokens
  return (DeleteFile path, rest)

-- A path is a quoted string
parsePath :: [Token] -> ParseResult Path
parsePath (TString s : rest) = Right (s, rest)
parsePath (tok : _)  = Left ("Expected a quoted path, got: " ++ show tok)
parsePath []         = Left "Expected a quoted path, got end of input"

-- <ident> == <value>  or  <ident> != <value>
parseCondition :: [Token] -> ParseResult Condition
parseCondition (TIdent field : TEq  : TString val : rest) =
  Right (Equals field val, rest)
parseCondition (TIdent field : TNeq : TString val : rest) =
  Right (NotEquals field val, rest)
parseCondition toks =
  Left ("Expected condition (field == \"val\"), got: " ++ show (take 3 toks))

-- Consume an exact token or fail
expect :: Token -> [Token] -> Either String [Token]
expect expected (tok : rest)
  | tok == expected = Right rest
  | otherwise       = Left ("Expected " ++ show expected ++ " but got " ++ show tok)
expect expected [] =
  Left ("Expected " ++ show expected ++ " but got end of input")

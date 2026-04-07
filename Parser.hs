module Parser where

import AST
import Lexer

type ParseResult a = Either String (a, [Token])

-- ── Program (list of statements) ─────────────────────────────────────────────

parseProgram :: [Token] -> Either String Program
parseProgram [] = Right []
parseProgram tokens = do
  (stmt, rest) <- parseStatement tokens
  stmts        <- parseProgram rest
  return (stmt : stmts)

-- ── Statement dispatch ───────────────────────────────────────────────────────

parseStatement :: [Token] -> ParseResult Statement
parseStatement (TKeyword "const"  : rest) = parseConst   rest
parseStatement (TKeyword "let"    : rest) = parseLet     rest
parseStatement (TKeyword "if"     : rest) = parseIf      rest
parseStatement (TKeyword "for"    : rest) = parseFor     rest
parseStatement (TKeyword "list"   : rest) = wrapCmd $ parseList    rest
parseStatement (TKeyword "copy"   : rest) = wrapCmd $ parseCopy    rest
parseStatement (TKeyword "move"   : rest) = wrapCmd $ parseMoveCmd rest
parseStatement (TKeyword "delete" : rest) = wrapCmd $ parseDelete  rest
parseStatement (tok : _) = Left ("Unknown statement starting with: " ++ show tok)
parseStatement []        = Left "Unexpected end of input while parsing statement"

-- Wrap a Command parse result into a CmdStmt
wrapCmd :: ParseResult Command -> ParseResult Statement
wrapCmd = fmap (\(cmd, rest) -> (CmdStmt cmd, rest))

-- ── const <ident> = <expr> ───────────────────────────────────────────────────

parseConst :: [Token] -> ParseResult Statement
parseConst (TIdent name : rest) = do
  rest'        <- expect TAssign rest
  (val, rest'') <- parseExpr rest'
  return (ConstDecl name val, rest'')
parseConst (tok : _) = Left ("Expected identifier after 'const', got: " ++ show tok)
parseConst []        = Left "Expected identifier after 'const', got end of input"

-- ── let <ident> = <expr> ─────────────────────────────────────────────────────

parseLet :: [Token] -> ParseResult Statement
parseLet (TIdent name : rest) = do
  rest'         <- expect TAssign rest
  (val, rest'') <- parseExpr rest'
  return (LetDecl name val, rest'')
parseLet (tok : _) = Left ("Expected identifier after 'let', got: " ++ show tok)
parseLet []        = Left "Expected identifier after 'let', got end of input"

-- ── if (<cond>) { <stmts> } [else { <stmts> }] ──────────────────────────────

parseIf :: [Token] -> ParseResult Statement
parseIf tokens = do
  rest              <- expect TLParen tokens
  (cond, rest')     <- parseCondition rest
  rest''            <- expect TRParen rest'
  (thenBody, rest3) <- parseBlock rest''
  case rest3 of
    (TKeyword "else" : rest4) -> do
      (elseBody, rest5) <- parseBlock rest4
      return (IfStmt cond thenBody elseBody, rest5)
    _ ->
      return (IfStmt cond thenBody [], rest3)

-- ── for <ident> in <expr> { <stmts> } ───────────────────────────────────────

parseFor :: [Token] -> ParseResult Statement
parseFor (TIdent var : rest) = do
  rest'          <- expect (TKeyword "in") rest
  (dir, rest'')  <- parseExpr rest'
  (body, rest3)  <- parseBlock rest''
  return (ForStmt var dir body, rest3)
parseFor (tok : _) = Left ("Expected identifier after 'for', got: " ++ show tok)
parseFor []        = Left "Expected identifier after 'for', got end of input"

-- ── { <stmts> } ─────────────────────────────────────────────────────────────

parseBlock :: [Token] -> ParseResult [Statement]
parseBlock tokens = do
  rest <- expect TLBrace tokens
  parseBlockBody rest

parseBlockBody :: [Token] -> ParseResult [Statement]
parseBlockBody (TRBrace : rest) = Right ([], rest)
parseBlockBody [] = Left "Unexpected end of input; expected '}'"
parseBlockBody tokens = do
  (stmt, rest)  <- parseStatement tokens
  (stmts, rest') <- parseBlockBody rest
  return (stmt : stmts, rest')

-- ── Commands (file operations) ───────────────────────────────────────────────

parseCommand :: [Token] -> ParseResult Command
parseCommand (TKeyword "list"   : rest) = parseList    rest
parseCommand (TKeyword "copy"   : rest) = parseCopy    rest
parseCommand (TKeyword "move"   : rest) = parseMoveCmd rest
parseCommand (TKeyword "delete" : rest) = parseDelete  rest
parseCommand (tok : _) = Left ("Unknown command starting with: " ++ show tok)
parseCommand []        = Left "Unexpected end of input while parsing command"

-- list <expr> [where <cond>]
parseList :: [Token] -> ParseResult Command
parseList tokens = do
  (path, rest) <- parseExpr tokens
  case rest of
    (TKeyword "where" : rest') -> do
      (cond, rest'') <- parseCondition rest'
      return (ListDir path (Just cond), rest'')
    _ ->
      return (ListDir path Nothing, rest)

-- copy <expr> to <expr>
parseCopy :: [Token] -> ParseResult Command
parseCopy tokens = do
  (src, rest)   <- parseExpr tokens
  rest'         <- expect (TKeyword "to") rest
  (dst, rest'') <- parseExpr rest'
  return (CopyFile src dst, rest'')

-- move <expr> to <expr>
parseMoveCmd :: [Token] -> ParseResult Command
parseMoveCmd tokens = do
  (src, rest)   <- parseExpr tokens
  rest'         <- expect (TKeyword "to") rest
  (dst, rest'') <- parseExpr rest'
  return (MoveFile src dst, rest'')

-- delete <expr>
parseDelete :: [Token] -> ParseResult Command
parseDelete tokens = do
  (path, rest) <- parseExpr tokens
  return (DeleteFile path, rest)

-- ── Expressions: string literal or variable reference ────────────────────────

parseExpr :: [Token] -> ParseResult Expr
parseExpr (TString s : rest) = Right (StringLit s, rest)
parseExpr (TIdent  s : rest) = Right (VarRef s,    rest)
parseExpr (tok : _)  = Left ("Expected string or variable, got: " ++ show tok)
parseExpr []         = Left "Expected string or variable, got end of input"

-- ── Conditions: field == <expr>  |  field != <expr> ──────────────────────────

parseCondition :: [Token] -> ParseResult Condition
parseCondition (TIdent field : TEq  : rest) = do
  (val, rest') <- parseExpr rest
  return (Equals field val, rest')
parseCondition (TIdent field : TNeq : rest) = do
  (val, rest') <- parseExpr rest
  return (NotEquals field val, rest')
parseCondition toks =
  Left ("Expected condition (field == <expr>), got: " ++ show (take 3 toks))

-- ── Helpers ──────────────────────────────────────────────────────────────────

expect :: Token -> [Token] -> Either String [Token]
expect expected (tok : rest)
  | tok == expected = Right rest
  | otherwise       = Left ("Expected " ++ show expected ++ " but got " ++ show tok)
expect expected [] =
  Left ("Expected " ++ show expected ++ " but got end of input")

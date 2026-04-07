module Lexer where

data Token
  = TKeyword String    -- list, copy, move, delete, to, where,
                       -- const, let, if, else, for, in
  | TIdent   String    -- an unquoted word: ext, name, myVar
  | TString  String    -- a quoted string: "hs", "/some/path"
  | TEq                -- ==
  | TNeq               -- !=
  | TAssign            -- =
  | TLBrace            -- {
  | TRBrace            -- }
  | TLParen            -- (
  | TRParen            -- )
  deriving (Show, Eq)

-- Tokenise a full source string into a list of tokens
tokenise :: String -> Either String [Token]
tokenise [] = Right []
tokenise input@(c:cs)
  | c == ' ' || c == '\n' || c == '\r' || c == '\t' = tokenise cs
  | c == '"'  = lexQuoted cs
  | isAlpha c = lexWord input
  | c == '='  = case cs of
      ('=':rest) -> fmap (TEq :) (tokenise rest)
      _          -> fmap (TAssign :) (tokenise cs)
  | c == '!'  = case cs of
      ('=':rest) -> fmap (TNeq :) (tokenise rest)
      _          -> Left "Expected '!='"
  | c == '{'  = fmap (TLBrace :) (tokenise cs)
  | c == '}'  = fmap (TRBrace :) (tokenise cs)
  | c == '('  = fmap (TLParen :) (tokenise cs)
  | c == ')'  = fmap (TRParen :) (tokenise cs)
  | otherwise = Left ("Unexpected character: " ++ [c])
  where
    -- Read a double-quoted string
    lexQuoted s =
      let (content, rest) = span (/= '"') s
      in case rest of
           ('"':more) -> fmap (TString content :) (tokenise more)
           _          -> Left "Unterminated string literal"

    lexWord s =
      let (word, rest) = span isAlphaNum s
          tok = case word of
                  "list"   -> TKeyword "list"
                  "copy"   -> TKeyword "copy"
                  "move"   -> TKeyword "move"
                  "delete" -> TKeyword "delete"
                  "to"     -> TKeyword "to"
                  "where"  -> TKeyword "where"
                  "const"  -> TKeyword "const"
                  "let"    -> TKeyword "let"
                  "if"     -> TKeyword "if"
                  "else"   -> TKeyword "else"
                  "for"    -> TKeyword "for"
                  "in"     -> TKeyword "in"
                  other    -> TIdent other
      in fmap (tok :) (tokenise rest)

isAlpha :: Char -> Bool
isAlpha c = c `elem` ['a'..'z'] ++ ['A'..'Z'] ++ ['_']

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || c `elem` ['0'..'9']

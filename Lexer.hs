module Lexer where

data Token
  = TKeyword String    -- list, copy, move, delete, to, where
  | TPath String       -- a quoted path: "/some/path"
  | TIdent String      -- an unquoted word: ext, name
  | TEq                -- ==
  | TNeq               -- !=
  | TString String     -- a quoted string value: "hs"
  deriving (Show, Eq)

-- Tokenise a full source string into a list of tokens
tokenise :: String -> Either String [Token]
tokenise [] = Right []
tokenise input@(c:cs)
  | c == ' ' || c == '\n' || c == '\r' = tokenise cs
  | c == '"'  = lexQuoted cs
  | isAlpha c = lexWord input
  | c == '='  = case cs of
      ('=':rest) -> fmap (TEq :) (tokenise rest)
      _          -> Left "Expected '==' but got single '='"
  | c == '!'  = case cs of
      ('=':rest) -> fmap (TNeq :) (tokenise rest)
      _          -> Left "Expected '!='"
  | otherwise = Left ("Unexpected character: " ++ [c])
  where
    -- Read a double-quoted string; decide if it's a path or a plain value later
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
                  other    -> TIdent other
      in fmap (tok :) (tokenise rest)

isAlpha :: Char -> Bool
isAlpha c = c `elem` ['a'..'z'] ++ ['A'..'Z'] ++ ['_']

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || c `elem` ['0'..'9']

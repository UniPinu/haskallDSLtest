module AST where

-- A path is just a String for simplicity
type Path = String

-- A condition filters results by field and value
data Condition
  = Equals String String    -- field == value  (e.g. ext == "hs")
  | NotEquals String String -- field != value
  deriving (Show, Eq)

-- Top-level commands
data Command
  = ListDir Path (Maybe Condition)  -- list <path> [where <cond>]
  | CopyFile Path Path              -- copy <src> to <dst>
  | MoveFile Path Path              -- move <src> to <dst>
  | DeleteFile Path                 -- delete <path>
  deriving (Show, Eq)

-- A program is a sequence of commands
type Program = [Command]

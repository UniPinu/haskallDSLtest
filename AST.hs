module AST where

-- ── Expressions ───────────────────────────────────────────────────────────────
-- An Expr appears wherever a path or string value was previously hard-coded.

data Expr
  = StringLit String        -- "some/path"  or  "hs"
  | VarRef    String        -- backupDir, file, …
  deriving (Show, Eq)

-- ── Conditions ────────────────────────────────────────────────────────────────

data Condition
  = Equals    String Expr   -- field == <expr>   (e.g. ext == "hs")
  | NotEquals String Expr   -- field != <expr>
  deriving (Show, Eq)

-- ── Commands (file operations) ────────────────────────────────────────────────

data Command
  = ListDir    Expr (Maybe Condition)  -- list <expr> [where <cond>]
  | CopyFile   Expr Expr               -- copy <expr> to <expr>
  | MoveFile   Expr Expr               -- move <expr> to <expr>
  | DeleteFile Expr                    -- delete <expr>
  deriving (Show, Eq)

-- ── Statements (the new top-level unit) ───────────────────────────────────────

data Statement
  = CmdStmt   Command                          -- any file command
  | ConstDecl String Expr                       -- const x = <expr>
  | LetDecl   String Expr                       -- let   x = <expr>
  | IfStmt    Condition [Statement] [Statement] -- if (<cond>) { … } [else { … }]
  | ForStmt   String Expr [Statement]           -- for <var> in <expr> { … }
  deriving (Show, Eq)

-- ── Program ───────────────────────────────────────────────────────────────────

type Program = [Statement]

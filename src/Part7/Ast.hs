{-# LANGUAGE DuplicateRecordFields #-}

module Part7.Ast where

data Type
  = IntType
  | StringType
  | BoolType
  | VoidType
  | FunctionType [Type]
  deriving (Show, Eq)

data BinOp
  = Add
  | Sub
  | Mul
  | Div
  | Mod
  | Less
  | Grtr
  | Eq
  | Neq
  | Or
  | And
  deriving (Show, Eq)

data UnarOp
  = Minus
  | Not
  deriving (Show, Eq)

data LitVal
  = LitStr String
  | LitInt Int
  | LitBool Bool
  deriving (Show, Eq)

data FuncCall = FuncCall
  { func :: Exp,
    args :: [Exp]
  }
  deriving (Show, Eq)

data Exp
  = BinOpExp BinOp Exp Exp
  | UnarOpExp UnarOp Exp
  | LitExp LitVal
  | IdExp String
  | SubscriptExp Exp Exp
  | CallExp FuncCall
  deriving (Show, Eq)

type Block = [Statement]

data Statement
  = BlockStmt Block
  | AssignStmt
      { assign_type :: Maybe Type,
        assign_id :: String,
        assign_exp :: Maybe Exp
      }
  | IfStmt
      { condition :: Exp,
        then_block :: Block,
        else_block :: Maybe Block
      }
  | WhileStmt
      { condition :: Exp,
        while_block :: Block
      }
  | ReturnStmt (Maybe Exp)
  | SubscriptAssignStmt
      { pointer :: Exp,
        index :: Exp,
        value :: Exp
      }
  | CallStmt FuncCall
  deriving (Show, Eq)

data Param = Param
  { param_type :: Type,
    identifier :: String
  }
  deriving (Show, Eq)

data Decl = Decl
  { res_type :: Type,
    identifier :: String,
    params :: [Param]
  }
  deriving (Show, Eq)

data Func = Func
  { decl :: Decl,
    block :: Maybe Block
  }
  deriving (Show, Eq)

newtype Program = Program
  { funcs :: [Func]
  }
  deriving (Show, Eq)

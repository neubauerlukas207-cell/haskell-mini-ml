-- | Abstraktní syntaxe jazyka Mini-ML.
--
-- Každý uzel výrazu nese pozici ve zdrojovém textu ('Loc'), aby typové
-- i běhové chyby mohly ukázat přesné místo.
module MiniML.Syntax
  ( Name
  , Loc (..)
  , noLoc
  , Lit (..)
  , BinOp (..)
  , opSymbol
  , Pattern (..)
  , Alt (..)
  , Expr (..)
  , TopItem (..)
  , Program
  , exprLoc
  , stripLoc
  ) where

type Name = String

-- | Pozice ve zdrojovém souboru (řádek a sloupec od 1).
data Loc = Loc
  { locFile :: FilePath
  , locLine :: !Int
  , locCol :: !Int
  }
  deriving (Eq, Ord, Show)

-- | Pozice pro uzly, které nevznikly parsováním (testy, generátory).
noLoc :: Loc
noLoc = Loc "" 0 0

data Lit
  = LInt Integer
  | LBool Bool
  deriving (Eq, Show)

data BinOp
  = Add
  | Sub
  | Mul
  | Div
  | Mod
  | Equal
  | NotEqual
  | Less
  | LessEq
  | Greater
  | GreaterEq
  | And
  | Or
  | Cons
  | Append
  deriving (Eq, Show, Enum, Bounded)

opSymbol :: BinOp -> String
opSymbol op = case op of
  Add -> "+"
  Sub -> "-"
  Mul -> "*"
  Div -> "/"
  Mod -> "mod"
  Equal -> "=="
  NotEqual -> "<>"
  Less -> "<"
  LessEq -> "<="
  Greater -> ">"
  GreaterEq -> ">="
  And -> "&&"
  Or -> "||"
  Cons -> "::"
  Append -> "@"

data Pattern
  = PWild
  | PVar Name
  | PLit Lit
  | PNil
  | PCons Pattern Pattern
  | PPair Pattern Pattern
  deriving (Eq, Show)

-- | Jedna větev @match@: vzor a tělo.
data Alt = Alt Loc Pattern Expr
  deriving (Eq, Show)

data Expr
  = EVar Loc Name
  | ELit Loc Lit
  | ELam Loc Name Expr
  | EApp Loc Expr Expr
  | ELet Loc Name Expr Expr
  | ELetRec Loc Name Expr Expr
  | EIf Loc Expr Expr Expr
  | EBinOp Loc BinOp Expr Expr
  | ENil Loc
  | EPair Loc Expr Expr
  | EMatch Loc Expr [Alt]
  deriving (Eq, Show)

-- | Položka programu na nejvyšší úrovni.
data TopItem
  = TopLet Loc Name Expr
  | TopLetRec Loc Name Expr
  | TopExpr Expr
  deriving (Eq, Show)

type Program = [TopItem]

exprLoc :: Expr -> Loc
exprLoc expr = case expr of
  EVar l _ -> l
  ELit l _ -> l
  ELam l _ _ -> l
  EApp l _ _ -> l
  ELet l _ _ _ -> l
  ELetRec l _ _ _ -> l
  EIf l _ _ _ -> l
  EBinOp l _ _ _ -> l
  ENil l -> l
  EPair l _ _ -> l
  EMatch l _ _ -> l

-- | Odstraní pozice, aby šlo porovnávat stromy nezávisle na formátování.
stripLoc :: Expr -> Expr
stripLoc expr = case expr of
  EVar _ x -> EVar noLoc x
  ELit _ lit -> ELit noLoc lit
  ELam _ x body -> ELam noLoc x (stripLoc body)
  EApp _ f a -> EApp noLoc (stripLoc f) (stripLoc a)
  ELet _ x rhs body -> ELet noLoc x (stripLoc rhs) (stripLoc body)
  ELetRec _ x rhs body -> ELetRec noLoc x (stripLoc rhs) (stripLoc body)
  EIf _ c t f -> EIf noLoc (stripLoc c) (stripLoc t) (stripLoc f)
  EBinOp _ op a b -> EBinOp noLoc op (stripLoc a) (stripLoc b)
  ENil _ -> ENil noLoc
  EPair _ a b -> EPair noLoc (stripLoc a) (stripLoc b)
  EMatch _ scrut alts -> EMatch noLoc (stripLoc scrut) [Alt noLoc p (stripLoc b) | Alt _ p b <- alts]

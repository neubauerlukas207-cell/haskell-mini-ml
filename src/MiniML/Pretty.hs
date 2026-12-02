-- | Výpis výrazů zpět do zdrojové podoby.
--
-- Závorky se přidávají jen tam, kde jsou potřeba; platí, že
-- @parseExpr (prettyExpr e)@ vrátí stejný strom (ověřuje QuickCheck).
module MiniML.Pretty
  ( prettyExpr
  , prettyPattern
  ) where

import Data.List (intercalate)

import MiniML.Syntax

data Assoc = AssocLeft | AssocRight | AssocNone

-- | Úroveň priority a asociativita binárního operátoru (shodné s parserem).
opInfo :: BinOp -> (Int, Assoc)
opInfo op = case op of
  Or -> (1, AssocRight)
  And -> (2, AssocRight)
  Equal -> (3, AssocNone)
  NotEqual -> (3, AssocNone)
  Less -> (3, AssocNone)
  LessEq -> (3, AssocNone)
  Greater -> (3, AssocNone)
  GreaterEq -> (3, AssocNone)
  Cons -> (4, AssocRight)
  Append -> (4, AssocRight)
  Add -> (5, AssocLeft)
  Sub -> (5, AssocLeft)
  Mul -> (6, AssocLeft)
  Div -> (6, AssocLeft)
  Mod -> (6, AssocLeft)

appLevel :: Int
appLevel = 8

prettyExpr :: Expr -> String
prettyExpr = go 0
  where
    -- Úroveň 0 dovoluje "otevřené" konstrukce (let, fun, if, match),
    -- které by jinde pohltily zbytek výrazu.
    go :: Int -> Expr -> String
    go p e = case e of
      EVar _ x -> x
      ELit _ lit -> prettyLit lit
      ENil _ -> "[]"
      EPair _ a b -> "(" ++ go 0 a ++ ", " ++ go 0 b ++ ")"
      EBinOp _ op a b -> case listItems e of
        Just items -> "[" ++ intercalate "; " (map (go 0) items) ++ "]"
        Nothing ->
          let (lvl, assoc) = opInfo op
              (lp, rp) = case assoc of
                AssocLeft -> (lvl, lvl + 1)
                AssocRight -> (lvl + 1, lvl)
                AssocNone -> (lvl + 1, lvl + 1)
           in parensIf (p > lvl) (go lp a ++ " " ++ opSymbol op ++ " " ++ go rp b)
      EApp _ f a -> parensIf (p > appLevel) (go appLevel f ++ " " ++ go (appLevel + 1) a)
      ELam _ x body -> parensIf (p > 0) ("fun " ++ x ++ " -> " ++ go 0 body)
      ELet _ x rhs body -> parensIf (p > 0) ("let " ++ x ++ " = " ++ go 0 rhs ++ " in " ++ go 0 body)
      ELetRec _ x rhs body ->
        parensIf (p > 0) ("let rec " ++ x ++ " = " ++ go 0 rhs ++ " in " ++ go 0 body)
      EIf _ c t f -> parensIf (p > 0) ("if " ++ go 0 c ++ " then " ++ go 0 t ++ " else " ++ go 0 f)
      EMatch _ scrut alts -> parensIf (p > 0) ("match " ++ go 1 scrut ++ " with " ++ unwords (arms alts))

    -- Tělo jiné než poslední větve se musí uzávorkovat, jinak by
    -- vnořený match "ukradl" následující větve.
    arms alts = case reverse alts of
      [] -> []
      lastAlt : others -> map (arm 1) (reverse others) ++ [arm 0 lastAlt]

    arm lvl (Alt _ pat body) = "| " ++ prettyPattern pat ++ " -> " ++ go lvl body

listItems :: Expr -> Maybe [Expr]
listItems e = case e of
  ENil _ -> Just []
  EBinOp _ Cons h t -> (h :) <$> listItems t
  _ -> Nothing

prettyLit :: Lit -> String
prettyLit (LInt n)
  | n < 0 = "(" ++ show n ++ ")"
  | otherwise = show n
prettyLit (LBool b) = if b then "true" else "false"

prettyPattern :: Pattern -> String
prettyPattern = goP False
  where
    -- nested = vzor stojí vlevo od ::, takže cons musí mít závorky
    goP nested pat = case pat of
      PWild -> "_"
      PVar x -> x
      PLit (LInt n) -> show n
      PLit (LBool b) -> if b then "true" else "false"
      PNil -> "[]"
      PPair a b -> "(" ++ goP False a ++ ", " ++ goP False b ++ ")"
      PCons h t -> case patItems pat of
        Just items -> "[" ++ intercalate "; " (map (goP False) items) ++ "]"
        Nothing -> parensIf nested (goP True h ++ " :: " ++ goP False t)

patItems :: Pattern -> Maybe [Pattern]
patItems pat = case pat of
  PNil -> Just []
  PCons h t -> (h :) <$> patItems t
  _ -> Nothing

parensIf :: Bool -> String -> String
parensIf True s = "(" ++ s ++ ")"
parensIf False s = s

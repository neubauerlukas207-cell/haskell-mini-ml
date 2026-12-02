-- | Vyhodnocovač (call-by-value) nad prostředím s uzávěry.
module MiniML.Eval
  ( Value (..)
  , Env
  , RuntimeError (..)
  , eval
  , evalTop
  , isStuck
  , prettyValue
  , runtimeErrorLoc
  , runtimeErrorMessage
  ) where

import Control.Monad (zipWithM)
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as Map

import MiniML.Syntax

data Value
  = VInt !Integer
  | VBool !Bool
  | VList [Value]
  | VPair Value Value
  | VClosure Env Name Expr

type Env = Map Name Value

data RuntimeError
  = -- | Žádná větev @match@ nesedí; nese vypsanou hodnotu.
    MatchFailure Loc String
  | DivisionByZero Loc
  | CompareFunctions Loc
  | -- | Vyhodnocení se zaseklo (např. aplikace čísla). U dobře typovaného
    -- programu nesmí nastat – hlídají to property testy.
    Stuck Loc String
  deriving (Eq, Show)

isStuck :: RuntimeError -> Bool
isStuck (Stuck _ _) = True
isStuck _ = False

runtimeErrorLoc :: RuntimeError -> Loc
runtimeErrorLoc err = case err of
  MatchFailure l _ -> l
  DivisionByZero l -> l
  CompareFunctions l -> l
  Stuck l _ -> l

runtimeErrorMessage :: RuntimeError -> String
runtimeErrorMessage err = case err of
  MatchFailure _ v -> "no pattern matches the value " ++ v
  DivisionByZero _ -> "division by zero"
  CompareFunctions _ -> "functional values cannot be compared"
  Stuck _ msg -> "evaluation got stuck (this is a bug): " ++ msg

prettyValue :: Value -> String
prettyValue v = case v of
  VInt n -> show n
  VBool b -> if b then "true" else "false"
  VList xs -> "[" ++ intercalate "; " (map prettyValue xs) ++ "]"
  VPair a b -> "(" ++ prettyValue a ++ ", " ++ prettyValue b ++ ")"
  VClosure {} -> "<fun>"

stuck :: Loc -> String -> Either RuntimeError a
stuck l msg = Left (Stuck l msg)

eval :: Env -> Expr -> Either RuntimeError Value
eval env expr = case expr of
  EVar l x -> maybe (stuck l ("unbound variable " ++ x)) Right (Map.lookup x env)
  ELit _ (LInt n) -> Right (VInt n)
  ELit _ (LBool b) -> Right (VBool b)
  ENil _ -> Right (VList [])
  ELam _ x body -> Right (VClosure env x body)
  EApp l f a -> do
    fv <- eval env f
    av <- eval env a -- argument se vyhodnotí před voláním (call-by-value)
    applyValue l fv av
  ELet _ x rhs body -> do
    v <- eval env rhs
    eval (Map.insert x v env) body
  ELetRec l f rhs body -> do
    env' <- bindRec l env f rhs
    eval env' body
  EIf l c t e -> do
    cv <- eval env c
    case cv of
      VBool True -> eval env t
      VBool False -> eval env e
      _ -> stuck l "if condition is not a boolean"
  EBinOp l op a b
    | op == And || op == Or -> logic env l op a b
    | otherwise -> do
        av <- eval env a
        bv <- eval env b
        binary l op av bv
  EPair _ a b -> VPair <$> eval env a <*> eval env b
  EMatch l scrut alts -> do
    v <- eval env scrut
    matchAlts l env v alts

applyValue :: Loc -> Value -> Value -> Either RuntimeError Value
applyValue _ (VClosure cenv x body) v = eval (Map.insert x v cenv) body
applyValue l _ _ = stuck l "application of a non-function"

-- | Rekurzivní uzávěr: prostředí uzávěru obsahuje uzávěr sám
-- (díky línosti Haskellu stačí "zavázat uzel").
bindRec :: Loc -> Env -> Name -> Expr -> Either RuntimeError Env
bindRec _ env f (ELam _ x body) =
  let env' = Map.insert f (VClosure env' x body) env
   in Right env'
bindRec l _ f _ = stuck l ("let rec " ++ f ++ " is not a function")

-- | @&&@ a @||@ vyhodnocují pravý operand jen v případě potřeby.
logic :: Env -> Loc -> BinOp -> Expr -> Expr -> Either RuntimeError Value
logic env l op a b = do
  av <- eval env a
  case (op, av) of
    (And, VBool False) -> Right av
    (Or, VBool True) -> Right av
    (_, VBool _) -> do
      bv <- eval env b
      case bv of
        VBool _ -> Right bv
        _ -> stuck l ("right operand of " ++ opSymbol op ++ " is not a boolean")
    _ -> stuck l ("left operand of " ++ opSymbol op ++ " is not a boolean")

binary :: Loc -> BinOp -> Value -> Value -> Either RuntimeError Value
binary l op av bv = case (op, av, bv) of
  (Add, VInt x, VInt y) -> Right (VInt (x + y))
  (Sub, VInt x, VInt y) -> Right (VInt (x - y))
  (Mul, VInt x, VInt y) -> Right (VInt (x * y))
  (Div, VInt _, VInt 0) -> Left (DivisionByZero l)
  (Div, VInt x, VInt y) -> Right (VInt (x `quot` y))
  (Mod, VInt _, VInt 0) -> Left (DivisionByZero l)
  (Mod, VInt x, VInt y) -> Right (VInt (x `rem` y))
  (Less, VInt x, VInt y) -> Right (VBool (x < y))
  (LessEq, VInt x, VInt y) -> Right (VBool (x <= y))
  (Greater, VInt x, VInt y) -> Right (VBool (x > y))
  (GreaterEq, VInt x, VInt y) -> Right (VBool (x >= y))
  (Equal, _, _) -> VBool <$> equal l av bv
  (NotEqual, _, _) -> VBool . not <$> equal l av bv
  (Cons, _, VList xs) -> Right (VList (av : xs))
  (Append, VList xs, VList ys) -> Right (VList (xs ++ ys))
  _ -> stuck l ("invalid operands for " ++ opSymbol op)

-- | Strukturální rovnost; funkce porovnat nejde.
equal :: Loc -> Value -> Value -> Either RuntimeError Bool
equal l v w = case (v, w) of
  (VInt x, VInt y) -> Right (x == y)
  (VBool x, VBool y) -> Right (x == y)
  (VList xs, VList ys)
    | length xs /= length ys -> Right False
    | otherwise -> and <$> zipWithM (equal l) xs ys
  (VPair a b, VPair c d) -> (&&) <$> equal l a c <*> equal l b d
  (VClosure {}, _) -> Left (CompareFunctions l)
  (_, VClosure {}) -> Left (CompareFunctions l)
  _ -> stuck l "comparison of values of different types"

matchAlts :: Loc -> Env -> Value -> [Alt] -> Either RuntimeError Value
matchAlts l _ v [] = Left (MatchFailure l (prettyValue v))
matchAlts l env v (Alt al pat body : rest) = case matchPattern pat v of
  Matched binds -> eval (Map.union (Map.fromList binds) env) body
  NoMatch -> matchAlts l env v rest
  IllTyped -> stuck al "pattern does not fit the shape of the value"

data MatchResult
  = Matched [(Name, Value)]
  | NoMatch
  | -- | Vzor a hodnota mají jiný tvar (u dobře typovaného programu nenastane).
    IllTyped

matchPattern :: Pattern -> Value -> MatchResult
matchPattern pat v = case (pat, v) of
  (PWild, _) -> Matched []
  (PVar x, _) -> Matched [(x, v)]
  (PLit (LInt n), VInt m) -> test (n == m)
  (PLit (LBool b), VBool c) -> test (b == c)
  (PNil, VList xs) -> test (null xs)
  (PCons _ _, VList []) -> NoMatch
  (PCons ph pt, VList (x : xs)) -> both (matchPattern ph x) (matchPattern pt (VList xs))
  (PPair pa pb, VPair a b) -> both (matchPattern pa a) (matchPattern pb b)
  _ -> IllTyped
  where
    test ok = if ok then Matched [] else NoMatch
    both r1 r2 = case r1 of
      Matched b1 -> case r2 of
        Matched b2 -> Matched (b1 ++ b2)
        other -> other
      other -> other

-- | Vyhodnotí položku programu; vrací nové prostředí a hodnotu.
evalTop :: Env -> TopItem -> Either RuntimeError (Env, Value)
evalTop env item = case item of
  TopLet _ x rhs -> do
    v <- eval env rhs
    pure (Map.insert x v env, v)
  TopLetRec l f rhs -> do
    env' <- bindRec l env f rhs
    v <- maybe (stuck l "recursive binding disappeared") Right (Map.lookup f env')
    pure (env', v)
  TopExpr e -> do
    v <- eval env e
    pure (env, v)

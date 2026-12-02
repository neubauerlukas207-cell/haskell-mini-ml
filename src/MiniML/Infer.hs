-- | Odvozování typů algoritmem W (Hindley–Milner).
--
-- * unifikace s occurs checkem,
-- * let-polymorfismus (generalizace u @let@, instanciace u proměnných),
-- * @let rec@ s monomorfní rekurzí,
-- * vzory v @match@ se kontrolují proti typu testovaného výrazu.
module MiniML.Infer
  ( TypeEnv
  , TypeError (..)
  , emptyTypeEnv
  , inferExpr
  , inferTop
  , typeErrorLoc
  , typeErrorMessage
  ) where

import Control.Monad (foldM, forM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import MiniML.Syntax
import MiniML.Types

type TypeEnv = Map Name Scheme

emptyTypeEnv :: TypeEnv
emptyTypeEnv = Map.empty

data TypeError
  = UnboundVariable Loc Name
  | -- | Očekávaný a skutečný typ.
    Mismatch Loc Type Type
  | -- | Proměnná a typ, ve kterém se sama vyskytuje.
    OccursCheck Loc Type Type
  | NotAFunction Loc Type
  | RecNotFunction Loc Name
  | DuplicatePatternVar Loc Name
  deriving (Eq, Show)

typeErrorLoc :: TypeError -> Loc
typeErrorLoc err = case err of
  UnboundVariable l _ -> l
  Mismatch l _ _ -> l
  OccursCheck l _ _ -> l
  NotAFunction l _ -> l
  RecNotFunction l _ -> l
  DuplicatePatternVar l _ -> l

typeErrorMessage :: TypeError -> String
typeErrorMessage err = case err of
  UnboundVariable _ x -> "unbound variable '" ++ x ++ "'"
  Mismatch _ expected actual ->
    let (e, a) = prettyTypePair expected actual
     in "expected " ++ e ++ ", but got " ++ a
  OccursCheck _ v t ->
    let (sv, st) = prettyTypePair v t
     in "occurs check: cannot construct the infinite type " ++ sv ++ " = " ++ st
  NotAFunction _ t ->
    "this expression has type " ++ prettyType t ++ " and cannot be applied to an argument"
  RecNotFunction _ x -> "the right-hand side of 'let rec " ++ x ++ "' must be a function"
  DuplicatePatternVar _ x -> "variable '" ++ x ++ "' is bound several times in this pattern"

-- Substituce ----------------------------------------------------------

type Subst = Map TVar Type

nullSubst :: Subst
nullSubst = Map.empty

-- | @compose s1 s2@ odpovídá aplikaci nejdřív @s2@, potom @s1@.
compose :: Subst -> Subst -> Subst
compose s1 s2 = Map.map (applyT s1) s2 `Map.union` s1

applyT :: Subst -> Type -> Type
applyT s t = case t of
  TInt -> t
  TBool -> t
  TVar v -> Map.findWithDefault t v s
  TFun a b -> TFun (applyT s a) (applyT s b)
  TList a -> TList (applyT s a)
  TPair a b -> TPair (applyT s a) (applyT s b)

applyScheme :: Subst -> Scheme -> Scheme
applyScheme s (Forall vs t) = Forall vs (applyT (foldr Map.delete s vs) t)

applyEnv :: Subst -> TypeEnv -> TypeEnv
applyEnv s = Map.map (applyScheme s)

ftvT :: Type -> Set TVar
ftvT t = case t of
  TInt -> Set.empty
  TBool -> Set.empty
  TVar v -> Set.singleton v
  TFun a b -> ftvT a `Set.union` ftvT b
  TList a -> ftvT a
  TPair a b -> ftvT a `Set.union` ftvT b

ftvScheme :: Scheme -> Set TVar
ftvScheme (Forall vs t) = ftvT t `Set.difference` Set.fromList vs

ftvEnv :: TypeEnv -> Set TVar
ftvEnv env = Set.unions (map ftvScheme (Map.elems env))

-- Unifikace -------------------------------------------------------------

data UnifyFailure
  = Clash
  | Infinite TVar Type

-- | Nejobecnější unifikátor dvou typů.
mgu :: Type -> Type -> Either UnifyFailure Subst
mgu (TFun a b) (TFun c d) = mguBoth (a, c) (b, d)
mgu (TPair a b) (TPair c d) = mguBoth (a, c) (b, d)
mgu (TList a) (TList b) = mgu a b
mgu (TVar v) t = bindVar v t
mgu t (TVar v) = bindVar v t
mgu TInt TInt = Right nullSubst
mgu TBool TBool = Right nullSubst
mgu _ _ = Left Clash

mguBoth :: (Type, Type) -> (Type, Type) -> Either UnifyFailure Subst
mguBoth (a, c) (b, d) = do
  s1 <- mgu a c
  s2 <- mgu (applyT s1 b) (applyT s1 d)
  pure (s2 `compose` s1)

bindVar :: TVar -> Type -> Either UnifyFailure Subst
bindVar v t
  | t == TVar v = Right nullSubst
  | v `Set.member` ftvT t = Left (Infinite v t)
  | otherwise = Right (Map.singleton v t)

-- Inferenční monáda: čítač čerstvých proměnných + chyba ------------------

type Infer a = StateT Int (Either TypeError) a

runInfer :: Infer a -> Either TypeError a
runInfer m = evalStateT m 0

throwErr :: TypeError -> Infer a
throwErr = lift . Left

fresh :: Infer Type
fresh = do
  n <- get
  put (n + 1)
  pure (TVar (TV n))

-- | Unifikuje očekávaný typ se skutečným; chyba ukazuje na danou pozici.
unify :: Loc -> Type -> Type -> Infer Subst
unify l expected actual = case mgu expected actual of
  Right s -> pure s
  Left Clash -> throwErr (Mismatch l expected actual)
  Left (Infinite v t) -> throwErr (OccursCheck l (TVar v) t)

instantiate :: Scheme -> Infer Type
instantiate (Forall vs t) = do
  vs' <- forM vs (const fresh)
  pure (applyT (Map.fromList (zip vs vs')) t)

-- | Zobecní typové proměnné, které nejsou volné v prostředí.
generalize :: TypeEnv -> Type -> Scheme
generalize env t = Forall (Set.toList (ftvT t `Set.difference` ftvEnv env)) t

-- Algoritmus W -----------------------------------------------------------

-- | Vrací substituci a typ výrazu (substituce už je na typ aplikovaná).
infer :: TypeEnv -> Expr -> Infer (Subst, Type)
infer env expr = case expr of
  EVar l x -> case Map.lookup x env of
    Nothing -> throwErr (UnboundVariable l x)
    Just sc -> (,) nullSubst <$> instantiate sc
  ELit _ (LInt _) -> pure (nullSubst, TInt)
  ELit _ (LBool _) -> pure (nullSubst, TBool)
  ENil _ -> (,) nullSubst . TList <$> fresh
  ELam _ x body -> do
    a <- fresh
    (s1, tb) <- infer (Map.insert x (Forall [] a) env) body
    pure (s1, TFun (applyT s1 a) tb)
  EApp _ f arg -> do
    (s1, tf) <- infer env f
    (s2, ta) <- infer (applyEnv s1 env) arg
    let tf' = applyT s2 tf
        s21 = s2 `compose` s1
    case tf' of
      TFun tparam tres -> do
        s3 <- unify (exprLoc arg) tparam ta
        pure (s3 `compose` s21, applyT s3 tres)
      TVar _ -> do
        r <- fresh
        s3 <- unify (exprLoc f) tf' (TFun ta r)
        pure (s3 `compose` s21, applyT s3 r)
      _ -> throwErr (NotAFunction (exprLoc f) tf')
  ELet l x rhs body -> inferLet env False l x rhs body
  ELetRec l x rhs body -> inferLet env True l x rhs body
  EIf _ c t e -> do
    (s1, tc) <- infer env c
    s2 <- unify (exprLoc c) TBool tc
    let s21 = s2 `compose` s1
    (s3, tt) <- infer (applyEnv s21 env) t
    let s321 = s3 `compose` s21
    (s4, te) <- infer (applyEnv s321 env) e
    s5 <- unify (exprLoc e) (applyT s4 tt) te
    pure (s5 `compose` s4 `compose` s321, applyT s5 te)
  EBinOp _ op a b -> do
    (tl, tr, tres) <- opType op
    (s1, ta) <- infer env a
    s2 <- unify (exprLoc a) (applyT s1 tl) ta
    let s21 = s2 `compose` s1
    (s3, tb) <- infer (applyEnv s21 env) b
    let s321 = s3 `compose` s21
    s4 <- unify (exprLoc b) (applyT s321 tr) tb
    let s = s4 `compose` s321
    pure (s, applyT s tres)
  EPair _ a b -> do
    (s1, ta) <- infer env a
    (s2, tb) <- infer (applyEnv s1 env) b
    pure (s2 `compose` s1, TPair (applyT s2 ta) tb)
  EMatch _ scrut alts -> do
    (s0, ts) <- infer env scrut
    tr <- fresh
    let step (s, tRes) (Alt al pat body) = do
          (s1, binds) <- checkPattern al pat (applyT s ts)
          checkDuplicates al (map fst binds)
          let sA = s1 `compose` s
              envA = foldr (\(x, tx) acc -> Map.insert x (Forall [] tx) acc) (applyEnv sA env) binds
          (s2, tb) <- infer envA body
          let sB = s2 `compose` sA
          s3 <- unify (exprLoc body) (applyT sB tRes) tb
          let sC = s3 `compose` sB
          pure (sC, applyT sC tRes)
    foldM step (s0, tr) alts

-- | @let@ i @let rec@: odvodí schéma pravé strany a pokračuje tělem.
inferLet :: TypeEnv -> Bool -> Loc -> Name -> Expr -> Expr -> Infer (Subst, Type)
inferLet env isRec l x rhs body = do
  (s1, sc) <- inferBinding env isRec l x rhs
  (s2, tb) <- infer (Map.insert x sc (applyEnv s1 env)) body
  pure (s2 `compose` s1, tb)

inferBinding :: TypeEnv -> Bool -> Loc -> Name -> Expr -> Infer (Subst, Scheme)
inferBinding env False _ _ rhs = do
  (s, t) <- infer env rhs
  pure (s, generalize (applyEnv s env) t)
inferBinding env True l f rhs = do
  case rhs of
    ELam {} -> pure ()
    _ -> throwErr (RecNotFunction l f)
  a <- fresh
  (s1, t1) <- infer (Map.insert f (Forall [] a) env) rhs
  s2 <- unify (exprLoc rhs) (applyT s1 a) t1
  let s = s2 `compose` s1
  pure (s, generalize (applyEnv s env) (applyT s t1))

-- | Typ levého operandu, pravého operandu a výsledku.
opType :: BinOp -> Infer (Type, Type, Type)
opType op = case op of
  Add -> arith
  Sub -> arith
  Mul -> arith
  Div -> arith
  Mod -> arith
  Less -> compareInts
  LessEq -> compareInts
  Greater -> compareInts
  GreaterEq -> compareInts
  Equal -> equality
  NotEqual -> equality
  And -> pure (TBool, TBool, TBool)
  Or -> pure (TBool, TBool, TBool)
  Cons -> do
    a <- fresh
    pure (a, TList a, TList a)
  Append -> do
    a <- fresh
    pure (TList a, TList a, TList a)
  where
    arith = pure (TInt, TInt, TInt)
    compareInts = pure (TInt, TInt, TBool)
    -- Rovnost je polymorfní; porovnání funkcí je běhová chyba (jako v OCamlu).
    equality = do
      a <- fresh
      pure (a, a, TBool)

-- | Zkontroluje vzor proti očekávanému typu a vrátí typy proměnných ve vzoru.
checkPattern :: Loc -> Pattern -> Type -> Infer (Subst, [(Name, Type)])
checkPattern l pat expected = case pat of
  PWild -> pure (nullSubst, [])
  PVar x -> pure (nullSubst, [(x, expected)])
  PLit (LInt _) -> literal TInt
  PLit (LBool _) -> literal TBool
  PNil -> do
    a <- fresh
    s <- unify l expected (TList a)
    pure (s, [])
  PCons ph pt -> do
    a <- fresh
    s1 <- unify l expected (TList a)
    sub ph (applyT s1 a) pt (applyT s1 (TList a)) s1
  PPair pa pb -> do
    a <- fresh
    b <- fresh
    s1 <- unify l expected (TPair a b)
    sub pa (applyT s1 a) pb (applyT s1 b) s1
  where
    literal t = do
      s <- unify l expected t
      pure (s, [])
    -- Dva podvzory se zkontrolují postupně a substituce se složí.
    sub p1 t1 p2 t2 s1 = do
      (s2, b1) <- checkPattern l p1 t1
      let s21 = s2 `compose` s1
      (s3, b2) <- checkPattern l p2 (applyT s21 t2)
      let s = s3 `compose` s21
      pure (s, [(x, applyT s t) | (x, t) <- b1 ++ b2])

checkDuplicates :: Loc -> [Name] -> Infer ()
checkDuplicates l = go Set.empty
  where
    go _ [] = pure ()
    go seen (x : xs)
      | x `Set.member` seen = throwErr (DuplicatePatternVar l x)
      | otherwise = go (Set.insert x seen) xs

-- Veřejné rozhraní ------------------------------------------------------

-- | Odvodí (zobecněný) typ výrazu v daném prostředí.
inferExpr :: TypeEnv -> Expr -> Either TypeError Scheme
inferExpr env e = runInfer $ do
  (s, t) <- infer env e
  pure (generalize (applyEnv s env) t)

-- | Typová kontrola položky programu; vrací rozšířené prostředí a její typ.
inferTop :: TypeEnv -> TopItem -> Either TypeError (TypeEnv, Scheme)
inferTop env item = case item of
  TopLet l x rhs -> declare False l x rhs
  TopLetRec l x rhs -> declare True l x rhs
  TopExpr e -> (,) env <$> inferExpr env e
  where
    declare isRec l x rhs = do
      sc <- runInfer (snd <$> inferBinding env isRec l x rhs)
      pure (Map.insert x sc env, sc)

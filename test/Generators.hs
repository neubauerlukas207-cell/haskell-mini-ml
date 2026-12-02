-- | Generátory výrazů pro property testy.
--
-- * 'genTyped' staví výraz řízený typem: pro zadaný (monomorfní) typ
--   vybírá jen konstrukce, které ho mohou mít. Výsledek je dobře typovaný
--   z konstrukce a neobsahuje @let rec@, takže se vyhodnocení vždy zastaví.
-- * 'genUntyped' staví libovolné (často špatně typované) výrazy.
module Generators
  ( GTy (..)
  , toType
  , genTyped
  , genUntyped
  , valueHasType
  , instanceOf
  ) where

import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Test.QuickCheck

import MiniML.Eval (Value (..))
import MiniML.Syntax
import MiniML.Types (Type (..))

-- | Konkrétní (bez proměnných) typ, pro který se generuje výraz.
data GTy
  = GInt
  | GBool
  | GList GTy
  | GPair GTy GTy
  | GFun GTy GTy
  deriving (Eq, Show)

toType :: GTy -> Type
toType t = case t of
  GInt -> TInt
  GBool -> TBool
  GList a -> TList (toType a)
  GPair a b -> TPair (toType a) (toType b)
  GFun a b -> TFun (toType a) (toType b)

genGTy :: Int -> Gen GTy
genGTy depth
  | depth <= 0 = elements [GInt, GBool]
  | otherwise =
      frequency
        [ (3, pure GInt)
        , (2, pure GBool)
        , (1, GList <$> genGTy (depth - 1))
        , (1, GPair <$> genGTy (depth - 1) <*> genGTy (depth - 1))
        , (1, GFun <$> genGTy (depth - 1) <*> genGTy (depth - 1))
        ]

-- | Proměnné v rozsahu platnosti a jejich typy.
type Ctx = [(Name, GTy)]

-- | Jména jsou na každé cestě stromem jedinečná (podle hloubky kontextu).
freshName :: Ctx -> Name
freshName ctx = "x" ++ show (length ctx)

-- | Dvojice (výraz, typ, který má výraz mít).
genTyped :: Gen (Expr, GTy)
genTyped = sized $ \n -> do
  t <- genGTy 2
  e <- genExpr [] t (min 5 (n `div` 15))
  pure (e, t)

genExpr :: Ctx -> GTy -> Int -> Gen Expr
genExpr ctx t depth
  | depth <= 0 = leaf
  | otherwise = frequency ((1, leaf) : general ++ specific t)
  where
    d = depth - 1
    vars = [EVar noLoc x | (x, tx) <- ctx, tx == t]
    leaf
      | null vars = base ctx t
      | otherwise = frequency [(2, elements vars), (1, base ctx t)]

    general =
      [ (2, EIf noLoc <$> genExpr ctx GBool d <*> genExpr ctx t d <*> genExpr ctx t d)
      , (2, genLet)
      , (2, genApp)
      , (1, genListMatch)
      , (1, genPairMatch)
      , (1, genIntMatch)
      ]

    genLet = do
      s <- genGTy 1
      let x = freshName ctx
      ELet noLoc x <$> genExpr ctx s d <*> genExpr ((x, s) : ctx) t d

    genApp = do
      s <- genGTy 1
      EApp noLoc <$> genExpr ctx (GFun s t) d <*> genExpr ctx s d

    genListMatch = do
      s <- genGTy 1
      let x = freshName ctx
          ctx1 = (x, s) : ctx
          xs = freshName ctx1
          ctx2 = (xs, GList s) : ctx1
      scrut <- genExpr ctx (GList s) d
      nilBranch <- genExpr ctx t d
      consBranch <- genExpr ctx2 t d
      pure (EMatch noLoc scrut [Alt noLoc PNil nilBranch, Alt noLoc (PCons (PVar x) (PVar xs)) consBranch])

    genPairMatch = do
      a <- genGTy 1
      b <- genGTy 1
      let x = freshName ctx
          ctx1 = (x, a) : ctx
          y = freshName ctx1
          ctx2 = (y, b) : ctx1
      scrut <- genExpr ctx (GPair a b) d
      body <- genExpr ctx2 t d
      pure (EMatch noLoc scrut [Alt noLoc (PPair (PVar x) (PVar y)) body])

    genIntMatch = do
      k <- choose (-2, 2)
      scrut <- genExpr ctx GInt d
      hit <- genExpr ctx t d
      miss <- genExpr ctx t d
      pure (EMatch noLoc scrut [Alt noLoc (PLit (LInt k)) hit, Alt noLoc PWild miss])

    specific ty = case ty of
      GInt ->
        [ (4, do op <- elements [Add, Sub, Mul, Div, Mod]; binop op GInt GInt)
        ]
      GBool ->
        [ (2, do op <- elements [Less, LessEq, Greater, GreaterEq, Equal, NotEqual]; binop op GInt GInt)
        , (1, do s <- elements [GBool, GList GInt, GPair GInt GBool]; op <- elements [Equal, NotEqual]; binop op s s)
        , (2, do op <- elements [And, Or]; binop op GBool GBool)
        ]
      GList a ->
        [ (3, binop Cons a (GList a))
        , (1, binop Append (GList a) (GList a))
        ]
      GPair a b -> [(3, EPair noLoc <$> genExpr ctx a d <*> genExpr ctx b d)]
      GFun a b -> [(3, lambda ctx a b d)]

    binop op ta tb = EBinOp noLoc op <$> genExpr ctx ta d <*> genExpr ctx tb d

-- | Výraz daného typu, který vždy existuje (pro listy stromu).
base :: Ctx -> GTy -> Gen Expr
base ctx t = case t of
  GInt -> ELit noLoc . LInt <$> choose (-5, 20)
  GBool -> ELit noLoc . LBool <$> arbitrary
  GList _ -> pure (ENil noLoc)
  GPair a b -> EPair noLoc <$> genExpr ctx a 0 <*> genExpr ctx b 0
  GFun a b -> lambda ctx a b 0

lambda :: Ctx -> GTy -> GTy -> Int -> Gen Expr
lambda ctx a b depth = do
  let x = freshName ctx
  ELam noLoc x <$> genExpr ((x, a) : ctx) b depth

-- | Libovolný výraz bez ohledu na typy (proměnné jsou ale vždy v rozsahu).
genUntyped :: Gen Expr
genUntyped = sized $ \n -> go [] (min 5 (n `div` 15))
  where
    go :: [Name] -> Int -> Gen Expr
    go scope depth
      | depth <= 0 = leafU scope
      | otherwise =
          frequency
            [ (2, leafU scope)
            , (3, EBinOp noLoc <$> elements [minBound .. maxBound] <*> sub <*> sub)
            , (3, EApp noLoc <$> sub <*> sub)
            , (2, bindOne (ELam noLoc))
            , (1, ELet noLoc newName <$> sub <*> go (newName : scope) d)
            , (2, EIf noLoc <$> sub <*> sub <*> sub)
            , (1, EPair noLoc <$> sub <*> sub)
            , (1, matchList)
            , (1, matchPair)
            ]
      where
        d = depth - 1
        sub = go scope d
        newName = "y" ++ show (length scope)
        bindOne mk = mk newName <$> go (newName : scope) d
        matchList = do
          let x = newName
              xs = "y" ++ show (length scope + 1)
          scrut <- sub
          e1 <- sub
          e2 <- go (x : xs : scope) d
          pure (EMatch noLoc scrut [Alt noLoc PNil e1, Alt noLoc (PCons (PVar x) (PVar xs)) e2])
        matchPair = do
          let x = newName
              y = "y" ++ show (length scope + 1)
          scrut <- sub
          e <- go (x : y : scope) d
          pure (EMatch noLoc scrut [Alt noLoc (PPair (PVar x) (PVar y)) e])

    leafU scope =
      oneof $
        [ ELit noLoc . LInt <$> choose (-3, 10)
        , ELit noLoc . LBool <$> arbitrary
        , pure (ENil noLoc)
        ]
          ++ [elements (map (EVar noLoc) scope) | not (null scope)]

-- | Odpovídá hodnota typu? (Funkce se dovnitř nekontrolují.)
valueHasType :: Value -> GTy -> Bool
valueHasType v t = case (v, t) of
  (VInt _, GInt) -> True
  (VBool _, GBool) -> True
  (VList xs, GList a) -> all (`valueHasType` a) xs
  (VPair x y, GPair a b) -> valueHasType x a && valueHasType y b
  (VClosure {}, GFun _ _) -> True
  _ -> False

-- | @specific `instanceOf` general@: lze typ @general@ dosazením
-- za proměnné převést na @specific@?
instanceOf :: Type -> Type -> Bool
instanceOf specific general = isJust (go Map.empty general specific)
  where
    go m g s = case (g, s) of
      (TVar v, _) -> case Map.lookup v m of
        Nothing -> Just (Map.insert v s m)
        Just s' -> if s' == s then Just m else Nothing
      (TInt, TInt) -> Just m
      (TBool, TBool) -> Just m
      (TList a, TList b) -> go m a b
      (TFun a b, TFun c e) -> go m a c >>= \m' -> go m' b e
      (TPair a b, TPair c e) -> go m a c >>= \m' -> go m' b e
      _ -> Nothing

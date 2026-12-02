-- | Typy, typová schémata a jejich výpis.
module MiniML.Types
  ( TVar (..)
  , Type (..)
  , Scheme (..)
  , prettyType
  , prettyScheme
  , prettyTypePair
  ) where

import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- | Typová proměnná, interně očíslovaná.
newtype TVar = TV Int
  deriving (Eq, Ord, Show)

data Type
  = TInt
  | TBool
  | TVar TVar
  | TFun Type Type
  | TList Type
  | TPair Type Type
  deriving (Eq, Show)

-- | Typové schéma @forall vs. t@.
data Scheme = Forall [TVar] Type
  deriving (Eq, Show)

-- | Vypíše typ jako v OCamlu: @('a -> 'b) -> 'a list -> 'b list@.
-- Proměnné se pojmenují podle pořadí výskytu.
prettyType :: Type -> String
prettyType t = render (namesFor [t]) t

prettyScheme :: Scheme -> String
prettyScheme (Forall _ t) = prettyType t

-- | Vypíše dva typy se společným pojmenováním proměnných (pro chybové hlášky).
prettyTypePair :: Type -> Type -> (String, String)
prettyTypePair a b = (render names a, render names b)
  where
    names = namesFor [a, b]

namesFor :: [Type] -> Map TVar String
namesFor ts = Map.fromList (zip (nub (concatMap tvarsInOrder ts)) varNames)

tvarsInOrder :: Type -> [TVar]
tvarsInOrder t = case t of
  TInt -> []
  TBool -> []
  TVar v -> [v]
  TFun a b -> tvarsInOrder a ++ tvarsInOrder b
  TList a -> tvarsInOrder a
  TPair a b -> tvarsInOrder a ++ tvarsInOrder b

varNames :: [String]
varNames = ['\'' : c : suffix | suffix <- "" : map show [1 :: Int ..], c <- ['a' .. 'z']]

-- Úrovně priority: 0 = šipka, 1 = součin, 2 = postfixové "list".
render :: Map TVar String -> Type -> String
render names = go 0
  where
    go :: Int -> Type -> String
    go _ TInt = "int"
    go _ TBool = "bool"
    go _ (TVar v@(TV n)) = Map.findWithDefault ("'t" ++ show n) v names
    go p (TFun a b) = parensIf (p > 0) (go 1 a ++ " -> " ++ go 0 b)
    go p (TPair a b) = parensIf (p > 1) (go 2 a ++ " * " ++ go 2 b)
    go _ (TList a) = go 2 a ++ " list"

parensIf :: Bool -> String -> String
parensIf True s = "(" ++ s ++ ")"
parensIf False s = s

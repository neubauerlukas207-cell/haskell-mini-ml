module PropertySpec (spec) where

import Data.Either (isLeft)
import Data.List (intercalate, sort)
import qualified Data.Map as Map
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

import Generators
import Helpers (evalLast)
import MiniML.Eval (eval, isStuck, prettyValue)
import MiniML.Infer (emptyTypeEnv, inferExpr, typeErrorMessage)
import MiniML.Parser (parseExpr)
import MiniML.Pretty (prettyExpr)
import MiniML.Syntax (Expr, stripLoc)
import MiniML.Types (Scheme (..), prettyType)

showTyped :: (Expr, GTy) -> String
showTyped (e, t) = prettyExpr e ++ "\n  intended type: " ++ show t

-- | Vyhodnocení nesmí skončit stavem "zaseknutí" a nesmí trvat věčně.
noStuck :: Expr -> (Either String String -> Property) -> Property
noStuck e check = within 5000000 $ case eval Map.empty e of
  Left err
    | isStuck err -> counterexample ("stuck: " ++ show err) False
    | otherwise -> check (Left (show err))
  Right v -> check (Right (prettyValue v))

listSrc :: [Integer] -> String
listSrc xs = "[" ++ intercalate "; " (map show xs) ++ "]"

spec :: Spec
spec = modifyMaxSuccess (const 300) $ do
  prop "pretty-printed expressions parse back to the same tree" $
    forAllShow genTyped showTyped $ \(e, _) ->
      fmap stripLoc (parseExpr "<gen>" (prettyExpr e)) === Right (stripLoc e)

  prop "the inferred type is at least as general as the intended one" $
    forAllShow genTyped showTyped $ \(e, t) ->
      case inferExpr emptyTypeEnv e of
        Left err -> counterexample ("type error: " ++ typeErrorMessage err) False
        Right (Forall _ inferred) ->
          counterexample ("inferred: " ++ prettyType inferred) (toType t `instanceOf` inferred)

  prop "well-typed expressions never get stuck and keep their type" $
    forAllShow genTyped showTyped $ \(e, t) ->
      case eval Map.empty e of
        Left err
          | isStuck err -> counterexample ("stuck: " ++ show err) False
          | otherwise -> label "runtime error (division by zero, match failure)" True
        Right v ->
          label "value" $
            counterexample ("value: " ++ prettyValue v) (valueHasType v t)

  prop "random expressions: if the type checker accepts them, they do not get stuck" $
    forAllShow genUntyped prettyExpr $ \e ->
      case inferExpr emptyTypeEnv e of
        Left _ -> label "rejected by the type checker" True
        Right _ -> label "accepted" (noStuck e (const (property True)))

  describe "standard library agrees with Haskell" $ do
    prop "sort" $ \xs ->
      evalLast ("sort " ++ listSrc xs) === Right (listSrc (sort xs))

    prop "reverse . reverse = id, length, sum" $ \xs ->
      conjoin
        [ evalLast ("reverse (reverse " ++ listSrc xs ++ ")") === Right (listSrc xs)
        , evalLast ("length " ++ listSrc xs) === Right (show (length xs))
        , evalLast ("sum " ++ listSrc xs) === Right (show (sum xs))
        ]

    prop "map and filter" $ \xs ->
      evalLast ("filter (fun x -> x mod 2 == 0) (map (fun x -> x * 3 + 1) " ++ listSrc xs ++ ")")
        === Right (listSrc (filter even (map (\x -> x * 3 + 1) xs)))

    prop "division by zero is the only runtime error of integer division" $ \a b ->
      let r = evalLast (show (a :: Integer) ++ " / " ++ show (b :: Integer))
       in if b == 0 then property (isLeft r) else r === Right (show (a `quot` b))

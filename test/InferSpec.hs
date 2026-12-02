module InferSpec (spec) where

import Test.Hspec

import Helpers (runAll, typeErrorOf, typeOf, typeOfPure)
import MiniML.Infer (TypeError (..), typeErrorMessage)
import MiniML.Interpreter (Error (..), checkSource, newSession, renderError, typeOfSource)
import MiniML.Syntax (Loc (..))
import MiniML.Types (prettyScheme)

-- | Očekává typovou chybu daného druhu a vrátí její pozici (řádek, sloupec).
errorPos :: TypeError -> (Int, Int)
errorPos err = case err of
  UnboundVariable l _ -> pos l
  Mismatch l _ _ -> pos l
  OccursCheck l _ _ -> pos l
  NotAFunction l _ -> pos l
  RecNotFunction l _ -> pos l
  DuplicatePatternVar l _ -> pos l
  where
    pos l = (locLine l, locCol l)

spec :: Spec
spec = do
  describe "classic functions" $ do
    it "identity" $
      typeOfPure "fun x -> x" `shouldBe` Right "'a -> 'a"

    it "compose" $
      typeOfPure "fun f g x -> f (g x)" `shouldBe` Right "('a -> 'b) -> ('c -> 'a) -> 'c -> 'b"

    it "map (defined inline with let rec)" $
      typeOfPure "let rec map f xs = match xs with | [] -> [] | x :: rest -> f x :: map f rest in map"
        `shouldBe` Right "('a -> 'b) -> 'a list -> 'b list"

    it "fix" $
      typeOfPure "let rec fix f x = f (fix f) x in fix"
        `shouldBe` Right "(('a -> 'b) -> 'a -> 'b) -> 'a -> 'b"

    it "foldl and foldr from the standard library" $ do
      typeOf "foldl" `shouldBe` Right "('a -> 'b -> 'a) -> 'a -> 'b list -> 'a"
      typeOf "foldr" `shouldBe` Right "('a -> 'b -> 'b) -> 'a list -> 'b -> 'b"

    it "flip, const, fst and zip" $ do
      typeOf "flip" `shouldBe` Right "('a -> 'b -> 'c) -> 'b -> 'a -> 'c"
      typeOf "const" `shouldBe` Right "'a -> 'b -> 'a"
      typeOf "fst" `shouldBe` Right "'a * 'b -> 'a"
      typeOf "zip" `shouldBe` Right "'a list -> 'b list -> ('a * 'b) list"

    it "S combinator" $
      typeOfPure "fun x y z -> x z (y z)" `shouldBe` Right "('a -> 'b -> 'c) -> ('a -> 'b) -> 'a -> 'c"

  describe "type printing" $ do
    it "parenthesizes functions inside pairs and lists" $ do
      typeOfPure "fun p -> match p with (f, x) -> f x" `shouldBe` Right "('a -> 'b) * 'a -> 'b"
      typeOfPure "[fun x -> x + 1]" `shouldBe` Right "(int -> int) list"

    it "parenthesizes pairs inside lists and nested pairs" $ do
      typeOfPure "[(1, true)]" `shouldBe` Right "(int * bool) list"
      typeOfPure "((1, 2), 3)" `shouldBe` Right "(int * int) * int"

  describe "let-polymorphism" $ do
    it "generalizes let-bound functions" $
      typeOfPure "let id = fun x -> x in (id 1, id true)" `shouldBe` Right "int * bool"

    it "does not generalize lambda-bound variables" $
      fmap typeErrorMessage (typeErrorOf "fun id -> (id 1, id true)")
        `shouldBe` Just "expected int, but got bool"

    it "does not generalize type variables free in the environment" $
      typeErrorOf "fun x -> let y = x in (y 1, y true)" `shouldSatisfy` isMismatch

    it "keeps top-level definitions polymorphic" $
      runAll "let pair x = (x, x)\nlet a = pair 1\nlet b = pair [true];;\n(a, b)"
        `shouldBe` Right ["((1, 1), ([true], [true]))"]

    it "infers polymorphic equality and append" $ do
      typeOfPure "fun x y -> x == y" `shouldBe` Right "'a -> 'a -> bool"
      typeOfPure "fun xs -> xs @ [1]" `shouldBe` Right "int list -> int list"

  describe "pattern matching" $ do
    it "unifies the scrutinee with the patterns and the results of all branches" $
      typeOfPure "fun xs -> match xs with [] -> 0 | x :: _ -> x" `shouldBe` Right "int list -> int"

    it "types nested pair and list patterns" $
      typeOfPure "fun l -> match l with (a, b) :: _ -> a + 1 | [] -> 0"
        `shouldBe` Right "(int * 'a) list -> int"

    it "rejects a pattern of the wrong type" $
      typeErrorOf "match 1 with [] -> 0 | _ -> 1" `shouldSatisfy` isMismatch

    it "rejects branches with different types" $
      typeErrorOf "fun xs -> match xs with [] -> 0 | _ -> true" `shouldSatisfy` isMismatch

    it "rejects a variable bound twice in one pattern" $
      typeErrorOf "match (1, 2) with (x, x) -> x" `shouldBe` Just (DuplicatePatternVar (Loc "<repl>" 1 19) "x")

  describe "type errors" $ do
    it "occurs check on self-application" $ do
      let err = typeErrorOf "fun x -> x x"
      fmap typeErrorMessage err `shouldBe` Just "occurs check: cannot construct the infinite type 'a = 'a -> 'b"
      fmap errorPos err `shouldBe` Just (1, 10)

    it "occurs check through a list" $
      fmap typeErrorMessage (typeErrorOf "fun x -> x :: x")
        `shouldBe` Just "occurs check: cannot construct the infinite type 'a = 'a list"

    it "mismatch in an arithmetic operand points at the operand" $ do
      let err = typeErrorOf "1 + true"
      fmap typeErrorMessage err `shouldBe` Just "expected int, but got bool"
      fmap errorPos err `shouldBe` Just (1, 5)

    it "non-boolean condition" $
      fmap typeErrorMessage (typeErrorOf "if 1 then 2 else 3") `shouldBe` Just "expected bool, but got int"

    it "if branches must agree" $
      fmap typeErrorMessage (typeErrorOf "if true then 1 else false") `shouldBe` Just "expected int, but got bool"

    it "list elements must agree" $
      fmap typeErrorMessage (typeErrorOf "[1; true]") `shouldBe` Just "expected int list, but got bool list"

    it "wrong argument type of a library function" $
      fmap typeErrorMessage (typeErrorOf "map (fun x -> x + 1) [true]")
        `shouldBe` Just "expected int list, but got bool list"

    it "applying a non-function" $
      typeErrorOf "1 2" `shouldSatisfy` isNotAFunction

    it "unbound variable" $
      typeErrorOf "foo + 1" `shouldBe` Just (UnboundVariable (Loc "<repl>" 1 1) "foo")

    it "let rec must define a function" $
      typeErrorOf "let rec x = x + 1 in x" `shouldSatisfy` isRecNotFunction

  describe "programs" $ do
    it "types every top-level item" $
      fmap (map (fmap prettyScheme)) (checkSource "<test>" "let rec len xs = match xs with [] -> 0 | _ :: r -> 1 + len r\n;;\nlen [true]" newSession)
        `shouldBe` Right [(Just "len", "'a list -> int"), (Nothing, "int")]

    it "renders type errors with file, position and a source excerpt" $
      case typeOfSource newSession "1 + true" of
        Left err ->
          renderError "<repl>" "1 + true" err
            `shouldBe` unlines
              [ "<repl>:1:5: type error: expected int, but got bool"
              , "  |"
              , "1 | 1 + true"
              , "  |     ^"
              ]
        Right sc -> expectationFailure ("expected a type error, got " ++ prettyScheme sc)

    it "reports errors on later lines of a program" $
      case checkSource "prog.ml" "let a = 1\nlet b = a + 1\nlet c = b true" newSession of
        Left (ErrType err) -> errorPos err `shouldBe` (3, 9)
        other -> expectationFailure ("unexpected result: " ++ show (fmap (map (fmap prettyScheme)) other))
  where
    isMismatch r = case r of
      Just (Mismatch {}) -> True
      _ -> False
    isNotAFunction r = case r of
      Just (NotAFunction {}) -> True
      _ -> False
    isRecNotFunction r = case r of
      Just (RecNotFunction {}) -> True
      _ -> False

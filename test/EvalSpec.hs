module EvalSpec (spec) where

import Data.Maybe (isJust)
import Test.Hspec

import Helpers (evalLast, runAll)
import MiniML.Eval (RuntimeError (..), prettyValue)
import MiniML.Interpreter
import MiniML.Syntax (Loc (..))

-- | Očekává běhovou chybu a vrátí ji.
runtimeErrorOf :: String -> Maybe RuntimeError
runtimeErrorOf src = case evalLast src of
  Left (ErrRuntime err) -> Just err
  _ -> Nothing

spec :: Spec
spec = do
  describe "arithmetic" $ do
    it "respects precedence and associativity" $ do
      evalLast "1 + 2 * 3" `shouldBe` Right "7"
      evalLast "(1 + 2) * 3" `shouldBe` Right "9"
      evalLast "10 - 3 - 2" `shouldBe` Right "5"
      evalLast "- 2 * 3" `shouldBe` Right "-6"

    it "uses truncating division like OCaml" $ do
      evalLast "7 / 2" `shouldBe` Right "3"
      evalLast "-7 / 2" `shouldBe` Right "-3"
      evalLast "-7 mod 3" `shouldBe` Right "-1"

    it "uses arbitrary-precision integers" $
      evalLast "let rec fact n = if n == 0 then 1 else n * fact (n - 1) in fact 25"
        `shouldBe` Right "15511210043330985984000000"

  describe "booleans" $ do
    it "compares integers" $ do
      evalLast "1 < 2 && 2 <= 2 && 3 > 2 && (3 >= 4) == false" `shouldBe` Right "true"
      evalLast "1 <> 1" `shouldBe` Right "false"

    it "short-circuits && and ||" $ do
      evalLast "false && 1 / 0 == 0" `shouldBe` Right "false"
      evalLast "true || 1 / 0 == 0" `shouldBe` Right "true"

    it "compares structured values" $ do
      evalLast "[1; 2] == [1; 2]" `shouldBe` Right "true"
      evalLast "[1; 2] == [1]" `shouldBe` Right "false"
      evalLast "(1, [true]) == (1, [false])" `shouldBe` Right "false"

  describe "functions and scope" $ do
    it "closures capture their lexical environment" $
      evalLast "let x = 1 in let f = fun y -> x + y in let x = 100 in f 1" `shouldBe` Right "2"

    it "supports currying and partial application" $
      evalLast "let add x y = x + y in let inc = add 1 in map inc [1; 2; 3]" `shouldBe` Right "[2; 3; 4]"

    it "evaluates arguments before the call (call-by-value)" $
      runtimeErrorOf "(fun x -> 1) (1 / 0)" `shouldSatisfy` isDivByZero

    it "supports recursion through fix" $
      evalLast "fix (fun f n -> if n == 0 then 1 else n * f (n - 1)) 5" `shouldBe` Right "120"

    it "supports deep recursion" $
      evalLast "length (range 1 20000)" `shouldBe` Right "20000"

    it "prints functions as <fun>" $
      evalLast "fun x -> x" `shouldBe` Right "<fun>"

  describe "lists and pattern matching" $ do
    it "standard library list functions" $ do
      evalLast "map (fun x -> x * x) [1; 2; 3]" `shouldBe` Right "[1; 4; 9]"
      evalLast "filter (fun x -> x mod 2 == 0) (range 1 10)" `shouldBe` Right "[2; 4; 6; 8; 10]"
      evalLast "foldl (fun acc x -> acc - x) 100 [1; 2; 3]" `shouldBe` Right "94"
      evalLast "foldr (fun x acc -> x - acc) [1; 2; 3] 0" `shouldBe` Right "2"
      evalLast "reverse [1; 2; 3]" `shouldBe` Right "[3; 2; 1]"
      evalLast "sum (range 1 100)" `shouldBe` Right "5050"
      evalLast "sort [3; -1; 2; 2; 0]" `shouldBe` Right "[-1; 0; 2; 2; 3]"
      evalLast "[1; 2] @ [3]" `shouldBe` Right "[1; 2; 3]"
      evalLast "zip [1; 2; 3] [true; false]" `shouldBe` Right "[(1, true); (2, false)]"
      evalLast "take 2 [1; 2; 3]" `shouldBe` Right "[1; 2]"
      evalLast "drop 2 [1; 2; 3]" `shouldBe` Right "[3]"
      evalLast "concat [[1]; []; [2; 3]]" `shouldBe` Right "[1; 2; 3]"
      evalLast "mem 3 [1; 2; 3]" `shouldBe` Right "true"

    it "matches nested patterns in order" $ do
      evalLast "match [1; 2; 3] with | a :: b :: _ -> a + b | _ -> 0" `shouldBe` Right "3"
      evalLast "match [1] with | a :: b :: _ -> a + b | _ -> 0" `shouldBe` Right "0"
      evalLast "match (1, (2, 3)) with (a, (b, c)) -> a * 100 + b * 10 + c" `shouldBe` Right "123"

    it "matches literal patterns" $ do
      evalLast "let f n = match n with 0 -> true | _ -> false in (f 0, f 7)" `shouldBe` Right "(true, false)"
      evalLast "match [1; 2] with [1; 2] -> 1 | _ -> 2" `shouldBe` Right "1"
      evalLast "match -3 with -3 -> true | _ -> false" `shouldBe` Right "true"

  describe "programs" $ do
    it "prints the values of top-level expressions in order" $
      runAll "let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)\n;;\nfib 10;;\nmap fib (range 0 6)"
        `shouldBe` Right ["55", "[0; 1; 1; 2; 3; 5; 8]"]

    it "keeps definitions between REPL lines" $ do
      let r1 = runSource "<repl>" "let x = 20" newSession
          r2 = runSource "<repl>" "x + 22" (resultSession r1)
      map (prettyValue . outputValue) (resultOutputs r2) `shouldBe` ["42"]
      resultError r2 `shouldBe` Nothing

    it "does not run anything when the program is ill-typed" $
      runAll "1 + 1;;\n1 + true" `shouldSatisfy` either isTypeError (const False)

  describe "runtime errors" $ do
    it "division by zero" $
      runtimeErrorOf "10 / (5 - 5)" `shouldBe` Just (DivisionByZero (Loc "<test>" 1 4))

    it "modulo by zero" $
      runtimeErrorOf "1 mod 0" `shouldSatisfy` isDivByZero

    it "match failure reports the value" $
      runtimeErrorOf "head []" `shouldSatisfy` isMatchFailureOn "[]"

    it "comparing functions" $
      runtimeErrorOf "(fun x -> x) == (fun x -> x)" `shouldSatisfy` isCompareFunctions

    it "outputs before the error are still produced" $ do
      let result = runSource "<test>" "1 + 1;;\n1 / 0;;\n3" newSession
      length (resultOutputs result) `shouldBe` 1
      resultError result `shouldSatisfy` isJust

    it "renders runtime errors from the standard library with its source" $
      case evalLast "head []" of
        Left err -> renderError "<test>" "head []" err `shouldStartWith` "<stdlib>:"
        Right v -> expectationFailure ("expected an error, got " ++ v)
  where
    isDivByZero r = case r of
      Just (DivisionByZero _) -> True
      _ -> False
    isCompareFunctions r = case r of
      Just (CompareFunctions _) -> True
      _ -> False
    isMatchFailureOn shown r = case r of
      Just (MatchFailure _ s) -> s == shown
      _ -> False
    isTypeError err = case err of
      ErrType _ -> True
      _ -> False

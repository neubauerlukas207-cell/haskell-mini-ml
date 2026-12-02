module Main (main) where

import Test.Hspec (describe, hspec)

import qualified EvalSpec
import qualified InferSpec
import qualified ParserSpec
import qualified PropertySpec

main :: IO ()
main = hspec $ do
  describe "Parser" ParserSpec.spec
  describe "Type inference" InferSpec.spec
  describe "Evaluation" EvalSpec.spec
  describe "Properties" PropertySpec.spec

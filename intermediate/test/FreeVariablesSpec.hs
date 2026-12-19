module FreeVariablesSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Frontend.Ast (SourceSpan (..))
import Frontend.Lexer (alexScanTokens)
import Frontend.Parser (parse)
import Intermediate.FreeVariables
import Intermediate.MatchChecker (ExhaustiveTProgram (..), checkExhaustiveness)
import Intermediate.Type (ArgLabel (..), Type (..))
import Intermediate.TypeAnnotator (lowerAndInfer)
import Intermediate.TypedAst
import Test.Hspec

-- the captures of each function in the last top-level definition, outermost
-- first, for sources whose functions are directly nested in one another.
-- exhaustiveness isn't checked, since the analysis doesn't depend on it
capturesIn :: String -> Either String [Captures]
capturesIn src = do
  program <- alexScanTokens src >>= parse >>= lowerAndInfer
  let CapturedTProgram (TProgram defs) = annotateCaptures (ExhaustiveTProgram program)
  case last defs of
    TDefinitionExpr e -> Right (functions e)
    TDefinitionLet _ [TLetBinding _ e] -> Right (functions e)
    _ -> Left "the source must end with an expression or a single binding"
  where
    functions expression = case unlocatedExpr expression of
      TEFunction captures _ _ (TCase _ _ body :| _) -> captures : functions body
      TEFor _ _ _ _ body -> functions body
      TEMatch _ (TCase _ _ body :| _) -> functions body
      TELet _ [TLetBinding _ rhs] _ -> functions rhs
      _ -> []

-- the names captured by a function whose body is the given expression, which is
-- how we observe what the expression uses but doesn't bind. a, b and c are bound
-- outside the function, along with whatever the definitions bind
capturedAfter :: String -> String -> Either String [String]
capturedAfter definitions body = do
  captures <- capturesIn ("let a = 1;; let b = 2;; let c = 3;; " ++ definitions ++ "fun () -> (" ++ body ++ ")")
  case captures of
    outermost : _ -> Right (map fst outermost)
    [] -> Left "expected a function"

capturedBy :: String -> Either String [String]
capturedBy = capturedAfter ""

spec :: Spec
spec = do
  describe "functions" $ do
    it "preserves expression and pattern spans when annotating captures" $ do
      let source = "fun x -> x + 1"
      exhaustive <- either fail pure (alexScanTokens source >>= parse >>= lowerAndInfer >>= checkExhaustiveness)
      case annotateCaptures exhaustive of
        CapturedTProgram (TProgram [TDefinitionExpr fn]) ->
          case unlocatedExpr fn of
            TEFunction captures _ _ (TCase pat _ body :| []) -> do
              captures `shouldBe` []
              exprSpan fn `shouldBe` Just (SourceSpan (1, 1) (1, 15))
              patternSpan pat `shouldBe` Just (SourceSpan (1, 5) (1, 6))
              exprSpan body `shouldBe` Just (SourceSpan (1, 10) (1, 15))
            other -> expectationFailure ("expected a function, got " ++ show other)
        other -> expectationFailure ("expected one expression, got " ++ show other)
    it "does not include the parameter" $
      capturedBy "fun x -> x" `shouldBe` Right []
    it "includes a variable from outside" $
      capturedBy "fun x -> a" `shouldBe` Right ["a"]
    it "does not include any of several parameters" $
      capturedBy "fun x y -> x + y + a" `shouldBe` Right ["a"]
    it "includes variables used only by a nested function" $
      capturedBy "fun x -> fun y -> a + x + y" `shouldBe` Right ["a"]
    it "does not include a parameter that shadows an outer variable" $
      capturedBy "fun a -> a" `shouldBe` Right []
    it "lets an optional default see earlier parameters but not its own" $
      capturedBy "fun x ?(y = x + a) () -> y" `shouldBe` Right ["a"]
    it "does not let an optional default see the name it is the default of" $
      capturedBy "fun ?(a = a) () -> a" `shouldBe` Right ["a"]

  describe "let" $ do
    it "does not include the bound name in the body" $
      capturedBy "let x = a in x" `shouldBe` Right ["a"]
    it "does not let a right-hand side see the new name" $
      capturedBy "let a = a in a" `shouldBe` Right ["a"]
    it "does not let parallel right-hand sides see each other" $
      capturedBy "let a = b and b = a in c" `shouldBe` Right ["a", "b", "c"]
    it "lets a recursive right-hand side see its own name" $
      capturedBy "let rec f x = f x in f a" `shouldBe` Right ["a"]
    it "lets mutually recursive right-hand sides see each other" $
      capturedBy "let rec f x = g x and g y = f y in f b" `shouldBe` Right ["b"]
    it "only hides a name inside the let" $
      capturedBy "(let a = 1 in a) + a" `shouldBe` Right ["a"]

  describe "loops and control flow" $ do
    it "does not include the for loop variable in the body" $
      capturedBy "for i = a to b do print_endline (string_of_int (i + c)) done"
        `shouldBe` Right ["a", "b", "c"]
    it "does not let the for loop bounds see the loop variable" $
      capturedBy "for a = a to a do () done" `shouldBe` Right ["a"]
    it "includes every part of an if" $
      capturedBy "if a == 1 then b else c" `shouldBe` Right ["a", "b", "c"]
    it "includes both sides of a sequence and the parts of a while" $
      capturedAfter "let s = \"\";; " "while a == b do print_endline s done; c"
        `shouldBe` Right ["a", "b", "c", "s"]

  describe "patterns" $ do
    it "does not include names bound by a case in its guard or body" $
      capturedBy "match a with | x when x == b -> x | y -> y + c" `shouldBe` Right ["a", "b", "c"]
    it "only binds a name in its own case" $
      capturedBy "match 1 with | a -> a | _ -> a" `shouldBe` Right ["a"]
    it "handles function cases" $
      capturedBy "function | 0 -> a | n -> n" `shouldBe` Right ["a"]
    it "binds names from tuples, aliases and variants" $
      capturedBy "match (Some (1, 2), 3) with | ((Some (a, b) as c), _) -> (a, b, c) | _ -> (1, 2, None)"
        `shouldBe` Right []
    it "binds names from record fields" $
      capturedAfter "type r = { x : int; y : int };; " "fun { x; y = b } -> x + b + a" `shouldBe` Right ["a"]

  describe "data" $ do
    it "includes the elements of tuples, arrays and variants" $
      capturedBy "((a, Some b), [| c |])" `shouldBe` Right ["a", "b", "c"]
    it "includes record values but not field names" $
      capturedAfter "type r = { x : int; y : int };; " "fun p -> ({ p with x = a }, p.y, { x = b; y = c })"
        `shouldBe` Right ["a", "b", "c"]
    it "includes both sides of a field assignment" $
      capturedAfter "type r = { mutable x : int };; " "fun p -> p.x <- a" `shouldBe` Right ["a"]

  describe "captures" $ do
    it "are recorded with their types, for nested functions too" $
      capturesIn "let a = 1;; let s = \"s\";; fun x -> fun y -> print_endline s; a + x + y"
        `shouldBe` Right [[("a", TInt), ("s", TString)], [("a", TInt), ("s", TString), ("x", TInt)]]
    it "leave out predefined functions" $
      capturesIn "fun x -> print_endline (string_of_int (x + 1))" `shouldBe` Right [[]]
    it "include a predefined name that was redefined" $
      capturesIn "let print_endline = 1;; fun () -> print_endline"
        `shouldBe` Right [[("print_endline", TInt)]]
    it "include a for loop variable" $
      capturesIn "for i = 1 to 2 do let f = fun () -> i in () done" `shouldBe` Right [[("i", TInt)]]
    it "include a name bound by a pattern" $
      capturesIn "match (1, true) with | (n, b) -> fun () -> if b then n else 0"
        `shouldBe` Right [[("b", TBool), ("n", TInt)]]
    it "include a recursive function's own name" $
      capturesIn "let rec f x = f (x + 1) + 1" `shouldBe` Right [[("f", TArrow NoLabel TInt TInt)]]

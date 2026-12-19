module Main (main) where

import Backend.Jasmin (generateJasmin)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Frontend.Ast (Path (..))
import Frontend.Lexer (alexScanTokens)
import Frontend.Parser (parse)
import Frontend.Tokens (IntLiteral (IntLiteral), IntRepresentation (Unspecified))
import Intermediate.Builtin (BinaryOp (AddFloat), binarySignature, unarySignature)
import Intermediate.FreeVariables (annotateCaptures)
import Intermediate.MatchChecker (ExhaustiveTProgram (ExhaustiveTProgram), checkExhaustiveness)
import Intermediate.Type (Type (..))
import Intermediate.TypeAnnotator (lowerAndInfer)
import Intermediate.TypedAst
import Test.Hspec

main :: IO ()
main = hspec $ describe "generateJasmin" $ do
  it "accepts the output of the lexer, parser, and type annotator" $ do
    let generated =
          alexScanTokens "let x = 40;; let y = x + 2"
            >>= parse
            >>= lowerAndInfer
            >>= checkExhaustiveness
            >>= generateJasmin "example/Program" . annotateCaptures
    withCode generated $ \code -> do
      code `shouldContain` ".class public example/Program\n"
      code `shouldContain` "  .limit locals 5\n"
      code `shouldContain` "  lload 1\n  ldc2_w 2\n  ladd\n"

  it "counts two-slot operands and shares the stack height at a conditional join" $ do
    let condition = TEConstant (TConstBool False)
        choose = TEIf condition (double 1.5) (double 2.5)
        expression = TEBuiltin (Binary AddFloat (double 3) choose)
    withCode (generateExpressions [expression]) $ \code -> do
      code `shouldContain` "  .limit stack 4\n"
      code `shouldContain` "  ifeq L0\n  ldc2_w 1.5d\n  goto L1\nL0:\n  ldc2_w 2.5d\nL1:\n  dadd\n  pop2\n"

  it "evaluates parallel right-hand sides before bringing the new names into scope" $ do
    let variable name = TEVar TInt (Path Nothing name)
        bind name rhs = TLetBinding (TPVariable TInt name) rhs
        local = TELet False [bind "x" (integer 2), bind "y" (variable "x")] (variable "y")
        program = TProgram [TDefinitionLet False [bind "x" (integer 1)], TDefinitionExpr local, TDefinitionExpr (variable "x")]
    withCode (generate "Program" program) $ \code ->
      code `shouldContain` "  lstore 3\n  lload 1\n  lstore 5\n  lload 5\n  pop2\n  lload 1\n"

  it "quotes control characters, quotes, backslashes, and non-BMP characters" $ do
    let expression = TEConstant (TConstString "a\n\"\\\x1f642")
    withCode (generateExpressions [expression]) $ \code ->
      code `shouldContain` "  ldc \"a\\u000a\\\"\\\\\\ud83d\\ude42\"\n"

  it "returns a diagnostic for an unsupported expression" $ do
    let expression = TEArray TInt (integer 1 :| [])
    generateExpressions [expression] `shouldSatisfy` either (isInfixOf "nonempty arrays") (const False)

  it "locates an unsupported expression inside a binding" $
    compile "let r = if true then [|1|] else [||]"
      `shouldBe` Left "Jasmin backend does not support nonempty arrays at line 1, column 22 to line 1, column 27"

  it "rejects invalid class names before rendering" $
    generate "example//Program" (TProgram []) `shouldBe` Left "Invalid JVM class name \"example//Program\""

  it "rejects unqualified names that could be Jasmin keywords" $
    generate "return" (TProgram []) `shouldBe` Left "Invalid JVM class name \"return\""

  it "rejects methods that exceed the JVM code size limit" $ do
    let program = TProgram (replicate 17000 (TDefinitionExpr (integer 1)))
    generate "Program" program `shouldSatisfy` either (isInfixOf "65,535-byte code limit") (const False)

  it "rejects branch targets outside a signed 16-bit offset" $ do
    let skipped = TLetBinding (TPWildcard TInt) (integer 1)
        largeBranch = TELet False (replicate 9000 skipped) (TEConstant TConstUnit)
        expression = TEIf (TEConstant (TConstBool False)) largeBranch (TEConstant TConstUnit)
    generateExpressions [expression] `shouldSatisfy` either (isInfixOf "16-bit offset limit") (const False)

  -- lists are just another variant. We no longer need special treatment for them
  -- TODO: support variants
  -- it "allows a polymorphic empty list binding to be instantiated at another type" $ do
  --   let generated =
  --         alexScanTokens "let empty = [];; let copy = empty"
  --           >>= parse
  --           >>= lowerAndInfer
  --           >>= generateJasmin "Program"
  --   withCode generated $ \code ->
  --     code `shouldContain` "  aconst_null\n  astore 1\n  aload 1\n"

  it "allows a polymorphic empty array binding to be instantiated at another type" $ do
    let generated =
          alexScanTokens "let empty = [||];; let copy = empty"
            >>= parse
            >>= lowerAndInfer
            >>= checkExhaustiveness
            >>= generateJasmin "Program" . annotateCaptures
    withCode generated $ \code ->
      code `shouldContain` "  anewarray java/lang/Object\n  astore 1\n  aload 1\n"

  it "emits a class for each function, along with their base class" $ do
    let generated = compile "let f x = x + 1;; let g = fun y -> y;; let z = g (f 2)"
    fmap (map fst) generated `shouldBe` Right ["Program", "AbstractClosure$", "Program$0", "Program$1"]
    withCode generated $ \code -> do
      code `shouldContain` ".class public Program$0\n.super AbstractClosure$\n"
      code `shouldContain` "  invokevirtual AbstractClosure$/apply(Ljava/lang/Object;)Ljava/lang/Object;\n"

  it "boxes arguments and results at apply calls" $
    withCode (compile "let f x = x + 1;; let y = f 2") $ \code -> do
      code `shouldContain` "  aload 1\n  checkcast java/lang/Long\n  invokevirtual java/lang/Long/longValue()J\n  lstore 2\n"
      code `shouldContain` "  ldc2_w 2\n  invokestatic java/lang/Long/valueOf(J)Ljava/lang/Long;\n  invokevirtual"

  it "gives a closure a typed field for each capture, and fills it after creating it" $
    withCode (compile "let a = 1;; let f x = x + a") $ \code -> do
      code `shouldContain` ".field public c0_a J\n"
      code `shouldContain` "  invokespecial Program$0/<init>()V\n  dup\n  lload 1\n  putfield Program$0/c0_a J\n"
      code `shouldContain` "  aload 0\n  getfield Program$0/c0_a J\n  lstore 2\n"

  it "passes captures through the functions in between" $
    withCode (compile "let s = \"s\";; let f x = fun y -> print_endline s") $ \code -> do
      code `shouldContain` "  aload 0\n  getfield Program$0/c0_s Ljava/lang/String;\n  astore 2\n"
      code `shouldContain` "  aload 2\n  putfield Program$1/c0_s Ljava/lang/String;\n"

  it "creates and binds a recursive closure before filling it, so it can capture itself" $
    withCode (compile "let rec f x = f x") $ \code ->
      code `shouldContain` "  invokespecial Program$0/<init>()V\n  astore 1\n  aload 1\n  dup\n  aload 1\n  putfield Program$0/c0_f LAbstractClosure$;\n  pop\n"

  it "creates every closure of a recursive group before filling any of them" $
    withCode (compile "let rec f x = g x and g y = f y") $ \code -> do
      code `shouldContain` "  astore 1\n  new Program$1\n  dup\n  invokespecial Program$1/<init>()V\n  astore 2\n  aload 1\n"
      code `shouldContain` "  aload 2\n  putfield Program$0/c0_g LAbstractClosure$;\n"
      code `shouldContain` "  aload 1\n  putfield Program$1/c0_f LAbstractClosure$;\n"

  it "rejects recursive values other than functions" $
    compile "let rec x = 1" `shouldSatisfy` either (isInfixOf "other than functions") (const False)

  it "compares ints with a long comparison and a branch" $
    withCode (compile "let b = 1 < 2") $ \code ->
      code `shouldContain` "  lcmp\n  iflt L0\n  iconst_0\n  goto L1\nL0:\n  iconst_1\nL1:\n"

  it "treats nan as greater for < and as less for >" $ do
    withCode (compile "let b = 1.0 < 2.0") $ \code -> code `shouldContain` "  dcmpg\n  iflt"
    withCode (compile "let b = 1.0 > 2.0") $ \code -> code `shouldContain` "  dcmpl\n  ifgt"

  it "compares strings by value with = and by identity with ==" $ do
    withCode (compile "let b = \"a\" = \"b\"") $ \code -> code `shouldContain` "OCamlRuntime/compareStrings(Ljava/lang/String;Ljava/lang/String;)I\n  ifeq"
    withCode (compile "let b = \"a\" == \"b\"") $ \code -> code `shouldContain` "  if_acmpeq"

  it "compares polymorphic values at run time" $
    withCode (compile "let same x y = x = y;; let less x y = x < y") $ \code -> do
      code `shouldContain` "  invokestatic OCamlRuntime/equal(Ljava/lang/Object;Ljava/lang/Object;)Z\n"
      code `shouldContain` "  invokestatic OCamlRuntime/lessThan(Ljava/lang/Object;Ljava/lang/Object;)Z\n"

  it "skips the right operand of && and || when the left one decides" $ do
    withCode (compile "let b = true && false") $ \code ->
      code `shouldContain` "  iconst_1\n  ifeq L0\n  iconst_0\n  goto L1\nL0:\n  iconst_0\nL1:\n"
    withCode (compile "let b = false || true") $ \code ->
      code `shouldContain` "  iconst_0\n  ifne L0\n  iconst_1\n  goto L1\nL0:\n  iconst_1\nL1:\n"

  it "negates a boolean" $
    withCode (compile "let b = not true") $ \code ->
      code `shouldContain` "  iconst_1\n  iconst_1\n  ixor\n"

  it "turns a builtin used as a value into a curried function" $ do
    let generated = compile "let f = (&&)"
    fmap (map fst) generated `shouldBe` Right ["Program", "AbstractClosure$", "Program$1", "Program$0"]
    withCode generated $ \code ->
      code `shouldContain` ".field public c0_builtin_a Z\n"

  it "supports partially applying a builtin" $
    compile "let inc = (+) 1;; let x = inc 2" `shouldSatisfy` either (const False) (not . null)

  it "prefers a binding that shadows a builtin used as a value" $
    fmap (map fst) (compile "let not = 1;; let x = not") `shouldBe` Right ["Program"]

  it "marks float constants as doubles, so that Jasmin keeps their precision" $
    withCode (compile "let x = 0.1") $ \code -> code `shouldContain` "  ldc2_w 0.1d\n"

  it "calls the Java runtime for the awkward conversions" $
    withCode (compile "let x = string_of_float 1.0") $ \code ->
      code `shouldContain` "  invokestatic OCamlRuntime/stringOfFloat(D)Ljava/lang/String;\n"

  it "wraps the result of negating an int" $
    withCode (compile "let a = 1;; let x = -a") $ \code ->
      code `shouldContain` "  lneg\n  iconst_1\n  lshl\n  iconst_1\n  lshr\n"

  it "compiles every predefined function and operator" $ do
    let names =
          [name | op <- [minBound .. maxBound], let (name, _, _) = unarySignature op]
            ++ [name | op <- [minBound .. maxBound], let (name, operand, _) = binarySignature op, operand /= Nothing]
    mapM_ (\name -> compile ("let f = ( " ++ name ++ " )") `shouldSatisfy` either (const False) (not . null)) names

  it "compiles a () parameter without binding anything" $
    withCode (compile "let f () = 1;; let x = f ()") $ \code ->
      code `shouldContain` "  aload 1\n  pop\n  ldc2_w 1\n"

  it "compiles labeled parameters like positional ones" $
    compile "let f ~a ~b = a - b;; let x = f ~b:1 ~a:2" `shouldSatisfy` either (const False) (not . null)

  it "compiles optional parameters" $
    compile "let f ?(x = 1) () = x;; let y = f ()" `shouldSatisfy` either (const False) (not . null)

  it "gives no field to a captured unit" $
    withCode (compile "let u = ();; let f x = u") $ \code ->
      code `shouldNotContain` ".field"

  it "makes valid, distinct field names from OCaml names" $
    withCode (compile "let a' = 1;; let a_ = 2;; let f x = a' + a_") $ \code -> do
      code `shouldContain` ".field public c0_a_ J\n"
      code `shouldContain` ".field public c1_a_ J\n"

compile :: String -> Either String [(String, String)]
compile source =
  alexScanTokens source
    >>= parse
    >>= lowerAndInfer
    >>= checkExhaustiveness
    >>= generateJasmin "Program" . annotateCaptures

-- for trees that are built by hand
generate :: String -> TProgram () -> Either String [(String, String)]
generate name = generateJasmin name . annotateCaptures . ExhaustiveTProgram

generateExpressions :: [TExpr ()] -> Either String [(String, String)]
generateExpressions = generate "Program" . TProgram . map TDefinitionExpr

-- checks the code of every generated class together
withCode :: Either String [(String, String)] -> (String -> Expectation) -> Expectation
withCode result check = either expectationFailure (check . concatMap snd) result

integer :: Integer -> TExpr c
integer n = TEConstant (TConstInt (IntLiteral n Unspecified))

double :: Double -> TExpr c
double = TEConstant . TConstDouble

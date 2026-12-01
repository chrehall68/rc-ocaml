-- Predefined functions and operators, which are compiled inline when they are
-- fully applied, instead of being called like other functions.
module Backend.Jasmin.Builtin (emitBuiltin) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import qualified Data.Map.Strict as Map
import Frontend.Ast (Path (..))
import Intermediate.Type (Type (..), builtinTypeName)
import Intermediate.TypedAst

-- returns Nothing if this isn't the application of a builtin to all of its arguments.
emitBuiltin :: Compile -> Env -> TExpr Captures -> Maybe (Emit Code)
emitBuiltin compile env application = case application of
  -- make sure it's actually a call to the builtin and not to something
  -- shadowing the builtin
  TEApply result (TEApply _ (TEVar _ (Path Nothing name)) left) right
    | Map.notMember name env -> binaryBuiltin compile env name result left right
  TEApply result (TEVar _ (Path Nothing name)) argument
    | Map.notMember name env -> unaryBuiltin compile env name result argument
  _ -> Nothing

binaryBuiltin :: Compile -> Env -> String -> Type -> TExpr Captures -> TExpr Captures -> Maybe (Emit Code)
binaryBuiltin compile env name result left right
  | Just (ty, opcode) <- Map.lookup name arithmetic =
      returning ty $ emitArithmetic compile env ty opcode left right
  | Just comparison <- Map.lookup name comparisons =
      returning TBool $ emitComparison compile env comparison left right
  | name == "&&" = returning TBool $ emitAnd compile env left right
  | name == "||" = returning TBool $ emitOr compile env left right
  | otherwise = Nothing
  where
    returning ty emit = Just (requireType ty result >> emit)

unaryBuiltin :: Compile -> Env -> String -> Type -> TExpr Captures -> Maybe (Emit Code)
unaryBuiltin compile env name result argument
  | name == "not" = returning TBool $ emitNot compile env argument
  | name == "print_endline" = returning TUnit $ emitPrintLine compile env argument
  | Just (from, to, change, opcode) <- Map.lookup name conversions =
      returning to $ do
        code <- compile env from argument
        pure (code <> instruction change opcode)
  | otherwise = Nothing
  where
    returning ty emit = Just (requireType ty result >> emit)

-- the operand type, which is also the result type, and the instruction
arithmetic :: Map.Map String (Type, String)
arithmetic =
  Map.fromList
    [ ("+", (TInt, "ladd")),
      ("-", (TInt, "lsub")),
      ("*", (TInt, "lmul")),
      ("/", (TInt, "ldiv")),
      ("+.", (TFloat, "dadd")),
      ("-.", (TFloat, "dsub")),
      ("*.", (TFloat, "dmul")),
      ("/.", (TFloat, "ddiv"))
    ]

emitArithmetic :: Compile -> Env -> Type -> String -> TExpr Captures -> TExpr Captures -> Emit Code
emitArithmetic compile env ty opcode left right = do
  leftCode <- compile env ty left
  rightCode <- compile env ty right
  pure (leftCode <> rightCode <> instruction (-2) opcode <> normalizeInt ty)
  where
    -- OCaml ints are 63 bits, so wrap around by sign extending from bit 62
    normalizeInt TInt =
      instruction 1 "iconst_1"
        <> instruction (-1) "lshl"
        <> instruction 1 "iconst_1"
        <> instruction (-1) "lshr"
    normalizeInt _ = mempty

-- argument type, result type, change in stack height, and the instruction
conversions :: Map.Map String (Type, Type, Int, String)
conversions =
  Map.fromList
    [ ("string_of_int", (TInt, TString, -1, "invokestatic java/lang/Long/toString(J)Ljava/lang/String;")),
      ("string_of_bool", (TBool, TString, 0, "invokestatic java/lang/Boolean/toString(Z)Ljava/lang/String;")),
      ("float_of_int", (TInt, TFloat, 0, "l2d"))
    ]

emitPrintLine :: Compile -> Env -> TExpr Captures -> Emit Code
emitPrintLine compile env argument = do
  code <- compile env TString argument
  pure $
    instruction 1 "getstatic java/lang/System/out Ljava/io/PrintStream;"
      <> code
      <> instruction (-2) "invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V"

-- = and <> compare values, while == and != compare identities,
-- which only differs for strings, arrays and functions here.
data Comparison
  = Equal
  | NotEqual
  | Less
  | Greater
  | LessEqual
  | GreaterEqual
  | Same
  | NotSame
  deriving (Eq)

comparisons :: Map.Map String Comparison
comparisons =
  Map.fromList
    [ ("=", Equal),
      ("<>", NotEqual),
      ("<", Less),
      (">", Greater),
      ("<=", LessEqual),
      (">=", GreaterEqual),
      ("==", Same),
      ("!=", NotSame)
    ]

-- the suffix of the JVM instructions that branch when the comparison holds
condition :: Comparison -> String
condition comparison = case comparison of
  Equal -> "eq"
  NotEqual -> "ne"
  Less -> "lt"
  Greater -> "gt"
  LessEqual -> "le"
  GreaterEqual -> "ge"
  Same -> "eq"
  NotSame -> "ne"

-- Evaluate both operands, and leave a boolean on the stack.
emitComparison :: Compile -> Env -> Comparison -> TExpr Captures -> TExpr Captures -> Emit Code
emitComparison compile env comparison left right = do
  let ty = exprType left
  leftCode <- compile env ty left
  rightCode <- compile env ty right
  let operands = leftCode <> rightCode
  case ty of
    -- there is only one unit value, so the result doesn't depend on the operands
    TUnit -> do
      let holds = comparison `elem` [Equal, LessEqual, GreaterEqual, Same]
      pure (operands <> instruction 1 (if holds then "iconst_1" else "iconst_0"))
    TInt -> branch (operands <> instruction (-3) "lcmp") (-1) ("if" ++ condition comparison)
    TBool -> branch operands (-2) ("if_icmp" ++ condition comparison)
    TChar -> branch operands (-2) ("if_icmp" ++ condition comparison)
    -- every comparison with nan is false, except for <> and !=. The two
    -- instructions differ in whether nan counts as greater or less.
    TFloat -> do
      let compareFloats = if comparison `elem` [Less, LessEqual] then "dcmpg" else "dcmpl"
      branch (operands <> instruction (-3) compareFloats) (-1) ("if" ++ condition comparison)
    TString
      | identity -> branch operands (-2) ("if_acmp" ++ condition comparison)
      | otherwise -> do
          let compareTo = instruction (-1) "invokevirtual java/lang/String/compareTo(Ljava/lang/String;)I"
          branch (operands <> compareTo) (-1) ("if" ++ condition comparison)
    TArrow {} | identity -> branch operands (-2) ("if_acmp" ++ condition comparison)
    TCon name [_]
      | identity && name == builtinTypeName "array" -> branch operands (-2) ("if_acmp" ++ condition comparison)
    -- this includes polymorphic operands, whose type isn't known here
    _ -> reject ("comparing values of type " ++ show ty)
  where
    identity = comparison `elem` [Same, NotSame]

-- turn a conditional jump, which pops some operands, into a boolean
branch :: Code -> Int -> String -> Emit Code
branch operands change jump = do
  true <- freshLabel
  end <- freshLabel
  pure $
    operands
      <> instruction change (jump ++ " " ++ true)
      <> alternatives
        (instruction 1 "iconst_0" <> instruction 0 ("goto " ++ end))
        (label true <> instruction 1 "iconst_1")
      <> label end

-- Boolean operators

emitAnd :: Compile -> Env -> TExpr Captures -> TExpr Captures -> Emit Code
emitAnd = shortCircuit "ifeq" "iconst_0"

emitOr :: Compile -> Env -> TExpr Captures -> TExpr Captures -> Emit Code
emitOr = shortCircuit "ifne" "iconst_1"

-- boolean operators && and || short circuit, meaning that the right
-- operand shouldn't get evaluated if left succeeds
shortCircuit :: String -> String -> Compile -> Env -> TExpr Captures -> TExpr Captures -> Emit Code
shortCircuit jump decided compile env left right = do
  leftCode <- compile env TBool left
  rightCode <- compile env TBool right
  skip <- freshLabel
  end <- freshLabel
  pure $
    leftCode
      <> instruction (-1) (jump ++ " " ++ skip)
      <> alternatives
        (rightCode <> instruction 0 ("goto " ++ end))
        (label skip <> instruction 1 decided)
      <> label end

-- booleans are 0 or 1, so flipping the lowest bit negates them
emitNot :: Compile -> Env -> TExpr Captures -> Emit Code
emitNot compile env argument = do
  argumentCode <- compile env TBool argument
  pure (argumentCode <> instruction 1 "iconst_1" <> instruction (-1) "ixor")

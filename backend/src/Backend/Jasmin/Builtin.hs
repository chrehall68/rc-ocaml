-- Predefined functions and operators, which are compiled inline when they are
-- fully applied, instead of being called like other functions.
module Backend.Jasmin.Builtin (emitBuiltin) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import qualified Intermediate.Builtin as Op
import Intermediate.Type (Type (..), builtinTypeName)
import Intermediate.TypedAst

emitBuiltin :: Compile -> Env -> Builtin (TExpr Captures) -> Emit Code
emitBuiltin compile env builtin = case builtin of
  Unary op argument -> emitUnary compile env op argument
  Binary op left right -> emitBinary compile env op left right

emitUnary :: Compile -> Env -> Op.UnaryOp -> TExpr Captures -> Emit Code
emitUnary compile env op argument = case op of
  Op.Not -> emitNot compile env argument
  Op.PrintLine -> emitPrintLine compile env argument
  Op.StringOfInt -> convert (-1) "invokestatic java/lang/Long/toString(J)Ljava/lang/String;"
  Op.StringOfBool -> convert 0 "invokestatic java/lang/Boolean/toString(Z)Ljava/lang/String;"
  Op.FloatOfInt -> convert 0 "l2d"
  -- negating the smallest int overflows, so it needs to wrap like arithmetic
  Op.Negate -> apply (instruction 0 "lneg" <> normalizeInt TInt)
  Op.Identity -> apply mempty
  Op.NegateFloat -> convert 0 "dneg"
  Op.IdentityFloat -> apply mempty
  Op.StringOfFloat -> runtime (-1) "stringOfFloat(D)Ljava/lang/String;"
  Op.IntOfString -> runtime 1 "intOfString(Ljava/lang/String;)J"
  Op.IntOfFloat -> apply (instruction 0 "d2l" <> normalizeInt TInt)
  Op.FloatOfString -> runtime 1 "floatOfString(Ljava/lang/String;)D"
  Op.BoolOfString -> runtime 0 "boolOfString(Ljava/lang/String;)Z"
  -- the unit argument leaves nothing on the stack
  Op.ReadLine -> runtime 1 "readLine()Ljava/lang/String;"
  where
    (_, argumentType, _) = Op.unarySignature op
    -- run the code on the argument
    apply after = do
      code <- compile env argumentType argument
      pure (code <> after)
    -- change is the change in stack height from the instruction
    convert change opcode = apply (instruction change opcode)
    -- call a method of runtime/OCamlRuntime.java
    runtime change signature = convert change ("invokestatic OCamlRuntime/" ++ signature)

emitBinary :: Compile -> Env -> Op.BinaryOp -> TExpr Captures -> TExpr Captures -> Emit Code
emitBinary compile env op left right = case op of
  Op.Add -> arithmetic TInt "ladd"
  Op.Subtract -> arithmetic TInt "lsub"
  Op.Multiply -> arithmetic TInt "lmul"
  Op.Divide -> arithmetic TInt "ldiv"
  Op.AddFloat -> arithmetic TFloat "dadd"
  Op.SubtractFloat -> arithmetic TFloat "dsub"
  Op.MultiplyFloat -> arithmetic TFloat "dmul"
  Op.DivideFloat -> arithmetic TFloat "ddiv"
  Op.Equal -> comparison Equal
  Op.NotEqual -> comparison NotEqual
  Op.Less -> comparison Less
  Op.Greater -> comparison Greater
  Op.LessEqual -> comparison LessEqual
  Op.GreaterEqual -> comparison GreaterEqual
  Op.Same -> comparison Same
  Op.NotSame -> comparison NotSame
  Op.And -> emitAnd compile env left right
  Op.Or -> emitOr compile env left right
  Op.Modulo -> arithmetic TInt "lrem"
  Op.Xor -> arithmetic TInt "lxor"
  where
    arithmetic ty opcode = emitArithmetic compile env ty opcode left right
    comparison how = emitComparison compile env how left right

emitArithmetic :: Compile -> Env -> Type -> String -> TExpr Captures -> TExpr Captures -> Emit Code
emitArithmetic compile env ty opcode left right = do
  leftCode <- compile env ty left
  rightCode <- compile env ty right
  pure (leftCode <> rightCode <> instruction (-2) opcode <> normalizeInt ty)

-- OCaml ints are 63 bits, so wrap around by sign extending from bit 62
normalizeInt :: Type -> Code
normalizeInt TInt =
  instruction 1 "iconst_1"
    <> instruction (-1) "lshl"
    <> instruction 1 "iconst_1"
    <> instruction (-1) "lshr"
normalizeInt _ = mempty

emitPrintLine :: Compile -> Env -> TExpr Captures -> Emit Code
emitPrintLine compile env argument = do
  code <- compile env TString argument
  pure $
    instruction 1 "getstatic java/lang/System/out Ljava/io/PrintStream;"
      <> code
      <> instruction (-2) "invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V"

-- = and <> compare values, while == and != compare identities,
-- which only differs for strings, arrays and functions here. Types that can't be
-- compared inline are handled by runtime/OCamlRuntime.java.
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

-- the method of the runtime that does the comparison on objects
runtimeMethod :: Comparison -> String
runtimeMethod comparison = case comparison of
  Equal -> "equal"
  NotEqual -> "notEqual"
  Less -> "lessThan"
  Greater -> "greaterThan"
  LessEqual -> "lessOrEqual"
  GreaterEqual -> "greaterOrEqual"
  Same -> "same"
  NotSame -> "notSame"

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
          let compareTo = instruction (-1) "invokestatic OCamlRuntime/compareStrings(Ljava/lang/String;Ljava/lang/String;)I"
          branch (operands <> compareTo) (-1) ("if" ++ condition comparison)
    TArrow {} | identity -> branch operands (-2) ("if_acmp" ++ condition comparison)
    TCon name [_]
      | identity && name == builtinTypeName "array" -> branch operands (-2) ("if_acmp" ++ condition comparison)
    -- this includes polymorphic operands, whose type isn't known here. All of
    -- these types are objects already, so they don't need boxing.
    _ -> do
      let signature = runtimeMethod comparison ++ "(Ljava/lang/Object;Ljava/lang/Object;)Z"
      pure (operands <> instruction (-1) ("invokestatic OCamlRuntime/" ++ signature))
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

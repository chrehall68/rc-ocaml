-- | The predefined functions and operators: what they're called and what types
-- they have.
module Intermediate.Builtin
  ( UnaryOp (..),
    BinaryOp (..),
    BuiltinOp (..),
    unarySignature,
    binarySignature,
  )
where

import Intermediate.Type (Type (..))

data UnaryOp
  = -- ~- and friends, which is what -x desugars to
    Negate
  | Identity
  | NegateFloat
  | IdentityFloat
  | Not
  | StringOfInt
  | StringOfBool
  | StringOfFloat
  | IntOfString
  | IntOfFloat
  | FloatOfString
  | FloatOfInt
  | BoolOfString
  | PrintLine
  | ReadLine
  deriving (Show, Eq, Enum, Bounded)

data BinaryOp
  = Add
  | Subtract
  | Multiply
  | Divide
  | Modulo
  | Xor
  | AddFloat
  | SubtractFloat
  | MultiplyFloat
  | DivideFloat
  | Equal
  | NotEqual
  | Less
  | Greater
  | LessEqual
  | GreaterEqual
  | Same
  | NotSame
  | And
  | Or
  deriving (Show, Eq, Enum, Bounded)

data BuiltinOp = UnaryBuiltin UnaryOp | BinaryBuiltin BinaryOp
  deriving (Show, Eq)

-- name, argument type, result type
-- TODO: do we need anything for chars?
unarySignature :: UnaryOp -> (String, Type, Type)
unarySignature op = case op of
  Negate -> ("~-", TInt, TInt)
  Identity -> ("~+", TInt, TInt)
  NegateFloat -> ("~-.", TFloat, TFloat)
  IdentityFloat -> ("~+.", TFloat, TFloat)
  Not -> ("not", TBool, TBool)
  StringOfInt -> ("string_of_int", TInt, TString)
  StringOfBool -> ("string_of_bool", TBool, TString)
  StringOfFloat -> ("string_of_float", TFloat, TString)
  IntOfString -> ("int_of_string", TString, TInt)
  IntOfFloat -> ("int_of_float", TFloat, TInt)
  FloatOfString -> ("float_of_string", TString, TFloat)
  FloatOfInt -> ("float_of_int", TInt, TFloat)
  BoolOfString -> ("bool_of_string", TString, TBool)
  PrintLine -> ("print_endline", TString, TUnit)
  ReadLine -> ("read_line", TUnit, TString)

-- name, operand type, result type
-- an operand type of Nothing means any type, as long as both operands share it
binarySignature :: BinaryOp -> (String, Maybe Type, Type)
binarySignature op = case op of
  Add -> ("+", Just TInt, TInt)
  Subtract -> ("-", Just TInt, TInt)
  Multiply -> ("*", Just TInt, TInt)
  Divide -> ("/", Just TInt, TInt)
  Modulo -> ("mod", Just TInt, TInt)
  Xor -> ("lxor", Just TInt, TInt)
  AddFloat -> ("+.", Just TFloat, TFloat)
  SubtractFloat -> ("-.", Just TFloat, TFloat)
  MultiplyFloat -> ("*.", Just TFloat, TFloat)
  DivideFloat -> ("/.", Just TFloat, TFloat)
  Equal -> ("=", Nothing, TBool)
  NotEqual -> ("<>", Nothing, TBool)
  Less -> ("<", Nothing, TBool)
  Greater -> (">", Nothing, TBool)
  LessEqual -> ("<=", Nothing, TBool)
  GreaterEqual -> (">=", Nothing, TBool)
  Same -> ("==", Nothing, TBool)
  NotSame -> ("!=", Nothing, TBool)
  And -> ("&&", Just TBool, TBool)
  Or -> ("||", Just TBool, TBool)

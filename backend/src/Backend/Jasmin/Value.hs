-- Code that creates values which don't depend on any other expressions.
module Backend.Jasmin.Value (emitConstant, emitObject, fieldIndex) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Control.Monad (when)
import Control.Monad.State.Strict (lift)
import Data.Char (ord)
import Data.List (elemIndex)
import Frontend.Ast (Path (..))
import Frontend.Tokens (IntLiteral (IntLiteral), IntRepresentation (Unspecified))
import Intermediate.SymbolTable (ConstructorInfo (..), FieldInfo (..))
import Intermediate.TypedAst
import Numeric (showHex)

-- Create an OCamlObject, where each of the fields leaves one object on the stack
emitObject :: Int -> [Emit Code] -> Emit Code
emitObject variantId fields = do
  assignments <- mapM assign (zip [0 ..] fields)
  pure $
    instruction 1 "new OCamlObject"
      <> instruction 1 "dup"
      -- the constructor takes the variantId first, then the fields
      <> instruction 1 ("ldc " ++ show variantId)
      <> instruction 1 ("ldc " ++ show (length fields))
      <> instruction 0 "anewarray java/lang/Object"
      <> mconcat assignments
      <> instruction (-3) "invokespecial OCamlObject/<init>(I[Ljava/lang/Object;)V"
  where
    -- the array is on top of the stack, and stays there
    assign (index, field) = do
      fieldCode <- field
      pure $
        instruction 1 "dup"
          <> instruction 1 ("ldc " ++ show (index :: Int))
          <> fieldCode
          <> instruction (-3) "aastore"

-- where the field is in the record's array of fields
fieldIndex :: FieldInfo -> Path -> Int
fieldIndex info (Path _ name) = case elemIndex name (recordFields info) of
  Just index -> index
  Nothing -> error ("field not in its record: " ++ name)

emitConstant :: TConstant -> Emit Code
emitConstant constant = case constant of
  TConstInt (IntLiteral number Unspecified) -> do
    let n = toInteger number
    when (n < negate (2 ^ (62 :: Int)) || n >= 2 ^ (62 :: Int)) $
      lift (Left ("Integer outside signed 63-bit range: " ++ show n))
    literal 2 (show n) -- we don't actually need the L part
  TConstInt _ -> reject "integer literals with an explicit size suffix"
  TConstDouble number
    | isNaN number -> pure (floatingDivision "dconst_0" "dconst_0")
    | isInfinite number ->
        pure (floatingDivision "dconst_1" "dconst_0" <> if number < 0 then instruction 0 "dneg" else mempty)
    -- without the d, Jasmin reads the number at float precision
    | otherwise -> literal 2 (show number ++ "d")
  TConstChar character
    | ord character <= 255 -> literal 1 (show (ord character))
    | otherwise -> reject "character literals outside the OCaml byte range"
  TConstString value -> do
    let (size, quoted) = jasminString value
    when (size > 65535) $ lift (Left "String literal exceeds the JVM constant pool entry limit")
    literal 1 quoted
  TConstBool boolean ->
    pure (instruction 1 (if boolean then "iconst_1" else "iconst_0"))
  TConstUnit -> pure mempty
  -- ConstantList -> case ty of
  --   TCon "list" [_] -> pure (instruction 1 "aconst_null")
  --   _ -> reject ("empty list with type " ++ show ty)
  TConstEmptyArray _ -> pure (instruction 1 "iconst_0" <> instruction 0 "anewarray java/lang/Object")
  -- constant constructors have no fields
  TConstVariant info _ -> emitObject (constructorTag info) []
  where
    literal slots operand = do
      let opcode = if slots == 2 then "ldc2_w " else "ldc "
      pure (instruction slots (opcode ++ operand))
    floatingDivision numerator denominator =
      instruction 2 numerator <> instruction 2 denominator <> instruction (-2) "ddiv"

-- Jasmin reads Unicode escapes as UTF-16 code units. The size check uses
-- the modified UTF-8 byte count used by the JVM's CONSTANT_Utf8 entries.
jasminString :: String -> (Int, String)
jasminString value = (sum (map bytes value), '"' : concatMap escape value ++ "\"")
  where
    bytes c
      | ord c > 0xffff = 6
      | ord c > 0x7ff = 3
      | ord c > 0x7f || c == '\0' = 2
      | otherwise = 1
    escape c
      | c == '"' = "\\\""
      | c == '\\' = "\\\\"
      | c >= ' ' && c <= '~' = [c]
      | ord c <= 0xffff = unicode (ord c)
      | otherwise =
          let (high, low) = (ord c - 0x10000) `divMod` 0x400
           in unicode (0xd800 + high) ++ unicode (0xdc00 + low)
    unicode n = let digits = showHex n "" in "\\u" ++ replicate (4 - length digits) '0' ++ digits

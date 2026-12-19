-- Testing a value against a pattern, and binding the names of the pattern to the
-- parts of the value.
module Backend.Jasmin.Pattern (bindPattern) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Backend.Jasmin.Value
import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import Intermediate.SymbolTable (ConstructorInfo (..))
import Intermediate.Type (Type)
import Intermediate.TypedAst

-- Consume the boxed value on top of the stack, adding the names that the pattern
-- binds to the environment. If the value doesn't match, jump to the failure
-- label. Without one, the value must be known to match, so nothing is tested.
--
-- The stack is the same at every jump as it is after the value is consumed,
-- since parts of the value are kept in locals while they're being matched.
bindPattern :: Maybe String -> Env -> TPattern -> Emit (Env, Code)
bindPattern failure env pat = case pat of
  TPLocated location inner -> emitAt (Just location) (bindPattern failure env inner)
  TPVariable ty name -> bindName env ty name
  TPWildcard _ -> pure (env, discarded)
  TPConstant constant -> case failure of
    Nothing -> pure (env, discarded)
    Just target -> do
      code <- testConstant target constant
      pure (env, code)
  TPAlias inner name -> do
    (named, nameCode) <- bindName env (patternType inner) name
    (newEnv, innerCode) <- bindPattern failure named inner
    pure (newEnv, instruction 1 "dup" <> nameCode <> innerCode)
  TPTuple first second rest -> do
    fields <- freshTemporary
    (newEnv, elementsCode) <- foldM (element fields) (env, mempty) (zip [0 ..] (first : second : rest))
    pure (newEnv, loadFields <> access "store" (-1) fields <> elementsCode)
  -- a record is matched like a tuple, but only the fields that are given
  TPRecord _ info given -> do
    fields <- freshTemporary
    let indexed = [(fieldIndex info path, fieldPattern) | (path, fieldPattern) <- given]
    (newEnv, elementsCode) <- foldM (element fields) (env, mempty) indexed
    pure (newEnv, loadFields <> access "store" (-1) fields <> elementsCode)
  TPVariant _ info inner -> do
    object <- freshTemporary
    let load = access "load" 1 object
        test = case failure of
          Just target -> load <> testTag target info
          Nothing -> mempty
    (newEnv, innerCode) <- bindPattern failure env inner
    pure
      ( newEnv,
        instruction 0 "checkcast OCamlObject"
          <> access "store" (-1) object
          <> test
          -- the argument is the only field
          <> load
          <> loadFields
          <> loadElement 0
          <> innerCode
      )
  _ -> reject "array, lazy, exception or polymorphic variant patterns"
  where
    discarded = instruction (-1) "pop"
    element fields (current, code) (index, elementPattern) = case unlocatedPattern elementPattern of
      TPWildcard _ -> pure (current, code)
      _ -> do
        (newEnv, elementCode) <- bindPattern failure current elementPattern
        pure (newEnv, code <> access "load" 1 fields <> loadElement index <> elementCode)
    -- replace the object on top of the stack with its fields
    loadFields =
      instruction 0 "checkcast OCamlObject"
        <> instruction 0 "getfield OCamlObject/fields [Ljava/lang/Object;"
    -- replace the array on top of the stack with one of its elements
    loadElement :: Int -> Code
    loadElement index = instruction 1 ("ldc " ++ show index) <> instruction (-1) "aaload"

bindName :: Env -> Type -> String -> Emit (Env, Code)
bindName env ty name = do
  local <- freshLocal ty
  unboxCode <- unbox ty
  pure (Map.insert name local env, unboxCode <> access "store" (-1) local)

-- consume the object on top of the stack, jumping if it was built by another
-- constructor
testTag :: String -> ConstructorInfo -> Code
testTag failure info =
  instruction 0 "getfield OCamlObject/variantId I"
    <> instruction 1 ("ldc " ++ show (constructorTag info))
    <> instruction (-2) ("if_icmpne " ++ failure)

-- consume the boxed value on top of the stack, jumping if it isn't the constant
testConstant :: String -> TConstant -> Emit Code
testConstant failure constant = case constant of
  -- there is only one unit value
  TConstUnit -> pure (instruction (-1) "pop")
  TConstVariant info _ -> pure (instruction 0 "checkcast OCamlObject" <> testTag failure info)
  TConstEmptyArray _ -> do
    unboxCode <- unbox (constantType constant)
    pure (unboxCode <> instruction 0 "arraylength" <> instruction (-1) ("ifne " ++ failure))
  _ -> do
    unboxCode <- unbox (constantType constant)
    expected <- emitConstant constant
    pure (unboxCode <> expected <> compareWith)
  where
    compareWith = case constant of
      TConstInt _ -> instruction (-3) "lcmp" <> jump "ifne"
      TConstDouble _ -> instruction (-3) "dcmpl" <> jump "ifne"
      TConstString _ ->
        instruction (-1) "invokevirtual java/lang/String/equals(Ljava/lang/Object;)Z" <> jump "ifeq"
      -- bools and chars are ints on the JVM
      _ -> instruction (-2) ("if_icmpne " ++ failure)
    jump opcode = instruction (-1) (opcode ++ " " ++ failure)

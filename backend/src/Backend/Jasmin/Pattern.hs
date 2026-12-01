-- Binding the names of a pattern to the parts of a value.
module Backend.Jasmin.Pattern (bindPattern) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import Intermediate.Type (Type)
import Intermediate.TypedAst

-- Consume the boxed value on top of the stack, adding the names that the pattern
-- binds to the environment. Only patterns that match every value of their type
-- are supported, so nothing has to be tested.
bindPattern :: Env -> TPattern -> Emit (Env, Code)
bindPattern env pat = case pat of
  TPVariable ty name -> bindName env ty name
  TPWildcard _ -> pure (env, instruction (-1) "pop")
  -- there is only one unit value
  TPConstant TConstUnit -> pure (env, instruction (-1) "pop")
  TPAlias inner name -> do
    (named, nameCode) <- bindName env (patternType inner) name
    (newEnv, innerCode) <- bindPattern named inner
    pure (newEnv, instruction 1 "dup" <> nameCode <> innerCode)
  TPTuple first second rest -> do
    (newEnv, elementsCode) <- foldM element (env, mempty) (zip [0 ..] (first : second : rest))
    let fieldsCode =
          instruction 0 "checkcast OCamlObject"
            <> instruction 0 "getfield OCamlObject/fields [Ljava/lang/Object;"
    pure (newEnv, fieldsCode <> elementsCode <> instruction (-1) "pop")
  _ -> reject "patterns that can fail to match, or record patterns"
  where
    -- load one element of the array on top of the stack, and bind it
    element (current, code) (index, elementPattern) = do
      (newEnv, elementCode) <- bindPattern current elementPattern
      let load =
            instruction 1 "dup"
              <> instruction 1 ("ldc " ++ show (index :: Int))
              <> instruction (-1) "aaload"
      pure (newEnv, code <> load <> elementCode)

bindName :: Env -> Type -> String -> Emit (Env, Code)
bindName env ty name = do
  local <- freshLocal ty
  unboxCode <- unbox ty
  pure (Map.insert name local env, unboxCode <> access "store" (-1) local)

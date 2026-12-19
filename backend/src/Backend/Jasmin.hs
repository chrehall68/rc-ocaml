module Backend.Jasmin (generateJasmin) where

import Backend.Jasmin.Builtin
import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Backend.Jasmin.Function
import Backend.Jasmin.Match
import Backend.Jasmin.Pattern
import Backend.Jasmin.Value
import Control.Monad (foldM, unless)
import Control.Monad.State.Strict (runStateT)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Frontend.Ast (Path (..))
import Intermediate.FreeVariables (CapturedTProgram (..))
import Intermediate.SymbolTable (ConstructorInfo (..), FieldInfo (..))
import Intermediate.Type (Type (..))
import Intermediate.TypedAst

-- | Emit Jasmin classes as (class name, source) pairs. The first is the main
-- class, with a static main method. The class name uses JVM internal form (for
-- example, "example/Program"). Start an unqualified class name with an
-- uppercase letter, '_' or '$' to avoid Jasmin keywords. Top-level definitions
-- run in order, and their bindings are local to main.
--
-- Each function becomes its own class, named after the main class (for example,
-- "Program$0"), which extends the shared "AbstractClosure$" class and has a field
-- for each variable it captures. Arguments and results are boxed only when they
-- cross an apply call.
generateJasmin :: String -> CapturedTProgram -> Either String [(String, String)]
generateJasmin className (CapturedTProgram (TProgram definitions)) = do
  unless (validClassName className) $ Left ("Invalid JVM class name " ++ show className)
  ((_, code), finalState) <- runStateT (foldM emitDefinition (Map.empty, mempty) definitions) (Supply className 1 0 0 [] Nothing)
  mainMethod <- method "public static main([Ljava/lang/String;)V" (nextLocal finalState) code "return"
  let mainClass = unlines ([".class public " ++ className, ".super java/lang/Object", ""] ++ mainMethod)
      functions = closures finalState
      -- the base class is only needed when there is a function to extend it
      support = [(closureBase, baseClass closureBase) | not (null functions)]
  pure ((className, mainClass) : support ++ reverse functions)

validClassName :: String -> Bool
validClassName = validPart False
  where
    validPart qualified name = case break (== '/') name of
      ([], _) -> False
      (first : rest, suffix) ->
        identifierStart first
          && all (\c -> identifierStart c || isDigit c) rest
          && case suffix of
            [] -> qualified || not (isAsciiLower first)
            _ : remaining -> validPart True remaining
    identifierStart c = isAsciiLower c || isAsciiUpper c || c == '_' || c == '$'

emitDefinition :: (Env, Code) -> TDefinition Captures -> Emit (Env, Code)
emitDefinition (env, code) definition = case definition of
  TDefinitionType _ -> pure (env, code)
  TDefinitionLet recursive bindings -> do
    (newEnv, bindingCode) <- emitBindings env recursive bindings
    pure (newEnv, code <> bindingCode)
  TDefinitionExpr expression -> do
    expressionCode <- emitDiscarded env expression
    pure (env, code <> expressionCode)

emitBindings :: Env -> Bool -> [TLetBinding Captures] -> Emit (Env, Code)
emitBindings env True bindings = emitRecursiveBindings env bindings
emitBindings env False bindings =
  -- A parallel let group evaluates its RHSs in the original environment.
  foldM bind (env, mempty) bindings
  where
    bind (newEnv, code) (TLetBinding pat rhs) = case unlocatedPattern pat of
      TPVariable ty name -> do
        rhsCode <- emitExpr env rhs
        local <- freshLocal ty
        pure (Map.insert name local newEnv, code <> rhsCode <> access "store" (-1) local)
      TPWildcard _ -> do
        rhsCode <- emitDiscarded env rhs
        pure (newEnv, code <> rhsCode)
      _ -> do
        rhsCode <- emitExpr env rhs
        boxCode <- box (exprType rhs)
        (boundEnv, patternCode) <- bindPattern Nothing newEnv pat
        pure (boundEnv, code <> rhsCode <> boxCode <> patternCode)

emitRecursiveBindings :: Env -> [TLetBinding Captures] -> Emit (Env, Code)
emitRecursiveBindings env bindings = do
  -- recursive functions can capture themselves and each other, so we create every
  -- closure first, then populate their (potentially recursive) references
  created <- mapM create bindings
  let newEnv = Map.union (Map.fromList [(name, local) | (name, local, _, _) <- created]) env
  fillCode <- mapM (fill newEnv) created
  pure (newEnv, mconcat [code | (_, _, _, code) <- created] <> mconcat fillCode)
  where
    create (TLetBinding pat rhs) = case unlocatedPattern pat of
      TPVariable ty name -> do
        closure <- emitAt (exprSpan rhs) $ case unlocatedExpr rhs of
          TEFunction {} -> emitClosure rhs
          -- TODO: ugh we need to reject these somehow in our intermediate tier
          _ -> reject "recursive bindings of values other than functions"
        local <- freshLocal ty
        pure (name, local, closure, createClosure closure <> access "store" (-1) local)
      _ -> reject "destructuring bindings"
    fill newEnv (_, local, closure, _) = do
      code <- fillClosure newEnv closure
      pure (access "load" 1 local <> code <> instruction (-1) "pop")

-- emit the class for a function expression
emitClosure :: TExpr Captures -> Emit Closure
emitClosure function = emitAt (exprSpan function) $ case unlocatedExpr function of
  -- labels only matter for matching up arguments, which has already happened
  TEFunction captures _ _ cases@(TCase _ _ body :| _) ->
    emitFunction emitExpr captures (exprType body) cases
  _ -> reject "closures for expressions other than functions"

emitDiscarded :: Env -> TExpr Captures -> Emit Code
emitDiscarded env expression = do
  code <- emitExpr env expression
  valueKind <- kind (exprType expression)
  pure (code <> discard valueKind)

emitExpr :: Env -> TExpr Captures -> Emit Code
emitExpr env expression = case expression of
  TELocated location inner -> emitAt (Just location) (emitExpr env inner)
  TEConstant constant -> emitConstant constant
  TEVar _ (Path Nothing name) -> case Map.lookup name env of
    Just local -> pure (access "load" 1 local)
    Nothing -> reject ("unbound value " ++ show name)
  TEVar _ _ -> reject "module-qualified values"
  TEBuiltin builtin -> emitBuiltin emitExpr env builtin
  TEApply result function argument -> emitCall emitExpr env result function argument
  TELet recursive bindings body -> do
    (newEnv, bindingsCode) <- emitBindings env recursive bindings
    bodyCode <- emitExpr newEnv body
    pure (bindingsCode <> bodyCode)
  TESequence first second ->
    (<>) <$> emitDiscarded env first <*> emitExpr env second
  TEIf condition yes no -> do
    elseLabel <- freshLabel
    endLabel <- freshLabel
    test <- emitExpr env condition
    yesCode <- emitExpr env yes
    noCode <- emitExpr env no
    pure $
      test
        <> instruction (-1) ("ifeq " ++ elseLabel)
        <> alternatives (yesCode <> instruction 0 ("goto " ++ endLabel)) (label elseLabel <> noCode)
        <> label endLabel
  TEWhile condition body -> do
    start <- freshLabel
    end <- freshLabel
    test <- emitExpr env condition
    bodyCode <- emitExpr env body
    pure $
      label start
        <> test
        <> instruction (-1) ("ifeq " ++ end)
        <> bodyCode
        <> instruction 0 ("goto " ++ start)
        <> label end
  TEFor name first lastValue increasing body -> do
    startCode <- emitExpr env first
    endCode <- emitExpr env lastValue
    counter <- freshLocal TInt
    bound <- freshLocal TInt
    start <- freshLabel
    end <- freshLabel
    bodyCode <- emitExpr (Map.insert name counter env) body
    let store = access "store" (-1)
        load = access "load" 1
        compareBounds = load counter <> load bound <> instruction (-3) "lcmp"
        outOfRange = if increasing then "ifgt " else "iflt "
        update = if increasing then "ladd" else "lsub"
    pure $
      startCode
        <> store counter
        <> endCode
        <> store bound
        <> compareBounds
        <> instruction (-1) (outOfRange ++ end)
        <> label start
        <> bodyCode
        <> compareBounds
        <> instruction (-1) ("ifeq " ++ end)
        <> load counter
        <> instruction 2 "lconst_1"
        <> instruction (-2) update
        <> store counter
        <> instruction 0 ("goto " ++ start)
        <> label end
  -- a constructor's argument is its only field, even when it's a tuple
  TEVariant _ info argument ->
    emitObject (constructorTag info) [emitBoxed env argument]
  -- TEPolymorphicVariant {} -> reject "polymorphic variants"
  -- tuples don't have constructors, so their variantId is unused
  TETuple first second rest ->
    emitObject (-1) (map (emitBoxed env) (first : second : rest))
  TEArray {} -> reject "nonempty arrays"
  -- a record is an object holding its fields in declaration order
  TERecord _ info source given -> emitRecord env info source given
  TEFieldAccess ty info record field -> do
    recordCode <- emitBoxed env record
    unboxCode <- unbox ty
    pure (recordCode <> fieldsOf <> loadIndex (fieldIndex info field) <> instruction (-1) "aaload" <> unboxCode)
  TEFieldAssignment info record field value -> do
    recordCode <- emitBoxed env record
    valueCode <- emitBoxed env value
    pure (recordCode <> fieldsOf <> loadIndex (fieldIndex info field) <> valueCode <> instruction (-3) "aastore")
  TEMatch scrutinee cases -> do
    scrutineeCode <- emitBoxed env scrutinee
    casesCode <- emitCases emitExpr env cases
    pure (scrutineeCode <> casesCode)
  TEFunction {} -> do
    closure <- emitClosure expression
    fillCode <- fillClosure env closure
    pure (createClosure closure <> fillCode)

-- replace the record object on top of the stack with its array of fields
fieldsOf :: Code
fieldsOf =
  instruction 0 "checkcast OCamlObject"
    <> instruction 0 "getfield OCamlObject/fields [Ljava/lang/Object;"

loadIndex :: Int -> Code
loadIndex index = instruction 1 ("ldc " ++ show index)

-- every field is evaluated in declaration order. with `{source with ...}`, the
-- fields that aren't given are copied from the source, which is evaluated first
emitRecord :: Env -> FieldInfo -> Maybe (TExpr Captures) -> [(Path, TExpr Captures)] -> Emit Code
emitRecord env info source given = do
  sourceLocal <- freshTemporary
  sourceCode <- case source of
    Nothing -> pure mempty
    Just expression -> do
      code <- emitBoxed env expression
      pure (code <> access "store" (-1) sourceLocal)
  let field index name = case [value | (Path _ given', value) <- given, given' == name] of
        value : _ -> emitBoxed env value
        [] -> pure (access "load" 1 sourceLocal <> fieldsOf <> loadIndex index <> instruction (-1) "aaload")
  objectCode <- emitObject 0 (zipWith field [0 ..] (recordFields info))
  pure (sourceCode <> objectCode)

-- an expression's value as an object
emitBoxed :: Env -> TExpr Captures -> Emit Code
emitBoxed env expression = do
  code <- emitExpr env expression
  boxCode <- box (exprType expression)
  pure (code <> boxCode)

-- | Converts the type annotator's AST, once its types are resolved, into the
-- stricter public one. A failure here means the type annotator has a bug.
module Intermediate.Tighten (tighten) where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Frontend.Ast (Path (..))
import Intermediate.Builtin
import qualified Intermediate.InProgressTypedAst as Loose
import Intermediate.SymbolTable (builtinConstructor)
import Intermediate.Type (ArgLabel (..), Type (..), builtinTypeName)
import Intermediate.TypedAst

type Tighten a = Either String a

tighten :: Loose.TProgram Type -> Tighten (TProgram ())
tighten (Loose.TProgram definitions) = TProgram <$> mapM definition definitions

definition :: Loose.TDefinition Type -> Tighten (TDefinition ())
definition def = case def of
  Loose.TDefinitionType typeDefinition -> pure (TDefinitionType typeDefinition)
  Loose.TDefinitionLet recursive bindings -> TDefinitionLet recursive <$> mapM binding bindings
  Loose.TDefinitionExpr e -> TDefinitionExpr <$> expr e

expr :: Loose.TExpr Type -> Tighten (TExpr ())
expr expression = case expression of
  Loose.TELocated location inner -> TELocated location <$> expr inner
  Loose.TEConstant ty c -> TEConstant <$> constant ty c
  Loose.TEVar ty path -> pure (TEVar ty path)
  Loose.TEVariant ty info argument -> TEVariant <$> named ty <*> pure info <*> expr argument
  Loose.TETuple _ first second rest -> TETuple <$> expr first <*> expr second <*> mapM expr rest
  Loose.TEArray ty elements -> TEArray <$> arrayElement ty <*> mapM expr elements
  Loose.TERecord ty info source fields ->
    TERecord <$> named ty <*> pure info <*> mapM expr source <*> mapM (mapM expr) fields
  Loose.TEBuiltinVar ty op -> builtinAsFunction ty op
  -- builtins applied to all of their arguments don't need to be functions
  Loose.TEApply ty function argument
    | Loose.TEApply _ callee left <- Loose.unlocatedExpr function,
      Loose.TEBuiltinVar _ (BinaryBuiltin op) <- Loose.unlocatedExpr callee ->
        TEBuiltin <$> (Binary op <$> expr left <*> expr argument)
    | Loose.TEBuiltinVar _ (UnaryBuiltin op) <- Loose.unlocatedExpr function ->
        TEBuiltin . Unary op <$> expr argument
    | otherwise -> TEApply ty <$> expr function <*> expr argument
  Loose.TEFieldAccess ty info record field -> TEFieldAccess ty info <$> expr record <*> pure field
  Loose.TEFieldAssignment _ info record field value ->
    TEFieldAssignment info <$> expr record <*> pure field <*> expr value
  Loose.TEIf _ condition yes no -> TEIf <$> expr condition <*> expr yes <*> expr no
  Loose.TEWhile _ condition body -> TEWhile <$> expr condition <*> expr body
  Loose.TEFor _ name first lastValue increasing body ->
    TEFor name <$> expr first <*> expr lastValue <*> pure increasing <*> expr body
  Loose.TESequence _ first second -> TESequence <$> expr first <*> expr second
  Loose.TEMatch _ scrutinee cases -> TEMatch <$> expr scrutinee <*> someCases cases
  Loose.TEFunction ty label defaultValue cases -> case ty of
    TArrow _ parameter _ -> do
      cases' <- someCases cases
      case defaultValue of
        Nothing -> pure (TEFunction () parameter label cases')
        Just value -> do
          value' <- expr value
          withDefault parameter label value' cases'
    _ -> impossible ("a function with type " ++ show ty)
  Loose.TELet _ recursive bindings body -> TELet recursive <$> mapM binding bindings <*> expr body

-- A builtin used as a value, or only partially applied, becomes an ordinary
-- function. For example, (+) becomes `fun a -> fun b -> a + b`. The type is the
-- one at this use of the builtin.
builtinAsFunction :: Type -> BuiltinOp -> Tighten (TExpr ())
builtinAsFunction ty op = case (op, ty) of
  (UnaryBuiltin unary, TArrow _ argument _) ->
    pure (function argument "builtin$a" (TEBuiltin (Unary unary (variable argument "builtin$a"))))
  (BinaryBuiltin binary, TArrow _ first (TArrow _ second _)) ->
    let body = TEBuiltin (Binary binary (variable first "builtin$a") (variable second "builtin$b"))
     in pure (function first "builtin$a" (function second "builtin$b" body))
  _ -> impossible (show op ++ " with type " ++ show ty)
  where
    -- these names can't clash with OCaml names
    variable paramType name = TEVar paramType (Path Nothing name)
    function paramType name body =
      TEFunction () paramType NoLabel (TCase (TPVariable paramType name) Nothing body :| [])

-- A default is lowered to a match on the option that the caller passes, so
-- `fun ?(pat = value) -> body` becomes
--   fun ?opt -> match (match opt with Some v -> v | None -> value) with pat -> body
-- The value is outside of the patterns, so it can't see the names they bind.
withDefault :: Type -> ArgLabel -> TExpr () -> NonEmpty (TCase ()) -> Tighten (TExpr ())
withDefault parameter label value cases = do
  option <- named parameter
  -- these names can't clash with OCaml names
  let passed = "optional$passed"
      contents = "optional$contents"
      valueType = exprType value
      some =
        TCase
          (TPVariant option (builtinConstructor "Some") (TPVariable valueType contents))
          Nothing
          (TEVar valueType (Path Nothing contents))
      none = TCase (TPConstant (TConstVariant (builtinConstructor "None") option)) Nothing value
      unwrapped = TEMatch (TEVar parameter (Path Nothing passed)) (some :| [none])
  pure (TEFunction () parameter label (TCase (TPVariable parameter passed) Nothing (TEMatch unwrapped cases) :| []))

binding :: Loose.TLetBinding Type -> Tighten (TLetBinding ())
binding (Loose.TLetBinding pat rhs) = TLetBinding <$> pattern' pat <*> expr rhs

someCases :: [Loose.TCase Type] -> Tighten (NonEmpty (TCase ()))
someCases cases = case nonEmpty cases of
  Just some -> mapM oneCase some
  Nothing -> impossible "no cases"
  where
    oneCase (Loose.TCase pat guard body) = TCase <$> pattern' pat <*> mapM expr guard <*> expr body

pattern' :: Loose.TPattern Type -> Tighten TPattern
pattern' pat = case pat of
  Loose.TPLocated location inner -> TPLocated location <$> pattern' inner
  Loose.TPVariable ty name -> pure (TPVariable ty name)
  Loose.TPWildcard ty -> pure (TPWildcard ty)
  Loose.TPConstant ty c -> TPConstant <$> constant ty c
  Loose.TPAlias _ inner name -> TPAlias <$> pattern' inner <*> pure name
  Loose.TPVariant ty info inner -> TPVariant <$> named ty <*> pure info <*> pattern' inner
  Loose.TPPolymorphicVariant ty tag inner -> TPPolymorphicVariant ty tag <$> pattern' inner
  Loose.TPType ty path -> pure (TPType ty path)
  Loose.TPTuple _ (first : second : rest) ->
    TPTuple <$> pattern' first <*> pattern' second <*> mapM pattern' rest
  Loose.TPTuple _ _ -> impossible "a tuple pattern with fewer than two elements"
  Loose.TPArray ty elements -> TPArray <$> arrayElement ty <*> mapM pattern' elements
  Loose.TPRecord ty info fields -> TPRecord <$> named ty <*> pure info <*> mapM (mapM pattern') fields
  Loose.TPLazy ty inner -> TPLazy ty <$> pattern' inner
  Loose.TPException ty inner -> TPException ty <$> pattern' inner

constant :: Type -> Loose.TConstant -> Tighten TConstant
constant ty c = case c of
  Loose.TConstInt i -> pure (TConstInt i)
  Loose.TConstDouble d -> pure (TConstDouble d)
  Loose.TConstChar character -> pure (TConstChar character)
  Loose.TConstString s -> pure (TConstString s)
  Loose.TConstBool b -> pure (TConstBool b)
  Loose.TConstUnit -> pure TConstUnit
  Loose.TConstEmptyArray -> TConstEmptyArray <$> arrayElement ty
  Loose.TConstVariant info -> TConstVariant info <$> named ty
  -- the type annotator rejects these
  Loose.TConstPolymorphicVariant tag -> impossible ("polymorphic variant " ++ tag)

named :: Type -> Tighten NamedType
named ty = case ty of
  TCon name args -> pure (NamedType name args)
  _ -> impossible ("expected a named type, but found " ++ show ty)

arrayElement :: Type -> Tighten Type
arrayElement ty = case ty of
  TCon name [element] | name == builtinTypeName "array" -> pure element
  _ -> impossible ("expected an array type, but found " ++ show ty)

impossible :: String -> Tighten a
impossible what = Left ("Internal error in the type annotator: " ++ what)

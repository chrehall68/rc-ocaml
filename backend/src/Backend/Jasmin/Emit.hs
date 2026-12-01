-- The state and helpers shared by the parts of the Jasmin backend.
module Backend.Jasmin.Emit
  ( ValueKind (..),
    width,
    Local (..),
    Env,
    Supply (..),
    Emit,
    Compile,
    kind,
    reject,
    requireType,
    requireLocalType,
    freshLocal,
    freshTemporary,
    freshLabel,
    discard,
    access,
    box,
    unbox,
    descriptor,
    closureBase,
  )
where

import Backend.Jasmin.Code
import Control.Monad (unless)
import Control.Monad.State.Strict (StateT, get, lift, put)
import qualified Data.Map.Strict as Map
import Intermediate.Type (Type (..), builtinTypeName)
import Intermediate.TypedAst (Captures, TExpr)

data ValueKind = UnitValue | IntValue | LongValue | DoubleValue | RefValue

kind :: Type -> Emit ValueKind
kind ty = case ty of
  TUnit -> pure UnitValue
  TInt -> pure LongValue
  TBool -> pure IntValue
  TChar -> pure IntValue
  TFloat -> pure DoubleValue
  TString -> pure RefValue
  TArrow {} -> pure RefValue
  -- polymorphic values are always passed around as objects
  TVar _ -> pure RefValue
  TTuple _ -> pure RefValue
  TCon _ _ -> pure RefValue

width :: ValueKind -> Int
width valueKind = case valueKind of
  UnitValue -> 0
  IntValue -> 1
  LongValue -> 2
  DoubleValue -> 2
  RefValue -> 1

data Local = Local Type ValueKind Int

-- the names in scope in the current method, which all live in its locals
type Env = Map.Map String Local

-- nextLocal is per method, while the rest is shared by the whole program
data Supply = Supply
  { programName :: String,
    nextLocal :: Int,
    nextLabel :: Int,
    nextClosure :: Int,
    closures :: [(String, String)] -- most recently finished first
  }

type Emit = StateT Supply (Either String)

-- Compiles an expression that must have the given type. The expression compiler
-- is passed to other modules as one of these, to avoid cyclic imports.
type Compile = Env -> Type -> TExpr Captures -> Emit Code

reject :: String -> Emit a
reject feature = lift (Left ("Jasmin backend does not support " ++ feature))

requireType :: Type -> Type -> Emit ()
requireType expected actual =
  unless (expected == actual) $
    lift (Left ("Expected " ++ show expected ++ " but received " ++ show actual ++ " in lowered AST"))

-- Polymorphic list/array bindings can be instantiated at different element
-- types. Their element type is erased by the current JVM representation.
requireLocalType :: Type -> Type -> Emit ()
requireLocalType (TCon name1 [_]) (TCon name2 [_])
  | name1 == name2 && name1 `elem` [builtinTypeName "list", builtinTypeName "array"] = pure ()
-- Functions are erased in the same way: every one is a closure object.
requireLocalType (TArrow label1 _ _) (TArrow label2 _ _)
  | label1 == label2 = pure ()
requireLocalType expected actual = requireType expected actual

freshLocal :: Type -> Emit Local
freshLocal ty = do
  valueKind <- kind ty
  supply <- get
  let slot = nextLocal supply
  put supply {nextLocal = slot + width valueKind}
  pure (Local ty valueKind slot)

-- a local for an object that doesn't have a name, so its type isn't used
freshTemporary :: Emit Local
freshTemporary = freshLocal (TTuple [])

freshLabel :: Emit String
freshLabel = do
  supply <- get
  put supply {nextLabel = nextLabel supply + 1}
  pure ("L" ++ show (nextLabel supply))

discard :: ValueKind -> Code
discard valueKind = case width valueKind of
  0 -> mempty
  1 -> instruction (-1) "pop"
  _ -> instruction (-2) "pop2"

access :: String -> Int -> Local -> Code
access operation direction (Local _ valueKind slot) =
  let op prefix = instruction (direction * width valueKind) (prefix : operation ++ " " ++ show slot)
   in case valueKind of
        UnitValue -> mempty
        IntValue -> op 'i'
        LongValue -> op 'l'
        DoubleValue -> op 'd'
        RefValue -> op 'a'

-- Convert the value on top of the stack to an object. Unit takes no stack slots, so it becomes null.
box :: Type -> Emit Code
box ty = do
  valueKind <- kind ty
  let valueOf change cls primitive =
        instruction change ("invokestatic " ++ cls ++ "/valueOf(" ++ primitive ++ ")L" ++ cls ++ ";")
  pure $ case ty of
    TUnit -> instruction 1 "aconst_null"
    TInt -> valueOf (-1) "java/lang/Long" "J"
    TFloat -> valueOf (-1) "java/lang/Double" "D"
    TBool -> valueOf 0 "java/lang/Boolean" "Z"
    TChar -> valueOf 0 "java/lang/Character" "C"
    _ -> case valueKind of
      RefValue -> mempty
      _ -> error ("no boxed representation for " ++ show ty)

unbox :: Type -> Emit Code
unbox ty = do
  _ <- kind ty
  let cast cls = instruction 0 ("checkcast " ++ cls)
      value change cls name =
        cast cls <> instruction change ("invokevirtual " ++ cls ++ "/" ++ name)
  pure $ case ty of
    TUnit -> instruction (-1) "pop"
    TInt -> value 1 "java/lang/Long" "longValue()J"
    TFloat -> value 1 "java/lang/Double" "doubleValue()D"
    TBool -> value 0 "java/lang/Boolean" "booleanValue()Z"
    TChar -> value 0 "java/lang/Character" "charValue()C"
    TString -> cast "java/lang/String"
    TArrow {} -> cast closureBase
    TTuple _ -> cast "OCamlObject"
    TCon name [_] | name == builtinTypeName "array" -> cast "[Ljava/lang/Object;"
    TCon _ _ -> cast "OCamlObject"
    _ -> mempty

descriptor :: Type -> String
descriptor ty = case ty of
  TInt -> "J"
  TBool -> "Z"
  TChar -> "C"
  TFloat -> "D"
  TString -> "Ljava/lang/String;"
  TArrow {} -> "L" ++ closureBase ++ ";"
  TTuple _ -> "LOCamlObject;"
  TCon name [_] | name == builtinTypeName "array" -> "[Ljava/lang/Object;"
  TCon _ _ -> "LOCamlObject;"
  _ -> "Ljava/lang/Object;"

-- the name of the class that every function of a program extends
closureBase :: String
closureBase = "AbstractClosure$"

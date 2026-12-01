-- Functions are represented as closure classes, one for each function.
-- they have a field for each captured variable, and a unary apply method
module Backend.Jasmin.Function
  ( Closure,
    emitFunction,
    createClosure,
    fillClosure,
    emitCall,
    baseClass,
  )
where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Control.Monad (forM)
import Control.Monad.State.Strict (get, lift, put)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as Map
import Intermediate.Type (ArgLabel (..), Type (..))
import Intermediate.TypedAst

constructor :: String -> [String]
constructor superClass =
  [ ".method public <init>()V",
    "  .limit stack 1",
    "  .limit locals 1",
    "  aload 0",
    "  invokespecial " ++ superClass ++ "/<init>()V",
    "  return",
    ".end method"
  ]

applySignature :: String
applySignature = "apply(Ljava/lang/Object;)Ljava/lang/Object;"

-- The common type of all functions, so that callers don't need to know which
-- function they are applying. Since everything's an object, this allows
-- us to take in / return anything, but does mean that we need to box literals
{-
  public abstract class Name {
    public abstract Object apply(Object arg);
  }
-}
baseClass :: String -> String
baseClass name =
  unlines $
    [".class public abstract " ++ name, ".super java/lang/Object", ""]
      ++ constructor "java/lang/Object"
      ++ ["", ".method public abstract " ++ applySignature, ".end method"]

-- a captured variable, and the field of the closure that holds it. unit values
-- don't get a field since they don't have any value
data Capture = Capture String Type (Maybe Field)

-- name and type descriptor
data Field = Field String String

-- OCaml names can contain characters that Jasmin can't, or be Jasmin keywords,
-- so field names are prefixed with their position to stay valid and unique
capture :: Int -> (String, Type) -> Emit Capture
capture position (name, ty) = do
  valueKind <- kind ty
  let safe c = if isAsciiLower c || isAsciiUpper c || isDigit c then c else '_'
      field = Field ("c" ++ show position ++ "_" ++ map safe name) (descriptor ty)
  pure . Capture name ty $ case valueKind of
    UnitValue -> Nothing
    _ -> Just field

-- the class generated for a function, and what its instances capture
data Closure = Closure String [Capture]

fieldReference :: String -> Field -> String
fieldReference className (Field fieldName fieldType) = className ++ "/" ++ fieldName ++ " " ++ fieldType

-- emit a class for the function.
-- it'll look something like this.
{-
  public class ProgramName$identifier {
    public int a;
    public String b;
    public double c;

    public Object apply(Object arg){ ... }
  }
-}

emitFunction :: Compile -> Captures -> Maybe String -> Type -> Type -> TExpr Captures -> Emit Closure
emitFunction compile captured name argument result body = do
  captures <- mapM (uncurry capture) (zip [0 ..] captured)
  outer <- get
  let className = programName outer ++ "$" ++ show (nextClosure outer)
  -- in apply, local 0 is this and local 1 is the boxed argument
  put outer {nextLocal = 2, nextClosure = nextClosure outer + 1}
  -- apply starts by copying the fields into locals, so that the body only has
  -- to deal with locals
  loaded <- forM captures $ \(Capture captureName ty field) -> do
    local <- freshLocal ty
    let load = case field of
          Nothing -> mempty
          Just f@(Field _ fieldType) ->
            let size = if fieldType `elem` ["J", "D"] then 2 else 1
             in instruction 1 "aload 0"
                  <> instruction (size - 1) ("getfield " ++ fieldReference className f)
                  <> access "store" (-1) local
    pure ((captureName, local), load)
  local <- freshLocal argument
  unboxCode <- unbox argument
  let capturedEnv = Map.fromList (map fst loaded)
      -- a () parameter has no name to bind
      bodyEnv = maybe capturedEnv (\parameterName -> Map.insert parameterName local capturedEnv) name
  bodyCode <- compile bodyEnv result body
  boxCode <- box result
  let code =
        foldMap snd loaded
          <> instruction 1 "aload 1"
          <> unboxCode
          <> access "store" (-1) local
          <> bodyCode
          <> boxCode
  inner <- get -- gets inner scope since we just compiled bodyCode
  applyMethod <- lift (method ("public " ++ applySignature) (nextLocal inner) code "areturn")
  let fields = [".field public " ++ fieldName ++ " " ++ fieldType | Capture _ _ (Just (Field fieldName fieldType)) <- captures]
      source =
        unlines $
          [".class public " ++ className, ".super " ++ closureBase, ""]
            ++ concat [fields ++ [""] | not (null fields)]
            ++ constructor closureBase
            ++ [""]
            ++ applyMethod
  put inner {nextLocal = nextLocal outer, closures = (className, source) : closures inner}
  pure (Closure className captures)

-- create an instance of the closure and leave it on the stack. its fields still
-- need to be filled before it can be applied.
createClosure :: Closure -> Code
createClosure (Closure className _) =
  instruction 1 ("new " ++ className)
    <> instruction 1 "dup"
    <> instruction (-1) ("invokespecial " ++ className ++ "/<init>()V")

-- copy the captured values from the surrounding method into the fields of the
-- instance on top of the stack, leaving it there.
-- we have this as a separate function from creating a closure so that we can have
-- mutually-recursive functions
fillClosure :: Env -> Closure -> Emit Code
fillClosure env (Closure className captures) =
  fmap mconcat . forM captures $ \(Capture captureName ty field) -> case field of
    Nothing -> pure mempty
    Just f -> case Map.lookup captureName env of
      Just local@(Local boundType valueKind _) -> do
        requireLocalType ty boundType
        pure $
          instruction 1 "dup"
            <> access "load" 1 local
            <> instruction (-(1 + width valueKind)) ("putfield " ++ fieldReference className f)
      Nothing -> reject ("capturing the unbound value " ++ show captureName)

-- apply a function value to an argument, where result is the resulting type of the application.
emitCall :: Compile -> Env -> Type -> TExpr Captures -> TExpr Captures -> Emit Code
emitCall compile env result function argument = case exprType function of
  -- the type annotator rejects missing or misplaced labels, and puts labeled
  -- arguments in the order of the parameters
  ty@(TArrow argLabel parameter output) | isSupported argLabel -> do
    requireType output result
    functionCode <- compile env ty function
    argumentCode <- compile env parameter argument
    boxCode <- box parameter
    unboxCode <- unbox result
    pure $
      functionCode
        <> argumentCode
        <> boxCode
        <> instruction (-1) ("invokevirtual " ++ closureBase ++ "/" ++ applySignature)
        <> unboxCode
  ty -> reject ("application of a value with type " ++ show ty)
  where
    isSupported argLabel = case argLabel of
      Optional _ -> False
      _ -> True

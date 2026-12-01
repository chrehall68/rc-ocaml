-- Functions are represented as closure classes, one for each function.
-- they (will) capture data, and have a unary apply method
module Backend.Jasmin.Function
  ( emitFunction,
    emitCall,
    baseClass,
  )
where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Control.Monad.State.Strict (get, lift, put)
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

-- emit a class for the function, and code that creates an instance of it.
emitFunction :: Compile -> Env -> String -> Type -> Type -> TExpr Captures -> Emit Code
emitFunction compile env name argument result body = do
  outer <- get
  let className = programName outer ++ "$" ++ show (nextClosure outer)
  -- in apply, local 0 is this and local 1 is the boxed argument
  put outer {nextLocal = 2, nextClosure = nextClosure outer + 1}
  local <- freshLocal argument
  unboxCode <- unbox argument
  let bodyEnv = Map.insert name (LocalBinding local) (Map.map (const OuterBinding) env)
  bodyCode <- compile bodyEnv result body
  boxCode <- box result
  let code =
        instruction 1 "aload 1"
          <> unboxCode
          <> access "store" (-1) local
          <> bodyCode
          <> boxCode
  inner <- get
  applyMethod <- lift (method ("public " ++ applySignature) (nextLocal inner) code "areturn")
  let source =
        unlines $
          [".class public " ++ className, ".super " ++ closureBase, ""]
            ++ constructor closureBase
            ++ [""]
            ++ applyMethod
  put inner {nextLocal = nextLocal outer, closures = (className, source) : closures inner}
  pure $
    instruction 1 ("new " ++ className)
      <> instruction 1 "dup"
      <> instruction (-1) ("invokespecial " ++ className ++ "/<init>()V")

-- apply a function value to an argument, where result is the resulting type of the application.
emitCall :: Compile -> Env -> Type -> TExpr Captures -> TExpr Captures -> Emit Code
emitCall compile env result function argument = case exprType function of
  ty@(TArrow NoLabel parameter output) -> do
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

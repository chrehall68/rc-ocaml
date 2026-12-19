-- The AST that the type annotator builds while it is still inferring types.
-- It is private to this library: once every type is resolved, it is converted
-- to the stricter AST in Intermediate.TypedAst.
--
-- every node carries an annotation t (which holds the in-progress or resolved Type).
-- This allows automatic traversal (since Traversable requires this kind)

module Intermediate.InProgressTypedAst where

import Data.List.NonEmpty (NonEmpty)
import Frontend.Ast (Path, SourceSpan, TypeDefinition)
import Frontend.Tokens (IntLiteral)
import Intermediate.Builtin (BuiltinOp)
import Intermediate.SymbolTable (ConstructorInfo, FieldInfo)
import Intermediate.Type (ArgLabel)

-- the constants that can remain after lowering
-- (unlike the parsed Constant, there is no list constant: [] is the constant constructor "[]")
data TConstant
  = TConstInt IntLiteral
  | TConstDouble Double
  | TConstChar Char
  | TConstString String
  | TConstBool Bool
  | TConstUnit
  | -- the empty array [||]
    TConstEmptyArray
  | -- a constructor without arguments, including [] and None
    TConstVariant ConstructorInfo
  | -- `Tagname
    TConstPolymorphicVariant String
  deriving (Show, Eq)

-- t is the type of the expression itself
-- thus for TEApply, t is the result of the application,
-- while for TEFunction t is the whole arrow type
data TExpr t
  = TELocated SourceSpan (TExpr t)
  | TEConstant t TConstant
  | -- a (potentially module-qualified) value name, including operators like (+)
    TEVar t Path
  | -- a name that refers to a predefined function or operator
    TEBuiltinVar t BuiltinOp
  | -- constructor applied to its argument; constant constructors stay in TEConstant
    -- a constructor with several arguments takes them as one tuple
    TEVariant t ConstructorInfo (TExpr t)
  | -- TODO: needs row types before it can be typed

    -- | TEPolymorphicVariant t String (TExpr t)
    -- a tuple always has at least two elements
    TETuple t (TExpr t) (TExpr t) [TExpr t]
  | TEArray t (NonEmpty (TExpr t))
  | -- source record, changed fields; record literals have no source
    TERecord t FieldInfo (Maybe (TExpr t)) [(Path, TExpr t)]
  | -- function, argument
    -- labeled arguments are reordered to match the function's parameter order,
    -- and omitted optional arguments are filled in with None
    TEApply t (TExpr t) (TExpr t)
  | TEFieldAccess t FieldInfo (TExpr t) Path
  | TEFieldAssignment t FieldInfo (TExpr t) Path (TExpr t)
  | -- if is cond then else
    TEIf t (TExpr t) (TExpr t) (TExpr t)
  | -- while is cond body
    TEWhile t (TExpr t) (TExpr t)
  | -- loop variable, start, end, isTo, body
    TEFor t String (TExpr t) (TExpr t) Bool (TExpr t)
  | -- left right
    TESequence t (TExpr t) (TExpr t)
  | TEMatch t (TExpr t) [TCase t]
  | -- a one-argument function that matches its argument against the cases
    -- the default is only present for optional parameters, e.g. ?(x = 1)
    TEFunction t ArgLabel (Maybe (TExpr t)) [TCase t]
  | -- TODO: lower try / handle exceptions

    -- | TETry t (TExpr t) [TCase t]
    -- isRec, bindings, body
    TELet t Bool [TLetBinding t] (TExpr t)
  deriving (Show, Eq, Functor, Foldable, Traversable)

-- pattern, guard, body
data TCase t = TCase (TPattern t) (Maybe (TExpr t)) (TExpr t)
  deriving (Show, Eq, Functor, Foldable, Traversable)

data TLetBinding t = TLetBinding (TPattern t) (TExpr t)
  deriving (Show, Eq, Functor, Foldable, Traversable)

data TPattern t
  = TPLocated SourceSpan (TPattern t)
  | TPVariable t String
  | TPWildcard t
  | TPConstant t TConstant
  | TPAlias t (TPattern t) String
  | -- TODO: needs lowering (and rules on names in different branches) before it can be typed
    -- TPOr t (TPattern t) (TPattern t)
    TPVariant t ConstructorInfo (TPattern t)
  | -- TODO: needs row types before it can be typed
    TPPolymorphicVariant t String (TPattern t)
  | -- #typ, matches any polymorphic variant tag in typ
    TPType t Path
  | TPTuple t [TPattern t]
  | TPArray t [TPattern t]
  | -- the trailing ; _ doesn't matter once the record type is known
    -- the FieldInfo is one of the record's fields, which lets us find all of them
    TPRecord t FieldInfo [(Path, TPattern t)]
  | -- TODO: needs lowering before it can be typed
    -- TPRange t Char Char
    TPLazy t (TPattern t)
  | TPException t (TPattern t)
  deriving (Show, Eq, Functor, Foldable, Traversable)

data TDefinition t
  = TDefinitionType TypeDefinition
  | -- isRec, bindings
    TDefinitionLet Bool [TLetBinding t]
  | TDefinitionExpr (TExpr t)
  deriving (Show, Eq, Functor, Foldable, Traversable)

newtype TProgram t = TProgram [TDefinition t]
  deriving (Show, Eq, Functor, Foldable, Traversable)

-- the type of an expression is the annotation on its outermost node
exprAnnotation :: TExpr t -> t
exprAnnotation e = case e of
  TELocated _ inner -> exprAnnotation inner
  TEConstant t _ -> t
  TEVar t _ -> t
  TEBuiltinVar t _ -> t
  TEVariant t _ _ -> t
  TETuple t _ _ _ -> t
  TEArray t _ -> t
  TERecord t _ _ _ -> t
  TEApply t _ _ -> t
  TEFieldAccess t _ _ _ -> t
  TEFieldAssignment t _ _ _ _ -> t
  TEIf t _ _ _ -> t
  TEWhile t _ _ -> t
  TEFor t _ _ _ _ _ -> t
  TESequence t _ _ -> t
  TEMatch t _ _ -> t
  TEFunction t _ _ _ -> t
  TELet t _ _ _ -> t

patternAnnotation :: TPattern t -> t
patternAnnotation p = case p of
  TPLocated _ inner -> patternAnnotation inner
  TPVariable t _ -> t
  TPWildcard t -> t
  TPConstant t _ -> t
  TPAlias t _ _ -> t
  TPVariant t _ _ -> t
  TPPolymorphicVariant t _ _ -> t
  TPType t _ -> t
  TPTuple t _ -> t
  TPArray t _ -> t
  TPRecord t _ _ -> t
  TPLazy t _ -> t
  TPException t _ -> t

-- Recognize lowered expression shapes through any source annotations.
unlocatedExpr :: TExpr t -> TExpr t
unlocatedExpr (TELocated _ inner) = unlocatedExpr inner
unlocatedExpr expression = expression

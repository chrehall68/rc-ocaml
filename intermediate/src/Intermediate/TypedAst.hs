-- typed AST produced by type checking
-- unlike InProgressTypedAst, this stores slightly stricter types
-- for more type safety / less warnings when using it.
-- Note: the types here don't enforce that types agree between nodes (e.g. that both
-- branches of an if have the same type), but those are still guaranteed to agree
-- since the ast passed type checking
-- It also doesn't guarantee that matches are exhaustive
--
-- The type parameter c is what each function node records about its captures:
-- () after type checking, and Captures once they've been found.

-- This AST also lowers some language constructs:
--   - f a b                     -> TEApply (TEApply f a) b
--   - a + b, -a                 -> TEBuiltin
--   - (+), or (+) a             -> a function whose body is a TEBuiltin
--   - a.(i), a.(i) <- v, s.[i]  -> Array.get / Array.set / String.get calls
--   - fun p1 p2 -> e            -> TEFunction [p1 -> TEFunction [p2 -> e]]
--   - function cases            -> TEFunction cases
--   - fun ?(p = d) -> e         -> a function that matches on the option, using d for None
--   - let f x y = e             -> let f = fun x y -> e
--   - if c then e               -> if c then e else ()
--   - a :: b :: c, [a; b]       -> nested TEVariant "::" (TETuple [head; tail]),
--                                  ending in the constant constructor "[]"
--   - [p1; p2] (pattern)        -> nested TPVariant "::" (TPTuple [head; tail]),
--                                  ending in the constant constructor "[]"

module Intermediate.TypedAst where

import Data.List.NonEmpty (NonEmpty (..))
import Frontend.Ast (Path, SourceSpan, TypeDefinition)
import Frontend.Tokens (IntLiteral)
import Intermediate.Builtin
import Intermediate.SymbolTable (ConstructorInfo, FieldInfo)
import Intermediate.Type (ArgLabel, Type (..), TypeName, builtinTypeName)

-- a named type constructor applied to its arguments, which is the type of
-- every variant and record
data NamedType = NamedType TypeName [Type]
  deriving (Show, Eq)

-- the constants that can remain after lowering
-- (unlike the parsed Constant, there is no list constant: [] is the constant constructor "[]")
data TConstant
  = TConstInt IntLiteral
  | TConstDouble Double
  | TConstChar Char
  | TConstString String
  | TConstBool Bool
  | TConstUnit
  | -- the empty array [||], with its element type
    TConstEmptyArray Type
  | -- a constructor without arguments, including [] and None
    TConstVariant ConstructorInfo NamedType
  deriving (Show, Eq)

-- a predefined function or operator, along with all of its arguments
data Builtin e
  = Unary UnaryOp e
  | Binary BinaryOp e e
  deriving (Show, Eq, Functor, Foldable, Traversable)

-- the variables a function captures, with the types they were bound at
type Captures = [(String, Type)]

-- Located nodes carry source spans through lowering. Synthetic nodes can
-- appear without a location wrapper.
data TExpr c
  = TELocated SourceSpan (TExpr c)
  | TEConstant TConstant
  | -- a (potentially module-qualified) value name, which isn't a builtin
    TEVar Type Path
  | TEBuiltin (Builtin (TExpr c))
  | -- constructor applied to its argument; constant constructors stay in TEConstant
    -- a constructor with several arguments takes them as one tuple
    TEVariant NamedType ConstructorInfo (TExpr c)
  | -- a tuple always has at least two elements
    TETuple (TExpr c) (TExpr c) [TExpr c]
  | -- element type, elements
    TEArray Type (NonEmpty (TExpr c))
  | -- source record, changed fields; record literals have no source
    TERecord NamedType FieldInfo (Maybe (TExpr c)) [(Path, TExpr c)]
  | -- result type, function, argument
    -- labeled arguments are reordered to match the function's parameter order,
    -- and omitted optional arguments are filled in with None
    TEApply Type (TExpr c) (TExpr c)
  | -- field type, record, field
    TEFieldAccess Type FieldInfo (TExpr c) Path
  | -- record, field, value; always unit
    TEFieldAssignment FieldInfo (TExpr c) Path (TExpr c)
  | -- if is cond then else
    TEIf (TExpr c) (TExpr c) (TExpr c)
  | -- while is cond body; always unit
    TEWhile (TExpr c) (TExpr c)
  | -- loop variable, start, end, isTo, body; always unit
    TEFor String (TExpr c) (TExpr c) Bool (TExpr c)
  | -- left right
    TESequence (TExpr c) (TExpr c)
  | TEMatch (TExpr c) (NonEmpty (TCase c))
  | -- a one-argument function that matches its argument against the cases
    -- the type is the argument's, as passed by the caller
    -- what it captures, argument type, label, cases
    TEFunction c Type ArgLabel (NonEmpty (TCase c))
  | -- isRec, bindings, body
    TELet Bool [TLetBinding c] (TExpr c)
  deriving (Show, Eq)

-- pattern, guard, body
data TCase c = TCase TPattern (Maybe (TExpr c)) (TExpr c)
  deriving (Show, Eq)

data TLetBinding c = TLetBinding TPattern (TExpr c)
  deriving (Show, Eq)

data TPattern
  = TPLocated SourceSpan TPattern
  | TPVariable Type String
  | TPWildcard Type
  | TPConstant TConstant
  | TPAlias TPattern String
  | -- TODO: needs lowering (and rules on names in different branches) before it can be typed
    -- TPOr TPattern TPattern
    TPVariant NamedType ConstructorInfo TPattern
  | -- TODO: needs row types before it can be typed
    TPPolymorphicVariant Type String TPattern
  | -- #typ, matches any polymorphic variant tag in typ
    TPType Type Path
  | -- a tuple always has at least two elements
    TPTuple TPattern TPattern [TPattern]
  | -- element type, elements
    TPArray Type [TPattern]
  | -- the trailing ; _ doesn't matter once the record type is known
    -- the FieldInfo is one of the record's fields, which lets us find all of them
    TPRecord NamedType FieldInfo [(Path, TPattern)]
  | -- TODO: needs lowering before it can be typed
    -- TPRange Char Char
    TPLazy Type TPattern
  | TPException Type TPattern
  deriving (Show, Eq)

data TDefinition c
  = TDefinitionType TypeDefinition
  | -- isRec, bindings
    TDefinitionLet Bool [TLetBinding c]
  | TDefinitionExpr (TExpr c)
  deriving (Show, Eq)

newtype TProgram c = TProgram [TDefinition c]
  deriving (Show, Eq)

namedType :: NamedType -> Type
namedType (NamedType name args) = TCon name args

arrayType :: Type -> Type
arrayType element = TCon (builtinTypeName "array") [element]

constantType :: TConstant -> Type
constantType constant = case constant of
  TConstInt _ -> TInt
  TConstDouble _ -> TFloat
  TConstChar _ -> TChar
  TConstString _ -> TString
  TConstBool _ -> TBool
  TConstUnit -> TUnit
  TConstEmptyArray element -> arrayType element
  TConstVariant _ ty -> namedType ty

-- the type of an expression
-- for TEApply, it is the result of the application,
-- while for TEFunction it is the whole arrow type
exprType :: TExpr c -> Type
exprType expression = case expression of
  TELocated _ inner -> exprType inner
  TEConstant constant -> constantType constant
  TEVar ty _ -> ty
  TEBuiltin (Unary op _) -> let (_, _, result) = unarySignature op in result
  TEBuiltin (Binary op _ _) -> let (_, _, result) = binarySignature op in result
  TEVariant ty _ _ -> namedType ty
  TETuple first second rest -> TTuple (map exprType (first : second : rest))
  TEArray element _ -> arrayType element
  TERecord ty _ _ _ -> namedType ty
  TEApply ty _ _ -> ty
  TEFieldAccess ty _ _ _ -> ty
  TEFieldAssignment {} -> TUnit
  TEIf _ yes _ -> exprType yes
  TEWhile _ _ -> TUnit
  TEFor {} -> TUnit
  TESequence _ second -> exprType second
  TEMatch _ (TCase _ _ body :| _) -> exprType body
  TEFunction _ parameter label (TCase _ _ body :| _) -> TArrow label parameter (exprType body)
  TELet _ _ body -> exprType body

patternType :: TPattern -> Type
patternType pat = case pat of
  TPLocated _ inner -> patternType inner
  TPVariable ty _ -> ty
  TPWildcard ty -> ty
  TPConstant constant -> constantType constant
  TPAlias inner _ -> patternType inner
  TPVariant ty _ _ -> namedType ty
  TPPolymorphicVariant ty _ _ -> ty
  TPType ty _ -> ty
  TPTuple first second rest -> TTuple (map patternType (first : second : rest))
  TPArray element _ -> arrayType element
  TPRecord ty _ _ -> namedType ty
  TPLazy ty _ -> ty
  TPException ty _ -> ty

-- The outermost span describes the source construct represented by this node.
exprSpan :: TExpr c -> Maybe SourceSpan
exprSpan (TELocated location _) = Just location
exprSpan _ = Nothing

patternSpan :: TPattern -> Maybe SourceSpan
patternSpan (TPLocated location _) = Just location
patternSpan _ = Nothing

-- Strip location wrappers at the root only, for syntax-directed consumers.
unlocatedExpr :: TExpr c -> TExpr c
unlocatedExpr (TELocated _ inner) = unlocatedExpr inner
unlocatedExpr expression = expression

unlocatedPattern :: TPattern -> TPattern
unlocatedPattern (TPLocated _ inner) = unlocatedPattern inner
unlocatedPattern pat = pat

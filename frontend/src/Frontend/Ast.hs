{-# LANGUAGE DeriveDataTypeable #-}

module Frontend.Ast where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Frontend.Tokens

-- Source positions are 1-based (line, column), with an exclusive end.
data SourceSpan = SourceSpan
  { spanStart :: (Int, Int),
    spanEnd :: (Int, Int)
  }
  deriving (Show, Eq, Data)

renderSourceSpan :: SourceSpan -> String
renderSourceSpan (SourceSpan (startLine, startCol) (endLine, endCol)) =
  "line " ++ show startLine ++ ", column " ++ show startCol ++
  " to line " ++ show endLine ++ ", column " ++ show endCol

-- names (https://ocaml.org/manual/5.3/names.html)
newtype ModulePath = ModulePath [String]
  deriving (Show, Eq, Data)

newtype ExtendedModulePath = ExtendedModulePath [ExtendedModuleName]
  deriving (Show, Eq, Data)

-- a module name applied to zero or more functor arguments, e.g. F(A.B)(C)
data ExtendedModuleName = ExtendedModuleName String [ExtendedModulePath]
  deriving (Show, Eq, Data)

-- [ module-path . ] name
data Path = Path (Maybe ModulePath) String
  deriving (Show, Eq, Data)

-- [ extended-module-path . ] name
data ExtendedPath = ExtendedPath (Maybe ExtendedModulePath) String
  deriving (Show, Eq, Data)

data Constant
  = ConstantInt IntLiteral
  | ConstantDouble Double
  | ConstantChar Char
  | ConstantString String
  | ConstantBool Bool
  | ConstantUnit
  | ConstantList -- the empty list []
  | ConstantArray -- the empty array [||]
  | ConstantPolymorphicVariant String -- `Tagname would give ConstantPolymorphicVariant "Tagname"
  | ConstantVariant Path -- constant variants are variants without arguments
  deriving (Show, Eq, Data)

data TypeExpr
  = TypeExprWildcard -- wildcard type _; fuller type syntax can be added incrementally
  | TypeName ExtendedPath
  | TypeVariable String
  | TypeArrow TypeExpr TypeExpr
  | TypeTuple [TypeExpr]
  | TypeApplication [TypeExpr] ExtendedPath
  deriving (Show, Eq, Data)

-- The optional type annotation belongs to the field, while its pattern
-- describes the value matched by that field.  A shorthand field binds its
-- unqualified name, even when the field path is module-qualified.
data PatternField = PatternField Path (Maybe TypeExpr) Pattern
  deriving (Show, Eq, Data)

data Pattern
  = PatternLocated SourceSpan Pattern
  | PatternVariable String
  | PatternWildcard
  | PatternConstant Constant
  | PatternAlias Pattern String
  | PatternAnnotated Pattern TypeExpr
  | PatternOr Pattern Pattern
  | PatternVariant Path Pattern
  | PatternPolymorphicVariant String Pattern
  | PatternType ExtendedPath
  | PatternTuple [Pattern]
  | PatternCons Pattern Pattern
  | PatternList [Pattern]
  | PatternArray [Pattern]
  | PatternRecord [PatternField] Bool -- True when the record ends in ; _
  | PatternRange Char Char
  | PatternLazy Pattern
  | PatternException Pattern
  | PatternLocalOpen ModulePath Pattern
  deriving (Show, Eq, Data)

data RecordField = RecordField Path (Maybe TypeExpr) Expr
  deriving (Show, Eq, Data)

data Argument
  = UnlabeledArgument Expr
  | LabeledArgument String (Maybe Expr)
  | OptionalArgument String (Maybe Expr)
  deriving (Show, Eq, Data)

data Parameter
  = ParameterPattern Pattern
  | ParameterLabel {label :: String, parameterTypeConstraint :: Maybe TypeExpr, parameterPattern :: Maybe Pattern}
  | ParameterOptional {label :: String, parameterTypeConstraint :: Maybe TypeExpr, parameterDefault :: Maybe Expr}
  | ParameterOptionalPattern {label :: String, pattern :: Pattern, parameterTypeConstraint :: Maybe TypeExpr, parameterDefault :: Maybe Expr}
  deriving (Show, Eq, Data)

data Expr
  = ExprLocated SourceSpan Expr
  | ExprConstant Constant
  | -- refers to a (potentially module-qualified) name
    ExprPath Path
  | -- Path to the constructor, Expr
    ExprNonconstantVariant {constr :: Path, expr :: Expr}
  | -- `Tagname expr would give (ExprNonconstantPolymorphicVariant "Tagname" expr)
    ExprNonconstantPolymorphicVariant {tagname :: String, expr :: Expr}
  | ExprAnnotated {expr :: Expr, typeExpr :: TypeExpr}
  | -- a tuple always has at least two elements
    ExprTuple Expr Expr [Expr]
  | -- the expressions are in order of appearance (left to right)
    -- utop evaluates the expression from right to left, but technically
    -- the manual says the order is unspecified; same applies to lists (which is why
    -- we represent them as ExprCons too)
    ExprCons (NonEmpty Expr)
  | ExprArray (NonEmpty Expr)
  | -- source record, changed fields
    -- used by both with and record literals; record literals have no source
    ExprRecord {source :: Maybe Expr, fields :: [RecordField]}
  | ExprFunctionApplication {func :: Expr, args :: [Argument]}
  | -- unary minus and plus are named ~- and ~+ (and ~-. and ~+.), like in ocaml, since they are also infix operators
    -- so -x is ExprPrefix "~-" x (and likewise +x is "~+" x); other prefix operators are kept as is (ie ! is still "!")
    ExprPrefix {op :: String, expr :: Expr}
  | ExprInfix {op :: String, left :: Expr, right :: Expr}
  | ExprFieldAccess {expr :: Expr, field :: Path}
  | ExprFieldAssignment {expr :: Expr, field :: Path, value :: Expr}
  | ExprArrayAccess {arr :: Expr, index :: Expr}
  | ExprArrayAssignment {arr :: Expr, index :: Expr, value :: Expr}
  | ExprStringAccess {str :: Expr, index :: Expr}
  | ExprIf {cond :: Expr, thenExpr :: Expr, elseExpr :: Maybe Expr}
  | ExprWhile {cond :: Expr, body :: Expr}
  | ExprFor {valueName :: String, start :: Expr, end :: Expr, body :: Expr, isTo :: Bool}
  | ExprSequence {left :: Expr, right :: Expr}
  | -- match expr, each cases is (pattern, guard, body)
    ExprMatch {expr :: Expr, cases :: [(Pattern, Maybe Expr, Expr)]}
  | ExprFunction {cases :: [(Pattern, Maybe Expr, Expr)]}
  | ExprLambda {parameters :: [Parameter], typeConstraint :: Maybe TypeExpr, body :: Expr}
  | ExprTry {expr :: Expr, cases :: [(Pattern, Maybe Expr, Expr)]}
  | ExprLet {isRec :: Bool, letBindings :: [LetBinding], expr :: Expr}
  deriving (Show, Eq, Data)

data LetBinding
  = LetBindingPattern {pat :: Pattern, expr1 :: Expr}
  | LetBindingTyped {letValueName :: String, params :: [Parameter], typeExpression :: Maybe TypeExpr, coercedType :: Maybe TypeExpr, expr1 :: Expr}
  deriving (Show, Eq, Data)

-- 11.8 Type definitions (https://ocaml.org/manual/5.3/typedecl.html)
data TypeDefinition = TypeDefinition {isNonrec :: Bool, typedefs :: [TypeDef]}
  deriving (Show, Eq, Data)

-- type parameters are stored without their leading quote ('a -> "a").
-- TODO: maybe support variance/injectivity later
data TypeDef = TypeDef
  { typedefParams :: [String],
    typedefName :: String,
    typedefEquation :: Maybe TypeExpr,
    typedefRepresentation :: Maybe TypeRepresentation,
    typedefConstraints :: [TypeConstraint]
  }
  deriving (Show, Eq, Data)

data TypeRepresentation
  = TypeVariant [ConstrDecl]
  | TypeRecord [FieldDecl]
  deriving (Show, Eq, Data)

-- ConstrDecl name args (args are in order of appearance, and will be empty for constant constructors)
-- `[]` and `(::)` are stored as "[]" and "::".
data ConstrDecl = ConstrDecl String [TypeExpr]
  deriving (Show, Eq, Data)

data FieldDecl = FieldDecl {isMutable :: Bool, fieldDeclName :: String, fieldDeclType :: TypeExpr}
  deriving (Show, Eq, Data)

-- constraint typexpr = typexpr
data TypeConstraint = TypeConstraint TypeExpr TypeExpr
  deriving (Show, Eq, Data)

data Definition
  = DefinitionType TypeDefinition
  | -- isRec, letBindings
    DefinitionLet Bool [LetBinding]
  deriving (Show, Eq, Data)

data DefinitionOrExpr
  = Definition Definition
  | Expr Expr
  deriving (Show, Eq, Data)

data ModuleItems = ModuleItems [DefinitionOrExpr]
  deriving (Show, Eq, Data)

data UnitInterface = UnitInterface
  deriving (Show, Eq, Data)

data UnitImplementation = UnitImplementation (Maybe ModuleItems)
  deriving (Show, Eq, Data)

data Program = Program UnitInterface UnitImplementation
  deriving (Show, Eq, Data)

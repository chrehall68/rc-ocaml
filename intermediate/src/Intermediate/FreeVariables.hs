-- Finds the variables that each function needs to capture, and records them
-- on the function's node.
module Intermediate.FreeVariables
  ( CapturedTProgram (..),
    annotateCaptures,
  )
where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Frontend.Ast (Path (..))
import Intermediate.MatchChecker (ExhaustiveTProgram (..))
import Intermediate.Type (Type (..))
import Intermediate.TypedAst

-- an exhaustive program whose functions list what they capture
newtype CapturedTProgram = CapturedTProgram (TProgram Captures)
  deriving (Show, Eq)

-- the names bound at some point in the program, with the types they're bound at
type Scope = Map.Map String Type

annotateCaptures :: ExhaustiveTProgram -> CapturedTProgram
annotateCaptures (ExhaustiveTProgram (TProgram definitions)) =
  CapturedTProgram (TProgram (go Map.empty definitions))
  where
    -- each definition's names are visible to the definitions after it
    -- nothing is outside the program, so the free variables are dropped here
    go _ [] = []
    go scope (definition : rest) = case definition of
      TDefinitionType typeDefinition -> TDefinitionType typeDefinition : go scope rest
      TDefinitionLet recursive bindings ->
        let (newScope, _, (_, bindings')) = annotateBindings scope recursive bindings
         in TDefinitionLet recursive bindings' : go newScope rest
      TDefinitionExpr e -> TDefinitionExpr (snd (annotate scope e)) : go scope rest

-- an annotated node, along with the free variables found in it: the unqualified
-- value names that it uses but doesn't bind. These include operators and
-- predefined functions, since they are ordinary variables in the typed AST.
-- since it's Applicative, haskell automatically takes the union of the sets as nodes are
-- combined, so only the places that bind names have to deal with the sets.
type Free a = (Set.Set String, a)

-- names that are bound here aren't free outside of here
without :: Set.Set String -> Free a -> Free a
without bound (free, node) = (free `Set.difference` bound, node)

-- dfs on the tree where we pass the scope down and the free variables back up.
annotate :: Scope -> TExpr () -> Free (TExpr Captures)
annotate scope expression = case expression of
  TEConstant constant -> pure (TEConstant constant)
  TEVar ty path@(Path Nothing name) -> (Set.singleton name, TEVar ty path)
  TEVar ty path -> pure (TEVar ty path)
  TEVariant ty constructor argument -> TEVariant ty constructor <$> go argument
  TETuple first second rest -> TETuple <$> go first <*> go second <*> traverse go rest
  TEArray ty elements -> TEArray ty <$> traverse go elements
  -- field names aren't variables
  TERecord ty source fields -> TERecord ty <$> traverse go source <*> traverse (traverse go) fields
  TEApply ty function argument -> TEApply ty <$> go function <*> go argument
  TEFieldAccess ty record field -> (\record' -> TEFieldAccess ty record' field) <$> go record
  TEFieldAssignment record field value ->
    (\record' value' -> TEFieldAssignment record' field value') <$> go record <*> go value
  TEIf condition yes no -> TEIf <$> go condition <*> go yes <*> go no
  TEWhile condition body -> TEWhile <$> go condition <*> go body
  -- the loop variable is only in scope in the body
  TEFor name first lastValue increasing body ->
    TEFor name
      <$> go first
      <*> go lastValue
      <*> pure increasing
      <*> without (Set.singleton name) (annotate (Map.insert name TInt scope) body)
  TESequence first second -> TESequence <$> go first <*> go second
  TEMatch scrutinee cases -> TEMatch <$> go scrutinee <*> traverse goCase cases
  -- an optional parameter's default can't see the names the parameter binds
  TEFunction () ty label defaultValue cases ->
    let (inDefault, defaultValue') = traverse go defaultValue
        (inCases, cases') = traverse goCase cases
        free = inDefault <> inCases
        -- the captures are the free variables that are bound outside the
        -- function, which leaves out predefined functions
        captures = Map.toList (Map.restrictKeys scope free)
     in (free, TEFunction captures ty label defaultValue' cases')
  TELet recursive bindings body ->
    let (newScope, bound, bindings') = annotateBindings scope recursive bindings
     in TELet recursive <$> bindings' <*> without bound (annotate newScope body)
  where
    go = annotate scope
    -- each case's pattern binds names for its own guard and body
    goCase (TCase pat guard body) =
      let caseScope = Map.union (patternBindings pat) scope
       in without (patternVariables pat) $
            TCase pat <$> traverse (annotate caseScope) guard <*> annotate caseScope body

-- returns the scope with the bound names added, for whatever follows the
-- bindings, and the names that were bound
annotateBindings :: Scope -> Bool -> [TLetBinding ()] -> (Scope, Set.Set String, Free [TLetBinding Captures])
annotateBindings scope recursive bindings =
  let boundTypes = Map.unions [patternBindings pat | TLetBinding pat _ <- bindings]
      bound = Map.keysSet boundTypes
      newScope = Map.union boundTypes scope
      rhsScope = if recursive then newScope else scope
      annotated = traverse (\(TLetBinding pat rhs) -> TLetBinding pat <$> annotate rhsScope rhs) bindings
   in -- only recursive right-hand sides can refer to the new names
      (newScope, bound, if recursive then without bound annotated else annotated)

patternVariables :: TPattern -> Set.Set String
patternVariables = Map.keysSet . patternBindings

-- the names that a pattern binds, with their types
patternBindings :: TPattern -> Map.Map String Type
patternBindings pat = case pat of
  TPVariable ty name -> Map.singleton name ty
  TPWildcard _ -> Map.empty
  TPConstant _ -> Map.empty
  TPAlias inner name -> Map.insert name (patternType inner) (patternBindings inner)
  TPVariant _ _ inner -> patternBindings inner
  TPPolymorphicVariant _ _ inner -> patternBindings inner
  TPType _ _ -> Map.empty
  TPTuple first second rest -> foldMap patternBindings (first : second : rest)
  TPArray _ elements -> foldMap patternBindings elements
  TPRecord _ _ fields -> foldMap (patternBindings . snd) fields
  TPLazy _ inner -> patternBindings inner
  TPException _ inner -> patternBindings inner

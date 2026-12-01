-- tries the cases of a match or a function in order.
module Backend.Jasmin.Match (emitCases) where

import Backend.Jasmin.Code
import Backend.Jasmin.Emit
import Backend.Jasmin.Pattern
import Control.Monad (forM)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Intermediate.Type (Type (..))
import Intermediate.TypedAst

-- Consume the boxed value on top of the stack, leaving the result of the first
-- case that matches it.
--
-- The match checker guarantees that some case matches, so the last one is
-- compiled without any tests. Its guard is skipped too: guarded cases don't
-- count towards exhaustiveness, so a guarded last case is never reached.
emitCases :: Compile -> Env -> Type -> NonEmpty (TCase Captures) -> Emit Code
emitCases compile env result (TCase pat _ body :| []) = do
  (bodyEnv, patternCode) <- bindPattern Nothing env pat
  bodyCode <- compile bodyEnv result body
  pure (patternCode <> bodyCode)
emitCases compile env result cases = do
  -- every case needs the value again, so it can't stay on the stack
  value <- freshTemporary
  end <- freshLabel
  arms <- forM (NonEmpty.init cases) $ \(TCase pat guard body) -> do
    next <- freshLabel
    (bodyEnv, patternCode) <- bindPattern (Just next) env pat
    guardCode <- forM guard $ \condition -> do
      code <- compile bodyEnv TBool condition
      pure (code <> instruction (-1) ("ifeq " ++ next))
    bodyCode <- compile bodyEnv result body
    let arm =
          access "load" 1 value
            <> patternCode
            <> maybe mempty id guardCode
            <> bodyCode
            <> instruction 0 ("goto " ++ end)
    pure (arm, next)
  lastCode <- emitCases compile env result (NonEmpty.last cases :| [])
  let tryArm (arm, next) rest = alternatives arm (label next <> rest)
  pure $
    access "store" (-1) value
      <> foldr tryArm (access "load" 1 value <> lastCode) arms
      <> label end

module AstTestSupport (withoutSpans) where

import Data.Data (Data, cast, gmapT)
import Frontend.Ast

-- Grammar tests can compare tree shape independently of location tests.
withoutSpans :: Data a => a -> a
withoutSpans node
  | Just (ExprLocated _ inner) <- cast node,
    Just result <- cast (withoutSpans inner) = result
  | Just (PatternLocated _ inner) <- cast node,
    Just result <- cast (withoutSpans inner) = result
  | otherwise = gmapT withoutSpans node

module Acton.Types where

import Acton.Syntax (TFX, Type, Expr)
import Acton.TypeEnv (Env, TypeM, Constraints)

inferDefault :: Env -> TFX -> Type -> Expr -> TypeM (Constraints,Expr)

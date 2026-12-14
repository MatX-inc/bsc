module PoisonUtils where

-- utilities for generating and working with "poisoned" definitions

import Id
import PreIds
import CSyntax

mkPoisonedCDefn :: Id -> CQType -> CDefn
mkPoisonedCDefn i cqt = CValueSign (CDef i cqt [body])
  where pos = getPosition i
        body = CClause [] [] (CApply (CVar (idPrimPoisonedDefAt pos)) [name_expr])
        name_expr = CApply (CVar (idPrimGetNameAt pos)) [CVar i]
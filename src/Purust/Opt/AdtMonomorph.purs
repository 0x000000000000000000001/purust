-- | Whole-program, module-closed polymorphic ADT monomorphization on CoreFn.
-- |
-- | Specializes closed ground instantiations of polymorphic ADTs into monomorphic
-- | module-local enums so CodeGen inherits Perceus reuse, borrowing, and unboxed fields.
module Purust.Opt.AdtMonomorph
  ( module CollectReExport
  , monomorphizeAdts
  ) where

import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType, Module)
import Purust.Frontend.MuHost as MuHost
import Purust.Opt.AdtMonomorph.Collect (buildCtorToAdt, collectExternalRefs, collectPolyDataDecls)
import Purust.Opt.AdtMonomorph.Collect (eligiblePolyAdtKeys) as CollectReExport
import Purust.Opt.AdtMonomorph.Rewrite (monomorphizeModule)

-- | Specialize every module-closed ground instantiation of eligible polymorphic
-- | ADTs inside non-stdlib modules.
monomorphizeAdts :: Map String ExprType -> List (Module Ann) -> List (Module Ann)
monomorphizeAdts globalTypes modules =
  let
    polyDecls = collectPolyDataDecls modules
  in
    if Map.isEmpty polyDecls then modules
    else
      let
        ctorToAdt = buildCtorToAdt polyDecls
        ext = collectExternalRefs modules
      in
        List.fromFoldable (MuHost.parMap (monomorphizeModule polyDecls ctorToAdt globalTypes ext) (List.toUnfoldable modules :: Array (Module Ann)))

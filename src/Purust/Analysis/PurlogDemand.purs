-- | Whole-program Release declaration reachability and cross-module companion
-- | demand analysis powered by `Purlog` (zero-FFI SoA semi-naive Datalog).
-- |
-- | Runs only in `--release` with `--main <Module>` (never in `--dev` or `--lib`).
-- | Computes two exact sets over cached `ModuleReachabilitySummary` EDB facts:
-- |   1. `reachableDeclsByMod`: declarations transitively reachable from the entry
-- |      point, FFI back-references, `Test.Spec.Discovery`, and codegen intrinsics.
-- |   2. `extDemandedByMod`: live declarations referenced from another module (or
-- |      root/FFI), allowing intra-module-only bindings to suppress dead `pub`
-- |      cross-module companions while preserving local private optimizations.
module Purust.Analysis.PurlogDemand
  ( PurlogDemandResult
  , PurlogDemandStats
  , emptyPurlogDemand
  , computePurlogDemand
  , demandHashForModule
  , pruneModuleWithDemand
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Data.Array.ST as STArray
import Partial.Unsafe (unsafePartial)
import PureScript.Backend.Optimizer.CoreFn
  ( Ann
  , Bind(..)
  , Binding(..)
  , Expr(..)
  , Ident(..)
  , Module(..)
  )
import Purlog.Iteration
  ( advance1
  , complete1
  , fromJoin1_2StaticTo1
  , insert1
  , newVar1
  )
import Purlog.Relation
  ( join1_2To1
  , rel1FromST
  , rel1Rows
  , rel1Size
  , rel2FromST
  )
import Purust.Cache.Bin as Bin
import Purust.Threading.Reachability (ModuleReachabilitySummary)

type PurlogDemandStats =
  { totalDecls :: Int
  , liveDecls :: Int
  , deadDecls :: Int
  , liveExtDemanded :: Int
  , wholeMods :: Int
  }

type PurlogDemandResult =
  { enabled :: Boolean
  , reachableDeclsByMod :: Map String (Set String)
  , extDemandedByMod :: Map String (Set String)
  , wholeReachableMods :: Set String
  , stats :: PurlogDemandStats
  }

emptyPurlogDemand :: PurlogDemandResult
emptyPurlogDemand =
  { enabled: false
  , reachableDeclsByMod: Map.empty
  , extDemandedByMod: Map.empty
  , wholeReachableMods: Set.empty
  , stats: { totalDecls: 0, liveDecls: 0, deadDecls: 0, liveExtDemanded: 0, wholeMods: 0 }
  }

modKeyOf :: String -> String
modKeyOf = String.replaceAll (Pattern ".") (Replacement "_")

atStr :: Array String -> Int -> String
atStr arr i = unsafePartial (Array.unsafeIndex arr i)

atInt :: Array Int -> Int -> Int
atInt arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Core runtime/prelude modules whose helpers may be synthesized directly by
-- | PBO or Rust codegen when the module itself becomes reachable.
intrinsicWholeOnReachMods :: Set String
intrinsicWholeOnReachMods = Set.fromFoldable
  [ "Control.Applicative"
  , "Control.Apply"
  , "Control.Bind"
  , "Control.Category"
  , "Control.Monad"
  , "Control.Monad.Rec.Class"
  , "Control.Monad.ST.Internal"
  , "Control.Monad.ST.Ref"
  , "Control.Monad.ST.Uncurried"
  , "Control.Semigroupoid"
  , "Data.Argonaut.Decode.Internal.Record"
  , "Data.Array.ST"
  , "Data.Array.ST.Partial"
  , "Data.Boolean"
  , "Data.Bounded"
  , "Data.Char"
  , "Data.Either"
  , "Data.Eq"
  , "Data.EuclideanRing"
  , "Data.Float32"
  , "Data.Function"
  , "Data.Functor"
  , "Data.HeytingAlgebra"
  , "Data.Int"
  , "Data.Int.Bits"
  , "Data.Lazy"
  , "Data.Maybe"
  , "Data.Number"
  , "Data.Ord"
  , "Data.Ordering"
  , "Data.Ring"
  , "Data.Semigroup"
  , "Data.Semiring"
  , "Data.String.CodeUnits"
  , "Data.String.Common"
  , "Data.String.Regex"
  , "Data.String.Unsafe"
  , "Data.Tuple"
  , "Data.Unit"
  , "Effect"
  , "Effect.Aff"
  , "Effect.Exception"
  , "Effect.Ref"
  , "Effect.Uncurried"
  , "Effect.Unsafe"
  , "Foreign.Object.ST"
  , "Partial.Unsafe"
  , "Record.Builder"
  , "Record.Unsafe"
  , "Record.Unsafe.Union"
  , "Unsafe.Coerce"
  ]

-- | Specific helpers synthesized by codegen/opt passes when a larger stdlib
-- | module becomes reachable (without disabling dead-code pruning of its other
-- | unused bindings).
conditionalStdlibHelpers :: Map String (Array String)
conditionalStdlibHelpers = Map.fromFoldable
  [ Tuple "Data.List" [ "reverse", "filter", "length", "sortBy", "groupBy", "zipWith" ]
  , Tuple "Data.List.Types" [ "Cons", "Nil", "listMap", "functorList", "foldableList", "traversableList" ]
  , Tuple "Control.Monad.State.Trans" [ "applicativeStateT", "applyStateT", "monadStateT", "bindStateT", "functorStateT", "monadStateStateT" ]
  , Tuple "Data.Foldable" [ "foldl", "foldr", "foldMap", "foldMapDefaultL", "foldMapDefaultR", "foldM", "all", "any", "foldableArray", "foldlArray", "foldrArray" ]
  , Tuple "Data.FoldableWithIndex" [ "foldlWithIndex", "foldrWithIndex", "foldableWithIndexArray" ]
  , Tuple "Data.Traversable" [ "traverse", "sequence", "scanl", "traversableArray", "traverseArrayImpl" ]
  , Tuple "Data.TraversableWithIndex" [ "traverseWithIndex", "traverseWithIndexDefault", "traversableWithIndexArray" ]
  , Tuple "Data.FunctorWithIndex" [ "mapWithIndex", "mapWithIndexArray", "functorWithIndexArray" ]
  , Tuple "Data.Unfoldable" [ "unfoldr", "unfoldrArrayImpl", "replicate", "unfoldableArray" ]
  , Tuple "Data.Unfoldable1" [ "unfoldable1Array" ]
  , Tuple "Data.Enum" [ "enumFromTo", "enumInt", "fromEnum", "toEnum", "charToEnum", "toCharCode" ]
  ]

-- | Extra whole-module dependencies required by codegen runtime helpers when
-- | a specific module is reached (e.g. `emitMapRuntimeHelpers` in `Data.Map.Internal`).
conditionalWholeDeps :: Map String (Array String)
conditionalWholeDeps = Map.fromFoldable
  [ Tuple "Data.Map.Internal" [ "Data.Tuple", "Data.Maybe", "Data.Ord", "Data.Ordering" ]
  , Tuple "Data.List" [ "Data.List.Types", "Data.NonEmpty" ]
  , Tuple "Control.Monad.State.Trans" [ "Data.Identity", "Data.Tuple" ]
  ]

-- | Solve whole-program declaration reachability and cross-module export demand
-- | using `Purlog`'s unboxed SoA semi-naive Datalog engine.
computePurlogDemand :: String -> Array ModuleReachabilitySummary -> PurlogDemandResult
computePurlogDemand mainModule summaries =
  let
    byName = Map.fromFoldable (map (\s -> Tuple s.name s) summaries)
  in
    case Map.lookup mainModule byName of
      Nothing -> emptyPurlogDemand
      Just mainSum -> ST.run do
        let numMods = Array.length summaries
        let modNameArr = map _.name summaries
        let modIdByName = Map.fromFoldable (Array.mapWithIndex (\i s -> Tuple s.name i) summaries)
        let modIdByKey = Map.fromFoldable (Array.mapWithIndex (\i s -> Tuple (modKeyOf s.name) i) summaries)

        -- Intern every `(mod, ident)` symbol into a contiguous integer ID.
        declIdMapRef <- STRef.new (Map.empty :: Map String Int)
        declModBuf <- STArray.new
        declNameBuf <- STArray.new
        declCountRef <- STRef.new 0

        let
          internDecl modNm identNm = do
            let key = modNm <> "\x00" <> identNm
            m <- STRef.read declIdMapRef
            case Map.lookup key m of
              Just i -> pure i
              Nothing -> do
                i <- STRef.read declCountRef
                _ <- STRef.write (i + 1) declCountRef
                _ <- STRef.write (Map.insert key i m) declIdMapRef
                let mid = fromMaybe (-1) (Map.lookup modNm modIdByName)
                _ <- STArray.push mid declModBuf
                _ <- STArray.push identNm declNameBuf
                pure i

        rootDeclBuf <- STArray.new
        rootWholeModBuf <- STArray.new
        declRef0 <- STArray.new
        declRef1 <- STArray.new
        crossRef0 <- STArray.new
        crossRef1 <- STArray.new
        declMod0 <- STArray.new
        declMod1 <- STArray.new
        modDecls0 <- STArray.new
        modDecls1 <- STArray.new
        modWholeTarget0 <- STArray.new
        modWholeTarget1 <- STArray.new
        modHelperRef0 <- STArray.new
        modHelperRef1 <- STArray.new

        -- 1. Seed entry roots from `mainModule`.
        if Map.member "main" mainSum.declRefs || Array.elem "main" mainSum.foreignNames then do
          dId <- internDecl mainModule "main"
          void (STArray.push dId rootDeclBuf)
        else do
          let roots =
                if Array.null mainSum.exports then
                  Array.fromFoldable (Map.keys mainSum.declRefs) <> mainSum.foreignNames
                else
                  mainSum.exports
          ST.for 0 (Array.length roots) \i -> do
            dId <- internDecl mainModule (atStr roots i)
            void (STArray.push dId rootDeclBuf)

        -- 2. Populate EDB facts from all module summaries.
        let mbSpecDiscMid = Map.lookup "Test.Spec.Discovery" modIdByName
        ST.for 0 numMods \mid -> do
          let s = unsafePartial (Array.unsafeIndex summaries mid)
          let declEntries = Map.toUnfoldable s.declRefs :: Array (Tuple String (Array { mod :: String, ident :: String }))
          ST.for 0 (Array.length declEntries) \di -> do
            let Tuple callerNm refs = unsafePartial (Array.unsafeIndex declEntries di)
            callerId <- internDecl s.name callerNm
            _ <- STArray.push callerId declMod0
            _ <- STArray.push mid declMod1
            _ <- STArray.push mid modDecls0
            _ <- STArray.push callerId modDecls1
            ST.for 0 (Array.length refs) \ri -> do
              let r = unsafePartial (Array.unsafeIndex refs ri)
              calleeId <- internDecl r.mod r.ident
              _ <- STArray.push callerId declRef0
              _ <- STArray.push calleeId declRef1
              when (r.mod /= s.name) do
                _ <- STArray.push callerId crossRef0
                void (STArray.push calleeId crossRef1)

          -- Register foreign declarations so FFI reachability edges connect cleanly.
          ST.for 0 (Array.length s.foreignNames) \fi -> do
            fId <- internDecl s.name (atStr s.foreignNames fi)
            _ <- STArray.push fId declMod0
            _ <- STArray.push mid declMod1
            _ <- STArray.push mid modDecls0
            _ <- STArray.push fId modDecls1
            pure unit

          -- Modules with `.rs` FFI keep their own bindings when reached (local
          -- FFI code may call same-module helpers) and keep crates referenced
          -- by their FFI file intact so emitted FFI blocks always typecheck.
          let hasFfiFile = not s.ffiSummary.canSplit || not (Array.null s.ffiSummary.exports) || not (Array.null s.ffiSummary.wholeCrates)
          when hasFfiFile do
            _ <- STArray.push mid modWholeTarget0
            void (STArray.push mid modWholeTarget1)
            ST.for 0 (Array.length s.ffiSummary.wholeCrates) \ci -> do
              let mk = atStr s.ffiSummary.wholeCrates ci
              case Map.lookup mk modIdByKey of
                Just targetMid -> void (STArray.push targetMid rootWholeModBuf)
                Nothing -> pure unit
            ST.for 0 (Array.length s.ffiSummary.exports) \ei -> do
              let exp = unsafePartial (Array.unsafeIndex s.ffiSummary.exports ei)
              -- Any FFI export emitted in `s.rs` (even if not currently called
              -- from PureScript, or if it's a Rust-side helper) still gets compiled
              -- by rustc whenever crate `s` is reached, so keep its cross-crate
              -- helper references and referenced crates intact.
              ST.for 0 (Array.length exp.helperRefs) \hi -> do
                let hr = unsafePartial (Array.unsafeIndex exp.helperRefs hi)
                case Map.lookup hr.modKey modIdByKey of
                  Just tMid -> do
                    let tMod = atStr modNameArr tMid
                    let pfx = hr.modKey <> "_"
                    let shortSym = fromMaybe hr.sym (String.stripPrefix (Pattern pfx) hr.sym)
                    hId <- internDecl tMod shortSym
                    _ <- STArray.push mid modHelperRef0
                    void (STArray.push hId modHelperRef1)
                  Nothing -> pure unit
              ST.for 0 (Array.length exp.crates) \ci -> do
                let mk = atStr exp.crates ci
                case Map.lookup mk modIdByKey of
                  Just tMid -> do
                    _ <- STArray.push mid modWholeTarget0
                    void (STArray.push tMid modWholeTarget1)
                  Nothing -> pure unit

          -- Intrinsic runtime/prelude modules kept whole ONLY when reached.
          when (Set.member s.name intrinsicWholeOnReachMods) do
            _ <- STArray.push mid modWholeTarget0
            void (STArray.push mid modWholeTarget1)

          -- Conditional stdlib helpers kept ONLY when their defining module is reached.
          case Map.lookup s.name conditionalStdlibHelpers of
            Just hNames ->
              ST.for 0 (Array.length hNames) \hi -> do
                let hNm = atStr hNames hi
                when (Map.member hNm s.declRefs || Array.elem hNm s.foreignNames) do
                  hId <- internDecl s.name hNm
                  _ <- STArray.push mid modHelperRef0
                  void (STArray.push hId modHelperRef1)
            Nothing -> pure unit

          -- Conditional whole-module dependencies for runtime helper emission.
          case Map.lookup s.name conditionalWholeDeps of
            Just deps ->
              ST.for 0 (Array.length deps) \di ->
                case Map.lookup (atStr deps di) modIdByName of
                  Just depMid -> do
                    _ <- STArray.push mid modWholeTarget0
                    void (STArray.push depMid modWholeTarget1)
                  Nothing -> pure unit
            Nothing -> pure unit

          -- `Test.Spec.Discovery` dynamically discovers exported `spec` values.
          case mbSpecDiscMid of
            Just specDiscMid | s.name /= "Test.Spec.Discovery" && Array.elem "spec" s.exports -> do
              spId <- internDecl s.name "spec"
              _ <- STArray.push specDiscMid modHelperRef0
              void (STArray.push spId modHelperRef1)
            _ -> pure unit

        -- Freeze EDB relations into sorted SoA `Rel1`/`Rel2`.
        rRootDecl <- rel1FromST rootDeclBuf
        rRootWholeMod <- rel1FromST rootWholeModBuf
        rDeclRef <- rel2FromST declRef0 declRef1
        rCrossRef <- rel2FromST crossRef0 crossRef1
        rDeclMod <- rel2FromST declMod0 declMod1
        rModDecls <- rel2FromST modDecls0 modDecls1
        rModWholeTarget <- rel2FromST modWholeTarget0 modWholeTarget1
        rModHelperRef <- rel2FromST modHelperRef0 modHelperRef1

        -- 3. Stratum 0: semi-naive reachability fixpoint in `Purlog.Iteration`.
        vReachDecl <- newVar1
        vReachMod <- newVar1
        vWholeMod <- newVar1
        insert1 rRootDecl vReachDecl
        insert1 rRootWholeMod vWholeMod

        runningRef <- STRef.new true
        ST.while (STRef.read runningRef) do
          c1 <- advance1 vReachDecl
          c2 <- advance1 vReachMod
          c3 <- advance1 vWholeMod
          if not (c1 || c2 || c3) then
            void (STRef.write false runningRef)
          else do
            fromJoin1_2StaticTo1 vReachDecl rDeclRef 1 vReachDecl
            fromJoin1_2StaticTo1 vReachDecl rDeclMod 1 vReachMod
            fromJoin1_2StaticTo1 vReachMod rModWholeTarget 1 vWholeMod
            fromJoin1_2StaticTo1 vReachMod rModHelperRef 1 vReachDecl
            fromJoin1_2StaticTo1 vWholeMod rModDecls 1 vReachDecl

        reachDeclRel <- complete1 vReachDecl
        reachModRel <- complete1 vReachMod
        wholeModRel <- complete1 vWholeMod

        -- 4. Stratum 1: externally demanded live declarations (cross-module / root / FFI / whole).
        extBuf <- STArray.new
        let rootArr = rel1Rows rRootDecl
        ST.for 0 (Array.length rootArr) \i -> void (STArray.push (atInt rootArr i) extBuf)
        join1_2To1 (rel1Rows reachDeclRel) rCrossRef 1 extBuf
        join1_2To1 (rel1Rows reachModRel) rModHelperRef 1 extBuf
        join1_2To1 (rel1Rows wholeModRel) rModDecls 1 extBuf
        extDemRel <- rel1FromST extBuf

        -- 5. Decode integer IDs back into `Map String (Set String)`.
        declMods <- STArray.unsafeFreeze declModBuf
        declNames <- STArray.unsafeFreeze declNameBuf
        totalDecls <- STRef.read declCountRef

        let
          decodeDeclMap rel =
            let
              ids = rel1Rows rel
              addOne acc dId =
                let
                  mid = atInt declMods dId
                  nm = atStr declNames dId
                in
                  if mid < 0 || mid >= numMods then acc
                  else
                    let mName = atStr modNameArr mid
                    in Map.alter (\prev -> Just (Set.insert nm (fromMaybe Set.empty prev))) mName acc
            in foldl addOne Map.empty ids

          wholeModSet =
            foldl (\acc mid ->
              if mid < 0 || mid >= numMods then acc
              else Set.insert (atStr modNameArr mid) acc
            ) Set.empty (rel1Rows wholeModRel)

          liveDecls = rel1Size reachDeclRel
          liveExtDemanded = rel1Size extDemRel

        pure
          { enabled: true
          , reachableDeclsByMod: decodeDeclMap reachDeclRel
          , extDemandedByMod: decodeDeclMap extDemRel
          , wholeReachableMods: wholeModSet
          , stats:
              { totalDecls
              , liveDecls
              , deadDecls: max 0 (totalDecls - liveDecls)
              , liveExtDemanded
              , wholeMods: Set.size wholeModSet
              }
          }

-- | Stable per-module cache fingerprint capturing the module's live and
-- | externally demanded declaration sets so incremental cache hits stay sound.
demandHashForModule :: PurlogDemandResult -> String -> String
demandHashForModule demand modName =
  if not demand.enabled then
    "ALL"
  else if Set.member modName demand.wholeReachableMods then
    "WHOLE"
  else
    let
      live = Array.sort (Array.fromFoldable (fromMaybe Set.empty (Map.lookup modName demand.reachableDeclsByMod)))
      ext = Array.sort (Array.fromFoldable (fromMaybe Set.empty (Map.lookup modName demand.extDemandedByMod)))
    in
      if Array.null live && Array.null ext then
        "EMPTY"
      else
        Bin.sha256Utf8 (String.joinWith "," live <> "\x00" <> String.joinWith "," ext)

isCtorExpr :: Expr Ann -> Boolean
isCtorExpr = case _ of
  ExprConstructor _ _ _ _ -> true
  ExprTypeApp _ inner _ -> isCtorExpr inner
  _ -> false

-- | Prune unreachable non-constructor bindings from a `CoreFn` module and narrow
-- | `exports` to externally demanded symbols so dead `pub` cross-module companions
-- | are never generated for module-internal bindings.
pruneModuleWithDemand :: PurlogDemandResult -> Module Ann -> Module Ann
pruneModuleWithDemand demand mod@(Module m) =
  if not demand.enabled then
    mod
  else
    let
      dotted = unwrap m.name
    in
      if Set.member dotted demand.wholeReachableMods then
        mod
      else
        let
          liveSet = fromMaybe Set.empty (Map.lookup dotted demand.reachableDeclsByMod)
          extSet = fromMaybe Set.empty (Map.lookup dotted demand.extDemandedByMod)
          ctorNames = foldl collectCtors Set.empty m.decls
          collectCtors acc = case _ of
            NonRec (Binding _ (Ident nm) e) -> if isCtorExpr e then Set.insert nm acc else acc
            Rec bs -> foldl (\a (Binding _ (Ident nm) e) -> if isCtorExpr e then Set.insert nm a else a) acc bs
          keepBinding (Binding _ (Ident nm) e) = Set.member nm liveSet || isCtorExpr e
          prunedDecls = Array.mapMaybe (\bind -> case bind of
            NonRec b -> if keepBinding b then Just (NonRec b) else Nothing
            Rec bs ->
              let kept = Array.filter keepBinding bs
              in if Array.null kept then Nothing else Just (Rec kept)
          ) m.decls
          prunedExports = Array.filter (\id_@(Ident nm) ->
            Set.member nm extSet || Map.member id_ m.foreign || Set.member nm ctorNames
          ) m.exports
        in
          Module (m { decls = prunedDecls, exports = prunedExports })

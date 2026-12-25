-- | Automatic zero-boilerplate PursString <-> std::string::String and fast_exn boundary bridge for legacy `.rs` FFI files.
module Purust.Ffi.LegacyString
  ( adaptLegacyFfi
  , adaptLegacyStringFfi
  , adaptIdiomaticFuncN
  , isFastExnSafeMod
  , rewriteIdiomaticPursFuncStrings
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..))
import Purust.CodeGen (extractAllArgTypes, extractFinalRetType, sanitizeIdent)
import Purust.Ffi.Lexer (TokKind(..), Token, tokenize)
import Purust.Ffi.Parser (RustFn, RustTy(..), parseRustType)
import Purust.Ffi.Types (IdiomaticFfiConfig, asEffect, asUncurriedEffectFn, asUncurriedPureFn)

type LegacyParam =
  { ty :: RustTy
  , tyToks :: Array Token
  , rawTy :: String
  }

type LegacyFn =
  { rustName :: String
  , nameStart :: Int
  , nameEnd :: Int
  , params :: Array LegacyParam
  , retTy :: RustTy
  , rawRetTy :: String
  }

data LegacyFastExnGuard
  = NoFastExnGuard
  | GuardEffect
  | GuardEffectNested
  | GuardEffectFn Int
  | GuardFnEffect Int
  | GuardFnEffectNested Int

isFastExnSafeMod :: String -> Boolean
isFastExnSafeMod modName =
  modName == "Effect"
    || modName == "Effect_Exception"
    || modName == "Effect_Uncurried"
    || modName == "Effect_Ref"
    || modName == "Effect_Unsafe"
    || modName == "Control_Monad_ST_Internal"
    || modName == "Data_Array_ST"
    || modName == "Foreign_Object_ST"

classifyLegacyFastExnGuard :: IdiomaticFfiConfig -> ExprType -> Int -> LegacyFastExnGuard
classifyLegacyFastExnGuard cfg psTy rustParamCount =
  let
    argTypes = extractAllArgTypes psTy
    retType = extractFinalRetType psTy
  in if Array.length argTypes /= rustParamCount then NoFastExnGuard
     else case asEffect cfg retType of
       Just inner ->
         if isJust (asEffect cfg inner) then GuardEffectNested else GuardEffect
       Nothing -> case asUncurriedEffectFn retType of
         Just { arity } | arity >= 1 && arity <= 10 -> GuardEffectFn arity
         _ -> case asUncurriedPureFn retType of
           Just { arity, ret } | arity >= 1 && arity <= 10 ->
             case asEffect cfg ret of
               Just inner ->
                 if isJust (asEffect cfg inner) then GuardFnEffectNested arity else GuardFnEffect arity
               Nothing -> NoFastExnGuard
           _ -> NoFastExnGuard

isValueRetTy :: RustTy -> Boolean
isValueRetTy = case _ of
  RValue false -> true
  _ -> false

guardForFn :: IdiomaticFfiConfig -> Boolean -> Map String ExprType -> LegacyFn -> LegacyFastExnGuard
guardForFn cfg enableFastExnGuard psTyByRustName fn =
  if not enableFastExnGuard || not (isValueRetTy fn.retTy) then NoFastExnGuard
  else case Map.lookup fn.rustName psTyByRustName of
    Just psTy -> classifyLegacyFastExnGuard cfg psTy (Array.length fn.params)
    Nothing -> NoFastExnGuard

hasGuard :: LegacyFastExnGuard -> Boolean
hasGuard = case _ of
  NoFastExnGuard -> false
  _ -> true

-- | Adapt legacy `.rs` FFI files for both `PursString` <-> `String` signatures
-- | and `fast_exn` `PureBoundaryGuard` isolation on foreign `Effect` boundaries.
adaptLegacyFfi :: IdiomaticFfiConfig -> Map Ident (Maybe ExprType) -> Set String -> String -> String
adaptLegacyFfi cfg foreignMap legacyNames rustSource =
  let
    enableFastExnGuard =
      not (isFastExnSafeMod cfg.modName)
        && not (String.contains (Pattern "fast_exn") rustSource)
    psTyByRustName = Map.fromFoldable $
      Array.mapMaybe (\(Tuple (Ident rawName) mbTy) ->
        map (\ty -> Tuple (cfg.modPrefix <> sanitizeIdent rawName) ty) mbTy
      ) (Map.toUnfoldable foreignMap :: Array (Tuple Ident (Maybe ExprType)))
    hasAnyEffectForeign = enableFastExnGuard && Array.any (\psTy ->
      let retType = extractFinalRetType psTy
      in isJust (asEffect cfg retType)
           || isJust (asUncurriedEffectFn retType)
           || (case asUncurriedPureFn retType of
                 Just { ret } -> isJust (asEffect cfg ret)
                 Nothing -> false)
    ) (Array.fromFoldable (Map.values psTyByRustName))
    hasLegacyArrayBuffer = String.contains (Pattern "Purs_Data_ArrayBuffer_Types::ArrayBuffer") rustSource
  in if not (String.contains (Pattern "String") rustSource) && not hasLegacyArrayBuffer && not hasAnyEffectForeign then
    rustSource
  else
    let
      toks = tokenize rustSource
      fns = scanLegacyFns cfg.modPrefix legacyNames rustSource toks
      annotated = map (\fn -> { fn, guard: guardForFn cfg enableFastExnGuard psTyByRustName fn }) fns
      toWrap = Array.filter (\item -> needsStringWrap item.fn || hasGuard item.guard) annotated
    in
      if Array.null toWrap then
        rustSource
      else
        let
          chars = SCU.toCharArray rustSource
          totalLen = Array.length chars
          renames = Array.sortBy (\a b -> compare a.start b.start) $
            map (\{ fn } -> { start: fn.nameStart, end: fn.nameEnd, rep: "__purust_legacy_" <> fn.rustName }) toWrap
          step { pos, parts } r =
            if r.start < pos then { pos, parts }
            else { pos: r.end, parts: Array.snoc (Array.snoc parts (SCU.fromCharArray (Array.slice pos r.start chars))) r.rep }
          rewritten = foldl step { pos: 0, parts: [] } renames
          body = String.joinWith "" (Array.snoc rewritten.parts (SCU.fromCharArray (Array.slice rewritten.pos totalLen chars)))
          wrappers = String.joinWith "\n\n" (map (\item -> emitLegacyWrapper rustSource item.guard item.fn) toWrap)
        in
          body <> "\n\n" <> wrappers <> "\n"

-- | Wrap legacy `pub fn <modPrefix><name>` definitions whose signature uses
-- | `std::string::String` so callers using `purust_core::PursString` (and legacy
-- | Rust callers passing `String`) both compile seamlessly.
adaptLegacyStringFfi :: String -> Set String -> String -> String
adaptLegacyStringFfi modPrefix legacyNames rustSource =
  if not (String.contains (Pattern "String") rustSource) then
    rustSource
  else
    let
      toks = tokenize rustSource
      fns = scanLegacyFns modPrefix legacyNames rustSource toks
      toWrap = Array.filter needsStringWrap fns
    in
      if Array.null toWrap then
        rustSource
      else
        let
          chars = SCU.toCharArray rustSource
          totalLen = Array.length chars
          renames = Array.sortBy (\a b -> compare a.start b.start) $
            map (\fn -> { start: fn.nameStart, end: fn.nameEnd, rep: "__purust_legacy_" <> fn.rustName }) toWrap
          step { pos, parts } r =
            if r.start < pos then { pos, parts }
            else { pos: r.end, parts: Array.snoc (Array.snoc parts (SCU.fromCharArray (Array.slice pos r.start chars))) r.rep }
          rewritten = foldl step { pos: 0, parts: [] } renames
          body = String.joinWith "" (Array.snoc rewritten.parts (SCU.fromCharArray (Array.slice rewritten.pos totalLen chars)))
          wrappers = String.joinWith "\n\n" (map (emitLegacyWrapper rustSource NoFastExnGuard) toWrap)
        in
          body <> "\n\n" <> wrappers <> "\n"

isTargetLegacyName :: String -> Set String -> String -> Boolean
isTargetLegacyName modPrefix legacyNames name =
  Set.member name legacyNames
    || (String.indexOf (Pattern modPrefix) name == Just 0
          && (hasSuffix "_now" name || hasSuffix "_fast" name))
  where
  hasSuffix suf s =
    let sl = SCU.length suf
        tl = SCU.length s
    in tl > sl && SCU.drop (tl - sl) s == suf

tyHasLegacyString :: RustTy -> Boolean
tyHasLegacyString = case _ of
  RString -> true
  RFuncN { args, ret } -> Array.any isRString args || isRString ret
  _ -> false

isRString :: RustTy -> Boolean
isRString RString = true
isRString _ = false

isLegacyArrayBufferRust :: String -> RustTy -> Boolean
isLegacyArrayBufferRust rawTy = case _ of
  RSmartPtr { kind, inner: RNamed "ArrayBuffer" [] }
    | (kind == "Rc" || kind == "Arc")
    && String.contains (Pattern "Purs_Data_ArrayBuffer_Types::ArrayBuffer") rawTy -> true
  _ -> false

needsStringWrap :: LegacyFn -> Boolean
needsStringWrap fn =
  isRString fn.retTy
    || isLegacyArrayBufferRust fn.rawRetTy fn.retTy
    || Array.any (\p -> tyHasLegacyString p.ty || isLegacyArrayBufferRust p.rawTy p.ty) fn.params

emitLegacyWrapper :: String -> LegacyFastExnGuard -> LegacyFn -> String
emitLegacyWrapper rustSource exnGuard fn =
  let
    legacyTarget = "__purust_legacy_" <> fn.rustName
    adaptedParams = Array.mapWithIndex (adaptLegacyParam rustSource) fn.params
    paramDecls = String.joinWith ", " (map _.decl adaptedParams)
    callArgs = String.joinWith ", " (map _.callArg adaptedParams)
    callExpr = legacyTarget <> "(" <> callArgs <> ")"
    guardedCallExpr = case exnGuard of
      NoFastExnGuard -> callExpr
      GuardEffect -> "purust_core::ffi_fast_exn::guard_effect_thunk(" <> callExpr <> ")"
      GuardEffectNested -> "purust_core::ffi_fast_exn::guard_effect_thunk_nested(" <> callExpr <> ")"
      GuardEffectFn arity -> "purust_core::ffi_fast_exn::guard_effect_fn_" <> show arity <> "(" <> callExpr <> ")"
      GuardFnEffect arity -> "purust_core::ffi_fast_exn::guard_fn_effect_thunk_" <> show arity <> "(" <> callExpr <> ")"
      GuardFnEffectNested arity -> "purust_core::ffi_fast_exn::guard_fn_effect_thunk_nested_" <> show arity <> "(" <> callExpr <> ")"
    Tuple retDecl retBody = case fn.retTy of
      RString -> Tuple " -> purust_core::PursString" ("purust_core::PursString::from_std_string(" <> callExpr <> ")")
      RUnit -> Tuple "" callExpr
      _ | isLegacyArrayBufferRust fn.rawRetTy fn.retTy ->
        Tuple " -> std::rc::Rc<Vec<u8>>" ("purust_core::mk_bytes_shared((" <> callExpr <> ").0.clone())")
      _ ->
        if fn.rawRetTy == "" then Tuple "" guardedCallExpr
        else Tuple (" -> " <> fn.rawRetTy) guardedCallExpr
  in
    "#[inline(always)]\n" <>
    "pub fn " <> fn.rustName <> "(" <> paramDecls <> ")" <> retDecl <> " {\n" <>
    "    " <> retBody <> "\n" <>
    "}"

adaptLegacyParam :: String -> Int -> LegacyParam -> { decl :: String, callArg :: String }
adaptLegacyParam rustSource idx p =
  let argName = "a" <> show idx
  in case p.ty of
    RString ->
      { decl: "mut " <> argName <> ": impl Into<String>"
      , callArg: argName <> ".into()"
      }
    RFuncN { arity, args, ret } | Array.any isRString args || isRString ret ->
      let
        declTy = replaceRawStringWithPurs rustSource p.tyToks
        innerParams = Array.mapWithIndex (\j aty ->
          if isRString aty then "mut _lf" <> show j <> ": String"
          else "_lf" <> show j
        ) args
        innerCallArgs = Array.mapWithIndex (\j aty ->
          if isRString aty then "purust_core::PursString::from_std_string(_lf" <> show j <> ")"
          else "_lf" <> show j
        ) args
        innerCall = "(" <> argName <> ").invoke(" <> String.joinWith ", " innerCallArgs <> ")"
        innerBody = if isRString ret then "(" <> innerCall <> ").into_std_string()" else innerCall
      in
        { decl: argName <> ": " <> declTy
        , callArg:
            "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |"
              <> String.joinWith ", " innerParams <> "| { " <> innerBody <> " }))"
        }
    _ | isLegacyArrayBufferRust p.rawTy p.ty ->
      { decl: argName <> ": std::rc::Rc<Vec<u8>>"
      , callArg: "std::rc::Rc::new(Purs_Data_ArrayBuffer_Types::ArrayBuffer((*" <> argName <> ").clone()))"
      }
    _ ->
      { decl: argName <> ": " <> p.rawTy
      , callArg: argName
      }

replaceRawStringWithPurs :: String -> Array Token -> String
replaceRawStringWithPurs rustSource toks = case Array.head toks, Array.last toks of
  Just firstTok, Just lastTok ->
    let
      baseStart = firstTok.start
      baseEnd = lastTok.end
      isStandaloneString i tok = case tok.kind of
        TokIdent "String" "String" ->
          let prevIsColonColon = case Array.index toks (i - 1) of
                Just { kind: TokPunct "::" } -> true
                _ -> false
              prevIsStdString = case Array.index toks (i - 4), Array.index toks (i - 3), Array.index toks (i - 2), Array.index toks (i - 1) of
                Just { kind: TokIdent _ "std" }, Just { kind: TokPunct "::" }, Just { kind: TokIdent _ "string" }, Just { kind: TokPunct "::" } -> true
                _, _, _, _ -> false
          in not prevIsColonColon || prevIsStdString
        _ -> false
      reps = Array.catMaybes $ Array.mapWithIndex (\i tok ->
        if isStandaloneString i tok then Just { start: tok.start, end: tok.end } else Nothing
      ) toks
      step { pos, out } r =
        { pos: r.end, out: out <> SCU.slice pos r.start rustSource <> "purust_core::PursString" }
      final = foldl step { pos: baseStart, out: "" } reps
    in final.out <> SCU.slice final.pos baseEnd rustSource
  _, _ -> ""

scanLegacyFns :: String -> Set String -> String -> Array Token -> Array LegacyFn
scanLegacyFns modPrefix legacyNames rustSource toks = go 0 0 []
  where
  n = Array.length toks
  tokAt k = Array.index toks k
  isId s = case _ of
    Just { kind: TokIdent _ c } -> c == s
    _ -> false
  isP s = case _ of
    Just { kind: TokPunct p } -> p == s
    _ -> false

  go i depth acc
    | i >= n = acc
    | depth > 0 = case tokAt i of
        Just { kind: TokPunct "{" } -> go (i + 1) (depth + 1) acc
        Just { kind: TokPunct "}" } -> go (i + 1) (depth - 1) acc
        _ -> go (i + 1) depth acc
    | isP "{" (tokAt i) = go (i + 1) (depth + 1) acc
    | isId "pub" (tokAt i) =
        let
          afterPub = skipVisibility (i + 1)
          afterQual = skipFnQuals afterPub
        in
          if isId "fn" (tokAt afterQual) then
            case parseLegacyFn (afterQual + 1) of
              Tuple (Just fn) nextIdx -> go nextIdx 0 (Array.snoc acc fn)
              Tuple Nothing nextIdx -> go nextIdx 0 acc
          else
            go (i + 1) 0 acc
    | otherwise = go (i + 1) 0 acc

  skipVisibility k
    | isP "(" (tokAt k) = skipBalanced "(" ")" k
    | otherwise = k

  skipFnQuals k
    | isId "async" (tokAt k) || isId "unsafe" (tokAt k) || isId "const" (tokAt k) = skipFnQuals (k + 1)
    | isId "extern" (tokAt k) = case tokAt (k + 1) of
        Just { kind: TokStr _ } -> skipFnQuals (k + 2)
        _ -> skipFnQuals (k + 1)
    | otherwise = k

  parseLegacyFn nameIdx = case tokAt nameIdx of
    Just nameTok@{ kind: TokIdent raw _ }
      | isTargetLegacyName modPrefix legacyNames raw
      , isP "(" (tokAt (nameIdx + 1)) ->
          let
            openParen = nameIdx + 1
            closeParen = skipBalanced "(" ")" openParen
            paramGroups = splitTopLevel (openParen + 1) (closeParen - 1)
            params = Array.mapMaybe parseParamGroup paramGroups
            { retTy, rawRetTy, afterRet } =
              if isP "->" (tokAt closeParen) then
                let
                  retEnd = findRetEnd (closeParen + 1)
                  retToks = Array.slice (closeParen + 1) retEnd toks
                in { retTy: parseRustType retToks, rawRetTy: sliceToks rustSource retToks, afterRet: retEnd }
              else
                { retTy: RUnit, rawRetTy: "", afterRet: closeParen }
            bodyEnd = skipToBodyEnd afterRet
          in
            if Array.length params == Array.length paramGroups then
              Tuple
                (Just
                  { rustName: raw
                  , nameStart: nameTok.start
                  , nameEnd: nameTok.end
                  , params
                  , retTy
                  , rawRetTy
                  })
                bodyEnd
            else
              Tuple Nothing bodyEnd
    _ -> Tuple Nothing (nameIdx + 1)

  parseParamGroup group =
    let
      ts0 = stripAttrs group
      ts1 = case Array.head ts0 of
        Just { kind: TokIdent _ "mut" } -> Array.drop 1 ts0
        _ -> ts0
    in case findColon ts1 of
      Nothing -> Nothing
      Just ci ->
        let tyToks = Array.drop (ci + 1) ts1
        in Just { ty: parseRustType tyToks, tyToks, rawTy: sliceToks rustSource tyToks }

  stripAttrs ts = case Array.index ts 0, Array.index ts 1 of
    Just { kind: TokPunct "#" }, Just { kind: TokPunct "[" } ->
      let goA k d
            | k >= Array.length ts = k
            | Just { kind: TokPunct "[" } <- Array.index ts k = goA (k + 1) (d + 1)
            | Just { kind: TokPunct "]" } <- Array.index ts k = if d <= 1 then k + 1 else goA (k + 1) (d - 1)
            | otherwise = goA (k + 1) d
      in stripAttrs (Array.drop (goA 2 1) ts)
    _, _ -> ts

  findColon ts = goC 0 0
    where
    goC k d
      | k >= Array.length ts = Nothing
      | otherwise = case Array.index ts k of
          Just { kind: TokPunct ":" } | d == 0 -> Just k
          Just { kind: TokPunct p } | p == "(" || p == "[" || p == "{" || p == "<" -> goC (k + 1) (d + 1)
          Just { kind: TokPunct p } | p == ")" || p == "]" || p == "}" || p == ">" -> goC (k + 1) (max 0 (d - 1))
          _ -> goC (k + 1) d

  splitTopLevel start end = goS start 0 [] []
    where
    goS k d cur acc
      | k >= end = if Array.null cur then acc else Array.snoc acc cur
      | otherwise = case tokAt k of
          Nothing -> if Array.null cur then acc else Array.snoc acc cur
          Just t -> case t.kind of
            TokPunct "," | d == 0 -> goS (k + 1) 0 [] (if Array.null cur then acc else Array.snoc acc cur)
            TokPunct p | p == "(" || p == "[" || p == "{" || p == "<" -> goS (k + 1) (d + 1) (Array.snoc cur t) acc
            TokPunct p | p == ")" || p == "]" || p == "}" || p == ">" -> goS (k + 1) (max 0 (d - 1)) (Array.snoc cur t) acc
            _ -> goS (k + 1) d (Array.snoc cur t) acc

  findRetEnd k = goR k 0
    where
    goR idx d
      | idx >= n = idx
      | d == 0 && (isP "{" (tokAt idx) || isP ";" (tokAt idx) || isId "where" (tokAt idx)) = idx
      | otherwise = case tokAt idx of
          Just { kind: TokPunct p } | p == "(" || p == "[" || p == "<" -> goR (idx + 1) (d + 1)
          Just { kind: TokPunct p } | p == ")" || p == "]" || p == ">" -> goR (idx + 1) (max 0 (d - 1))
          _ -> goR (idx + 1) d

  skipToBodyEnd k = goB k
    where
    goB idx
      | idx >= n = idx
      | isP ";" (tokAt idx) = idx + 1
      | isP "{" (tokAt idx) = skipBalanced "{" "}" idx
      | otherwise = goB (idx + 1)

  skipBalanced open close k = goBal (k + 1) 1
    where
    goBal idx d
      | idx >= n = idx
      | isP open (tokAt idx) = goBal (idx + 1) (d + 1)
      | isP close (tokAt idx) = if d <= 1 then idx + 1 else goBal (idx + 1) (d - 1)
      | otherwise = goBal (idx + 1) d

sliceToks :: String -> Array Token -> String
sliceToks src ts = case Array.head ts, Array.last ts of
  Just a, Just b -> SCU.slice a.start b.end src
  _, _ -> ""

-- | Adapt a raw `purust_core::FuncN<...>` parameter in idiomatic FFI when any
-- | slot uses Rust `String` while the PureScript ABI slot uses `PursString`.
adaptIdiomaticFuncN :: Int -> Array RustTy -> RustTy -> String -> String -> String
adaptIdiomaticFuncN arity args ret abiTy varExpr
  | not (String.contains (Pattern "PursString") abiTy) = varExpr
  | not (Array.any isRString args || isRString ret) = varExpr
  | otherwise =
      let
        innerParams = Array.mapWithIndex (\j aty ->
          if isRString aty then "mut _lf" <> show j <> ": String"
          else "_lf" <> show j
        ) args
        innerCallArgs = Array.mapWithIndex (\j aty ->
          if isRString aty then "purust_core::PursString::from_std_string(_lf" <> show j <> ")"
          else "_lf" <> show j
        ) args
        innerCall = "(" <> varExpr <> ").invoke(" <> String.joinWith ", " innerCallArgs <> ")"
        innerBody = if isRString ret then "(" <> innerCall <> ").into_std_string()" else innerCall
      in
        "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |"
          <> String.joinWith ", " innerParams <> "| { " <> innerBody <> " }))"

-- | When an idiomatic `.rs` file takes a raw `FuncN<..., String, ...>` callback
-- | and passes a PureScript-ABI `Purs_*` call result directly into it, keep that
-- | callback slot typed as `purust_core::PursString` inside `mod __purust_ffi`.
rewriteIdiomaticPursFuncStrings :: String -> Array RustFn -> { source :: String, fns :: Array RustFn }
rewriteIdiomaticPursFuncStrings rustSource fns
  | not (String.contains (Pattern "String") rustSource && String.contains (Pattern "Purs_") rustSource) =
      { source: rustSource, fns }
  | otherwise =
      let
        toks = tokenize rustSource
        hasPursArg pName = goCall 0
          where
          n = Array.length toks
          goCall i
            | i + 2 >= n = false
            | Just { kind: TokIdent _ n0 } <- Array.index toks i
            , n0 == pName
            , Just { kind: TokPunct "(" } <- Array.index toks (i + 1)
            , Just { kind: TokIdent _ callee } <- Array.index toks (i + 2)
            , String.indexOf (Pattern "Purs_") callee == Just 0 = true
            | otherwise = goCall (i + 1)
        fnMatches = Array.mapMaybe (\fn ->
          if not fn.isPub then Nothing
          else
            let
              matched = Array.mapMaybe (\p -> case p.ty of
                RFuncN { args } | Array.any isRString args && hasPursArg p.name -> Just p.name
                _ -> Nothing
              ) fn.params
            in if Array.null matched then Nothing else Just (Tuple fn.rustName (Set.fromFoldable matched))
        ) fns
      in if Array.null fnMatches then { source: rustSource, fns }
         else
           let
             matchMap = Map.fromFoldable fnMatches
             updatedFns = map (\fn -> case Map.lookup fn.rustName matchMap of
               Nothing -> fn
               Just pSet -> fn
                 { params = map (\p ->
                     if Set.member p.name pSet then case p.ty of
                       RFuncN f -> p { ty = RFuncN (f { args = map (\a -> if isRString a then RNamed "PursString" [] else a) f.args }) }
                       _ -> p
                     else p
                   ) fn.params
                 }
             ) fns
             chars = SCU.toCharArray rustSource
             totalLen = Array.length chars
             reps = collectParamStringReps rustSource toks matchMap
             sortedReps = Array.sortBy (\a b -> compare a.start b.start) reps
             step { pos, parts } r =
               if r.start < pos then { pos, parts }
               else { pos: r.end, parts: Array.snoc (Array.snoc parts (SCU.fromCharArray (Array.slice pos r.start chars))) r.rep }
             rewritten = foldl step { pos: 0, parts: [] } sortedReps
             newSource = String.joinWith "" (Array.snoc rewritten.parts (SCU.fromCharArray (Array.slice rewritten.pos totalLen chars)))
           in { source: newSource, fns: updatedFns }

collectParamStringReps
  :: String
  -> Array Token
  -> Map.Map String (Set String)
  -> Array { start :: Int, end :: Int, rep :: String }
collectParamStringReps rustSource toks matchMap = go 0 0 []
  where
  n = Array.length toks
  tokAt k = Array.index toks k
  isId s = case _ of
    Just { kind: TokIdent _ c } -> c == s
    _ -> false
  isP s = case _ of
    Just { kind: TokPunct p } -> p == s
    _ -> false
  skipBal open close k = goB (k + 1) 1
    where
    goB idx d
      | idx >= n = idx
      | isP open (tokAt idx) = goB (idx + 1) (d + 1)
      | isP close (tokAt idx) = if d <= 1 then idx + 1 else goB (idx + 1) (d - 1)
      | otherwise = goB (idx + 1) d
  skipAng k = if isP "<" (tokAt k) then skipBal "<" ">" k else k
  skipVis k = if isP "(" (tokAt k) then skipBal "(" ")" k else k
  skipQual k
    | isId "async" (tokAt k) || isId "unsafe" (tokAt k) || isId "const" (tokAt k) = skipQual (k + 1)
    | otherwise = k
  splitTop start end = goS start 0 [] []
    where
    goS k d cur acc
      | k >= end = if Array.null cur then acc else Array.snoc acc cur
      | otherwise = case tokAt k of
          Nothing -> if Array.null cur then acc else Array.snoc acc cur
          Just t -> case t.kind of
            TokPunct "," | d == 0 -> goS (k + 1) 0 [] (if Array.null cur then acc else Array.snoc acc cur)
            TokPunct p | p == "(" || p == "[" || p == "{" || p == "<" -> goS (k + 1) (d + 1) (Array.snoc cur t) acc
            TokPunct p | p == ")" || p == "]" || p == "}" || p == ">" -> goS (k + 1) (max 0 (d - 1)) (Array.snoc cur t) acc
            _ -> goS (k + 1) d (Array.snoc cur t) acc
  findCol ts = goC 0 0
    where
    goC k d
      | k >= Array.length ts = Nothing
      | otherwise = case Array.index ts k of
          Just { kind: TokPunct ":" } | d == 0 -> Just k
          Just { kind: TokPunct p } | p == "(" || p == "[" || p == "{" || p == "<" -> goC (k + 1) (d + 1)
          Just { kind: TokPunct p } | p == ")" || p == "]" || p == "}" || p == ">" -> goC (k + 1) (max 0 (d - 1))
          _ -> goC (k + 1) d
  paramNameOf group = case Array.head group of
    Just { kind: TokIdent _ "mut" } -> case Array.index group 1 of
      Just { kind: TokIdent _ nm } -> Just nm
      _ -> Nothing
    Just { kind: TokIdent _ nm } -> Just nm
    _ -> Nothing
  go i depth acc
    | i >= n = acc
    | depth > 0 = case tokAt i of
        Just { kind: TokPunct "{" } -> go (i + 1) (depth + 1) acc
        Just { kind: TokPunct "}" } -> go (i + 1) (depth - 1) acc
        _ -> go (i + 1) depth acc
    | isP "{" (tokAt i) = go (i + 1) (depth + 1) acc
    | isId "pub" (tokAt i) =
        let afterQ = skipQual (skipVis (i + 1))
        in if isId "fn" (tokAt afterQ) then
          case tokAt (afterQ + 1) of
            Just { kind: TokIdent raw _ } -> case Map.lookup raw matchMap of
              Just pSet ->
                let
                  openP = skipAng (afterQ + 2)
                in if isP "(" (tokAt openP) then
                  let
                    closeP = skipBal "(" ")" openP
                    groups = splitTop (openP + 1) (closeP - 1)
                    groupReps = Array.mapMaybe (\g -> do
                      nm <- paramNameOf g
                      if not (Set.member nm pSet) then Nothing
                      else do
                        ci <- findCol g
                        let tyToks = Array.drop (ci + 1) g
                        firstT <- Array.head tyToks
                        lastT <- Array.last tyToks
                        Just { start: firstT.start, end: lastT.end, rep: replaceRawStringWithPurs rustSource tyToks }
                    ) groups
                  in go closeP 0 (acc <> groupReps)
                else go (afterQ + 2) 0 acc
              Nothing -> go (afterQ + 2) 0 acc
            _ -> go (afterQ + 1) 0 acc
        else go (i + 1) 0 acc
    | otherwise = go (i + 1) 0 acc

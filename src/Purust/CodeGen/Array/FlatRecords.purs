-- | General flat unboxed Array Record codegen: produces and consumes contiguous
-- | Vec<Record_R> inside NativeArrayOwner::FlatRecords (preserving 24-byte Value),
-- | with Perceus Rc::get_mut in-place map/mapWithIndex reuse and directRecPtrVars.
module Purust.CodeGen.Array.FlatRecords
  ( resolveClosedRec
  , resolveFlatRec
  , tryEmitFlatRecMapBody
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.Analysis.RecordLayouts (isFlatArrayRecord)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

resolveClosedRec
  :: ReuseContext
  -> Map.Map String String
  -> ExprType
  -> Maybe { structName :: String, fieldSet :: Set String }
resolveClosedRec reuseContext renames ty =
  if reuseContext.devMode then Nothing
  else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes ty of
    Just rec | rec.structName /= "Record_a" -> Just rec
    _ -> Nothing

resolveFlatRec
  :: ReuseContext
  -> Map.Map String String
  -> ExprType
  -> Maybe { structName :: String, fieldSet :: Set String }
resolveFlatRec reuseContext renames ty =
  if reuseContext.devMode then Nothing
  else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes ty of
    Just rec | rec.structName /= "Record_a" && isFlatArrayRecord reuseContext.typedRecordLayouts rec.structName (Array.fromFoldable rec.fieldSet) -> Just rec
    _ -> Nothing

type FlatRecMapInput =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , currentMod :: String
  , allZeroArity :: Set String
  , baseCtx :: ReuseContext
  , argLoop :: Maybe LoopContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , loopBound :: Map.Map String ExprType
  , alive :: Set String
  , loopAlive :: Set String
  , outerFree :: Set String
  , withIndex :: Boolean
  , idxParam :: String
  , elParam :: String
  , elTy :: ExprType
  , outBodyTy :: ExprType
  , body :: NeutralExpr
  , arr :: NeutralExpr
  , arrCode :: String
  , boxToWithAlive :: ExprType -> Map.Map String ExprType -> Set String -> NeutralExpr -> String
  }

-- | Emit the sequential body of `map` / `mapWithIndex` (assuming `let mut __map_arr`
-- | is already bound by the caller) producing and/or consuming flat `Vec<Record_R>`:
-- | - Same input/output closed record: Perceus `try_mut_flat_records` in-place
-- |   mutation (0 allocs when unique) + shared `&[R]` fast path + cold fallback.
-- | - Different closed record output: flat `Vec<Record_B>` output with `&[R]` input
-- |   when input is also a closed record.
-- | - Closed record input -> scalar/boxed output: fast `&[Record_A]` read loop,
-- |   falling back cleanly to the caller's boxed/borrowed `fallbackSeq`.
tryEmitFlatRecMapBody :: FlatRecMapInput -> String -> Maybe String
tryEmitFlatRecMapBody i fallbackSeq =
  if i.baseCtx.devMode then Nothing
  else
    let
      mbInRec = resolveFlatRec i.baseCtx i.renames i.elTy
      mbOutRec = resolveFlatRec i.baseCtx i.renames i.outBodyTy
      shadowed = shadowReuseVars (if i.withIndex then [ i.elParam, i.idxParam ] else [ i.elParam ]) i.baseCtx
      bindIdx = if i.withIndex && i.idxParam /= "_" then "                let mut " <> i.idxParam <> ": i64 = __map_i as i64;\n" else ""
      iterHead sl pat =
        if i.withIndex then "            for (__map_i, " <> pat <> ") in " <> sl <> ".iter().enumerate() {\n"
        else "            for " <> pat <> " in " <> sl <> ".iter() {\n"
      iterMutHead sl pat =
        if i.withIndex then "            for (__map_i, " <> pat <> ") in " <> sl <> ".iter_mut().enumerate() {\n"
        else "            for " <> pat <> " in " <> sl <> ".iter_mut() {\n"
      iterBoxHead =
        if i.withIndex then "            for (__map_i, __map_el) in __map_arr.array_iter().enumerate() {\n"
        else "            for __map_el in __map_arr.array_iter() {\n"
    in case mbInRec, mbOutRec of
      Just inRec, Just outRec | inRec.structName == outRec.structName && i.elParam /= "_" ->
        let
          sn = inRec.structName
          slotVar = "__fr_slot_" <> i.elParam
          flatReuse = shadowed
            { directRecPtrVars = Map.insert i.elParam { structName: sn, fieldSet: inRec.fieldSet, ptrVar: slotVar, isMut: false, stSlot: Nothing } shadowed.directRecPtrVars
            , targetUnboxedRet = Just (UnboxedClosedRecord sn)
            }
          flatBody = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity flatReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
          coldReuse = shadowed { targetUnboxedRet = Just (UnboxedClosedRecord sn) }
          coldBindEl = "                let mut " <> i.elParam <> " = " <> boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod i.elTy Any "__map_el" <> ";\n"
          coldBody = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity coldReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
        in
          Just $
            "    if let std::option::Option::Some(__map_sl) = __map_arr.try_mut_flat_records::<purust_core::" <> sn <> ">() {\n"
            <> iterMutHead "__map_sl" slotVar
            <> bindIdx
            <> "                let __fr_new: purust_core::" <> sn <> " = " <> flatBody <> ";\n"
            <> "                *" <> slotVar <> " = __fr_new;\n"
            <> "            }\n"
            <> "            __map_arr\n"
            <> "    } else if let std::option::Option::Some(__map_sl) = __map_arr.borrow_flat_records::<purust_core::" <> sn <> ">() {\n"
            <> "            let mut __map_out: std::vec::Vec<purust_core::" <> sn <> "> = std::vec::Vec::with_capacity(__map_sl.len());\n"
            <> iterHead "__map_sl" slotVar
            <> bindIdx
            <> "                __map_out.push(" <> flatBody <> ");\n"
            <> "            }\n"
            <> "            purust_core::mk_flat_records(__map_out)\n"
            <> "    } else {\n"
            <> "        purust_core::cold_call(|| {\n"
            <> "            let mut __map_out: std::vec::Vec<purust_core::" <> sn <> "> = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
            <> iterBoxHead <> bindIdx <> coldBindEl
            <> "                __map_out.push(" <> coldBody <> ");\n"
            <> "            }\n"
            <> "            purust_core::mk_flat_records(__map_out)\n"
            <> "        })\n    }"
      Just inRec, Just outRec | i.elParam /= "_" ->
        let
          inSn = inRec.structName
          outSn = outRec.structName
          slotVar = "__fr_slot_" <> i.elParam
          flatReuse = shadowed
            { directRecPtrVars = Map.insert i.elParam { structName: inSn, fieldSet: inRec.fieldSet, ptrVar: slotVar, isMut: false, stSlot: Nothing } shadowed.directRecPtrVars
            , targetUnboxedRet = Just (UnboxedClosedRecord outSn)
            }
          flatBody = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity flatReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
          coldReuse = shadowed { targetUnboxedRet = Just (UnboxedClosedRecord outSn) }
          coldBindEl = "                let mut " <> i.elParam <> " = " <> boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod i.elTy Any "__map_el" <> ";\n"
          coldBody = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity coldReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
        in
          Just $
            "    if let std::option::Option::Some(__map_sl) = __map_arr.borrow_flat_records::<purust_core::" <> inSn <> ">() {\n"
            <> "            let mut __map_out: std::vec::Vec<purust_core::" <> outSn <> "> = std::vec::Vec::with_capacity(__map_sl.len());\n"
            <> iterHead "__map_sl" slotVar
            <> bindIdx
            <> "                __map_out.push(" <> flatBody <> ");\n"
            <> "            }\n"
            <> "            purust_core::mk_flat_records(__map_out)\n"
            <> "    } else {\n"
            <> "        purust_core::cold_call(|| {\n"
            <> "            let mut __map_out: std::vec::Vec<purust_core::" <> outSn <> "> = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
            <> iterBoxHead <> bindIdx <> coldBindEl
            <> "                __map_out.push(" <> coldBody <> ");\n"
            <> "            }\n"
            <> "            purust_core::mk_flat_records(__map_out)\n"
            <> "        })\n    }"
      Nothing, Just outRec ->
        let
          outSn = outRec.structName
          outReuse = shadowed { targetUnboxedRet = Just (UnboxedClosedRecord outSn) }
          outBody = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity outReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
          bindElInt =
            if i.elParam == "_" then ""
            else if unwrapType i.elTy == Int then "                let mut " <> i.elParam <> ": i64 = __map_el;\n"
            else "                let mut " <> i.elParam <> " = " <> boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod i.elTy Int "__map_el" <> ";\n"
          bindElNum =
            if i.elParam == "_" then ""
            else if unwrapType i.elTy == Number then "                let mut " <> i.elParam <> ": f64 = __map_el;\n"
            else "                let mut " <> i.elParam <> " = " <> boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod i.elTy Number "__map_el" <> ";\n"
          bindElBox =
            if i.elParam == "_" then ""
            else "                let mut " <> i.elParam <> " = " <> boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod i.elTy Any "__map_el" <> ";\n"
          intArm =
            if unwrapType i.elTy == Int || unwrapType i.elTy == Any then
              "        purust_core::IntItemsRef::Ints32(__s) => {\n" <> iterHead "__s" "&__x32" <> "                let __map_el: i64 = __x32 as i64;\n" <> bindIdx <> bindElInt <> "                __map_out.push(" <> outBody <> ");\n            }\n        }\n"
              <> "        purust_core::IntItemsRef::Ints(__s) => {\n" <> iterHead "__s" "&__map_el" <> bindIdx <> bindElInt <> "                __map_out.push(" <> outBody <> ");\n            }\n        }\n"
            else ""
          numArm =
            if unwrapType i.elTy == Number || unwrapType i.elTy == Any then
              "        purust_core::IntItemsRef::Numbers(__s) => {\n" <> iterHead "__s" "&__map_el" <> bindIdx <> bindElNum <> "                __map_out.push(" <> outBody <> ");\n            }\n        }\n"
            else ""
        in
          Just $
            "    let mut __map_out: std::vec::Vec<purust_core::" <> outSn <> "> = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
            <> "    match purust_core::IntItemsRef::from(&__map_arr) {\n"
            <> intArm <> numArm
            <> "        _ => {\n" <> iterBoxHead <> bindIdx <> bindElBox <> "                __map_out.push(" <> outBody <> ");\n            }\n        }\n    }\n"
            <> "    purust_core::mk_flat_records(__map_out)"
      Just inRec, Nothing | i.elParam /= "_" ->
        let
          inSn = inRec.structName
          outIsInt = unwrapType i.outBodyTy == Int
          outIsNum = unwrapType i.outBodyTy == Number
          outIsF32 = isFloat32Type i.outBodyTy
          outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else if outIsF32 then "std::vec::Vec<f32>" else "std::vec::Vec<crate::UnknownType>"
          outWrap = if outIsInt then "crate::mk_int32_array(__map_out)" else if outIsNum then "crate::mk_number_array(__map_out)" else if outIsF32 then "crate::mk_float32_array(__map_out)" else "crate::mk_array(__map_out)"
          outElemTy = if outIsInt then Int else if outIsNum then Number else if outIsF32 then i.outBodyTy else Any
          slotVar = "__fr_slot_" <> i.elParam
          flatReuse = shadowed
            { directRecPtrVars = Map.insert i.elParam { structName: inSn, fieldSet: inRec.fieldSet, ptrVar: slotVar, isMut: false, stSlot: Nothing } shadowed.directRecPtrVars }
          flatRaw = i.emitExpr i.renames i.valueEnums i.currentMod i.allZeroArity flatReuse i.argLoop i.aritiesMap i.globalClassFields i.loopBound i.loopAlive false i.body
          flatConv = boxUnbox i.renames i.valueEnums i.globalClassFields i.currentMod outElemTy (inferTypeExpr i.currentMod i.aritiesMap i.globalClassFields i.loopBound i.body) flatRaw
          flatPush = if outIsInt then "(" <> flatConv <> ") as i32" else flatConv
        in
          Just $
            "    if let std::option::Option::Some(__map_sl) = __map_arr.borrow_flat_records::<purust_core::" <> inSn <> ">() {\n"
            <> "            let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_sl.len());\n"
            <> iterHead "__map_sl" slotVar
            <> bindIdx
            <> "                __map_out.push(" <> flatPush <> ");\n"
            <> "            }\n"
            <> "            " <> outWrap <> "\n"
            <> "    } else {\n"
            <> fallbackSeq <> "\n    }"
      _, _ -> Nothing

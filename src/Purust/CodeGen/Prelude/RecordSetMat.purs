-- | Record materialize and setter method emitters for `purust_core::Value`.
module Purust.CodeGen.Prelude.RecordSetMat
  ( RecordShapeEntry
  , emitMaterializeMethods
  , emitSetMethods
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts, fieldKindStoreExpr, lookupRecordFieldKind, lookupRecordRefFieldKind)

type RecordShapeEntry =
  { structName :: String
  , fields :: Array String
  }

emitMaterializeMethods
  :: { struct :: Array String -> String, field :: String -> String, method :: String -> String }
  -> TypedRecordLayouts
  -> (RecordShapeEntry -> Boolean)
  -> Array RecordShapeEntry
  -> String
emitMaterializeMethods recordNames typedLayouts isInlineEntry matEntries =
  Array.foldMap (\entry ->
    let structName = entry.structName
        fs = entry.fields
        fieldKindOfStruct = lookupRecordFieldKind typedLayouts structName
        refKindOfStruct = lookupRecordRefFieldKind typedLayouts structName
        hasEmbeddedRec = Array.any (\f -> case fieldKindOfStruct f of
          Just (FieldRecord _ _ _) -> true
          _ -> false
        ) fs
        hasBoxedRecField = Array.any (\f -> case refKindOfStruct f of
          Just (FieldBoxedRecord _) -> true
          _ -> false
        ) fs
        useDescMat = not (isInlineEntry entry) && not hasEmbeddedRec && not hasBoxedRecField
        fieldInits = Array.foldMap (\f ->
          let rf = recordNames.field f
              rawGet = "resolved.__purust_get_field(" <> show f <> ")"
              rhs = case fieldKindOfStruct f of
                Just FieldInt -> fieldKindStoreExpr FieldInt (rawGet <> ".map(|__v| __v.into_int()).unwrap_or_default()")
                Just FieldNumber -> rawGet <> ".map(|__v| __v.into_number()).unwrap_or_default()"
                Just FieldFloat32 -> rawGet <> ".map(|__v| __v.into_float32()).unwrap_or_default()"
                Just FieldBoolean -> rawGet <> ".map(|__v| __v.into_bool()).unwrap_or_default()"
                Just FieldChar -> rawGet <> ".map(|__v| __v.into_char()).unwrap_or_default()"
                Just (FieldValueEnum _ _ enumId) -> rawGet <> ".and_then(|__v| __purust_unbox_value_enum(" <> show enumId <> ", &__v)).unwrap_or(0u8)"
                Just (FieldRecord sn _ _) -> rawGet <> ".map(|__v| if let Some(__r) = " <> sn <> "::borrow_from_value(__v.resolve()) { *__r } else { *__v.__purust_materialize_" <> sn <> "() }).unwrap_or_default()"
                Nothing -> case refKindOfStruct f of
                  Just FieldString -> rawGet <> ".map(|__v| __v.into_purs_string()).unwrap_or_default()"
                  Just FieldPerceus -> rawGet <> ".map(|__v| __v.into_purust_perceus())"
                  Just (FieldBoxedRecord sn) -> rawGet <> ".map(|__v| " <> sn <> "::into_perceus_from_value(__v))"
                  Just FieldBoxedArray -> rawGet <> ".and_then(|__v| __v.into_boxed_array_opt())"
                  Nothing -> rawGet
          in "            " <> rf <> ": " <> rhs <> ",\n"
        ) fs
    in if useDescMat then
         "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
         "        let resolved = self.resolve();\n" <>
         "        if let Some(r) = " <> structName <> "::borrow_from_value(resolved) { return Box::new(r.clone()); }\n" <>
         "        let mut out = Box::new(" <> structName <> "::default());\n" <>
         "        unsafe { __purust_desc_materialize(resolved, (&mut *out) as *mut " <> structName <> " as *mut u8, &__PURUST_FIELDS_" <> structName <> "); }\n" <>
         "        out\n    }\n"
       else
         "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
         "        let resolved = self.resolve();\n" <>
         "        if let Some(r) = " <> structName <> "::borrow_from_value(resolved) { return Box::new(r.clone()); }\n" <>
         "        Box::new(" <> structName <> " {\n" <> fieldInits <> "            ..Default::default()\n        })\n    }\n"
  ) matEntries

emitSetMethods
  :: { recordNames :: { struct :: Array String -> String, field :: String -> String, method :: String -> String }
     , typedLayouts :: TypedRecordLayouts
     , genericFields :: Array String
     , genericFieldArm :: String -> String -> String
     , useFieldIds :: Boolean
     , fieldIdOf :: String -> Maybe Int
     , inlineEntries :: Array RecordShapeEntry
     , boxedEntries :: Array RecordShapeEntry
     , coreSetCheck :: String -> RecordFieldKind -> String -> String -> String
     , coreRefSetCheck :: String -> RecordRefFieldKind -> String -> String -> String
     , setFields :: Array String
     }
  -> String
emitSetMethods { recordNames, typedLayouts, genericFields, genericFieldArm, useFieldIds, fieldIdOf, inlineEntries, boxedEntries, coreSetCheck, coreRefSetCheck, setFields } =
  Array.foldMap (\f ->
    let sf = recordNames.method f
        field = recordNames.field f
        isReserved = not (Array.elem f genericFields)
        matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) inlineEntries
        matchingBoxed = Array.filter (\entry -> Array.elem f entry.fields) boxedEntries
        setWidenCall =
          if useFieldIds then case fieldIdOf f of
            Just fid -> "r.set_or_widen_id(" <> show fid <> "u16, " <> show f <> ", val)"
            Nothing -> "r.set_or_widen(" <> show f <> ", val)"
          else "r.set_or_widen(" <> show f <> ", val)"
        boxedSetArm =
          if Array.length matchingBoxed /= 1 then
            "            Value::Record(r) => { if let Some(w) = " <> setWidenCall <> " { *self = w; } },\n"
          else
            let checks = Array.foldMap (\entry -> case lookupRecordFieldKind typedLayouts entry.structName f of
                  Just fk ->
                    "                if r.is_vtable(&__PURUST_VTABLE_" <> entry.structName <> ") {\n" <>
                    "                    " <> coreSetCheck ("unsafe { perceus_ptr::PerceusPtr::<" <> entry.structName <> ">::make_mut_raw(&mut r.ptr.0) }") fk "val" field <> " return; }\n" <>
                    "                    if let Some(w) = " <> setWidenCall <> " { *self = w; }\n" <>
                    "                    return;\n" <>
                    "                }\n"
                  Nothing -> case lookupRecordRefFieldKind typedLayouts entry.structName f of
                    Just rk ->
                      "                if r.is_vtable(&__PURUST_VTABLE_" <> entry.structName <> ") {\n" <>
                      "                    " <> coreRefSetCheck ("unsafe { perceus_ptr::PerceusPtr::<" <> entry.structName <> ">::make_mut_raw(&mut r.ptr.0) }") rk "val" field <> " return; }\n" <>
                      "                    if let Some(w) = " <> setWidenCall <> " { *self = w; }\n" <>
                      "                    return;\n" <>
                      "                }\n"
                    Nothing ->
                      "                if let Some(mut_r) = unsafe { r.make_mut::<" <> entry.structName <> ">(&__PURUST_VTABLE_" <> entry.structName <> ") } { mut_r." <> field <> " = Some(val); return; }\n"
                ) matchingBoxed
            in "            Value::Record(r) => {\n" <> checks <> "                if let Some(w) = " <> setWidenCall <> " { *self = w; }\n            },\n"
        matchArms = Array.foldMap (\entry -> case lookupRecordFieldKind typedLayouts entry.structName f of
          Just fk ->
            "            Value::" <> entry.structName <> "(r) => {\n" <>
            "                " <> coreSetCheck "RecordSlot::rec_make_mut(r)" fk "val" field <> "\n" <>
            "                } else {\n" <>
            "                    *self = self.clone().__purust_set_field(" <> show f <> ", val);\n" <>
            "                }\n" <>
            "            },\n"
          Nothing ->
            "            Value::" <> entry.structName <> "(r) => {\n" <>
            "                let mut mut_r = RecordSlot::rec_make_mut(r);\n" <>
            "                mut_r." <> field <> " = Some(val);\n" <>
            "            },\n"
        ) matchingEntries
        slowBody =
          "        if matches!(self, Value::Thunk(_)) { *self = self.resolve().clone(); }\n" <>
          "        match self {\n" <> matchArms <>
          "            Value::Record(r) => { if let Some(w) = r.set_or_widen(" <> show f <> ", val) { *self = w; } },\n" <>
          genericFieldArm f ("            Value::Record_a(r) => {\n" <>
          "                perceus_ptr::PerceusPtr::make_mut(r).set_field(" <> show f <> ", val);\n" <>
          "            },\n") <>
          "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(" <> show f <> ".to_owned(), val); },\n" <>
          "            _ => self.__purust_dyn_set_slow(" <> show f <> ", val),\n" <>
          "        }\n"
    in if not isReserved && Array.null matchingEntries && Array.length matchingBoxed /= 1 then
         "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) { if let Value::Record(r) = self { if let Some(w) = " <> setWidenCall <> " { *self = w; } } else { self.__purust_dyn_set_slow(" <> show f <> ", val); } }\n"
       else if not isReserved && Array.length matchingEntries <= 4 then
         "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
         "        match self {\n" <> matchArms <> boxedSetArm <>
         "            _ => self.__purust_dyn_set_slow(" <> show f <> ", val),\n" <>
         "        }\n    }\n"
       else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 4 then
         "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
         "        match self {\n" <> matchArms <> boxedSetArm <>
         "            _ => self.set_" <> sf <> "_slow(val),\n" <>
         "        }\n    }\n" <>
         "    #[cold] #[inline(never)]\n    fn set_" <> sf <> "_slow(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
       else
         "    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
  ) setFields

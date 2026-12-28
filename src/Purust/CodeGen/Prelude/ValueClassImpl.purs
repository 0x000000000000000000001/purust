-- | Class, Perceus, and Bytes `impl Value` methods for `purust_core`.
module Purust.CodeGen.Prelude.ValueClassImpl
  ( valueClassMethodsSource
  ) where

import Prelude

valueClassMethodsSource :: String
valueClassMethodsSource =
  "    #[inline(always)]\n" <>
  "    pub fn box_shared<P: PurustBoxable>(rc: P) -> Value {\n" <>
  "        rc.purust_box_value()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_class_ref<T: 'static>(&self) -> Option<&T> {\n" <>
  "        self.try_unwrap_class::<T>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_class_ref<T: 'static>(&self) -> &T {\n" <>
  "        self.unwrap_class::<T>()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn try_unwrap_class<T: 'static>(&self) -> Option<&T> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            return v.downcast_ref::<T>();\n" <>
  "        }\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            return v.downcast_ref::<T>();\n" <>
  "        }\n" <>
  "        self.try_unwrap_class_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn try_unwrap_class_slow<T: 'static>(&self) -> Option<&T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::FastClass(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::ClassShared(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::Class(v) => v.downcast_ref::<T>().or_else(|| v.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())),\n" <>
  "            Value::NativeElement(v, index) => { let c = v.class(*index); c.downcast_ref::<T>().or_else(|| c.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| c.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())) },\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn unwrap_class<T: 'static>(&self) -> &T {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "        }\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_slow<T: 'static>(&self) -> &T {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::FastClass(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::ClassShared(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::Class(v) => v.downcast_ref::<T>().or_else(|| v.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())).expect(\"Expected Class\"),\n" <>
  "            Value::NativeElement(v, index) => { let c = v.class(*index); c.downcast_ref::<T>().or_else(|| c.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| c.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())).expect(\"Expected Class\") },\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn unwrap_class_perceus<T: std::any::Any + 'static>(&self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.clone_perceus::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_class_perceus<T: std::any::Any + 'static>(&self) -> std::borrow::Cow<'_, perceus_ptr::PerceusPtr<T>> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_perceus_ref::<T>() { return std::borrow::Cow::Borrowed(r); }\n" <>
  "        }\n" <>
  "        std::borrow::Cow::Owned(self.unwrap_class_perceus_slow::<T>())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_class_shared<T: std::any::Any + 'static>(&self) -> std::borrow::Cow<'_, std::rc::Rc<T>> {\n" <>
  "        std::borrow::Cow::Owned(self.unwrap_class_shared::<T>())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_purs_string(&self) -> std::borrow::Cow<'_, PursString> {\n" <>
  "        if let Value::SharedString(ref s) = *self {\n" <>
  "            return std::borrow::Cow::Borrowed(s);\n" <>
  "        }\n" <>
  "        std::borrow::Cow::Owned(self.clone().into_purs_string())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_purust_perceus(self) -> PurustPerceus {\n" <>
  "        let this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastPerceus(ref p) = *this {\n" <>
  "            return unsafe { std::ptr::read(p) };\n" <>
  "        }\n" <>
  "        Self::into_purust_perceus_slow(std::mem::ManuallyDrop::into_inner(this))\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_purust_perceus_slow(self) -> PurustPerceus {\n" <>
  "        if let Value::FastPerceus(ref p) = *self.resolve() {\n" <>
  "            return p.clone();\n" <>
  "        }\n" <>
  "        panic!(\"Expected FastPerceus value\")\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_class_perceus<T: std::any::Any + 'static>(self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastPerceus(v) = &mut *this {\n" <>
  "            if v.downcast_ref::<T>().is_some() {\n" <>
  "                let owned = unsafe { std::ptr::read(v) };\n" <>
  "                if let Ok(r) = owned.into_perceus::<T>() { return r; }\n" <>
  "                unreachable!()\n" <>
  "            }\n" <>
  "        }\n" <>
  "        std::mem::ManuallyDrop::into_inner(this).into_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_class_perceus_slow<T: std::any::Any + 'static>(self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        self.unwrap_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_perceus_slow<T: std::any::Any + 'static>(&self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.clone_perceus::<T>().unwrap_or_else(|| panic!(\"Expected FastPerceus\")),\n" <>
  "            Value::Class(v) => v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().expect(\"Expected Perceus Class\").clone(),\n" <>
  "            Value::NativeElement(v, index) => v.class(*index).downcast_ref::<perceus_ptr::PerceusPtr<T>>().expect(\"Expected Perceus Class element\").clone(),\n" <>
  "            _ => panic!(\"Expected Perceus Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Return the owner stored by `FastClass`/`ClassShared` without allocating a second Rc.
  -- Both legacy forms preserve their existing owner. T need not implement
  -- Clone: foreign handles can contain locks or other identity-bearing state.
  "    #[inline]\n" <>
  "    pub fn unwrap_class_shared<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            if let Some(r) = v.clone_rc::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_class_shared<T: std::any::Any + 'static>(self) -> std::rc::Rc<T> {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastClass(v) = &mut *this {\n" <>
  "            if v.downcast_ref::<T>().is_some() {\n" <>
  "                let owned = unsafe { std::ptr::read(v) };\n" <>
  "                if let Ok(r) = owned.into_rc::<T>() { return r; }\n" <>
  "                unreachable!()\n" <>
  "            }\n" <>
  "        }\n" <>
  "        std::mem::ManuallyDrop::into_inner(this).into_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_class_shared_slow<T: std::any::Any + 'static>(self) -> std::rc::Rc<T> {\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_shared_slow<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastClass(v) => v.clone_rc::<T>().unwrap_or_else(|| panic!(\"Expected FastClass\")),\n" <>
  "            Value::ClassShared(v) => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected ClassShared\")),\n" <>
  "            Value::Class(v) => match v.downcast_ref::<std::rc::Rc<T>>() { Some(shared) => shared.clone(), None => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected Class\")) },\n" <>
  "            Value::NativeElement(v, index) => v.class(*index).downcast_ref::<std::rc::Rc<T>>().expect(\"Expected shared Class element\").clone(),\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_bytes(&self) -> std::rc::Rc<Vec<u8>> {\n" <>
  "        self.unwrap_class_shared::<Vec<u8>>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_bytes(self) -> std::rc::Rc<Vec<u8>> {\n" <>
  "        self.into_class_shared::<Vec<u8>>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn bytes_slice(&self) -> &[u8] {\n" <>
  "        self.unwrap_class::<Vec<u8>>().as_slice()\n" <>
  "    }\n" <>
  "    pub fn drop_explicit(self) {\n" <>
  "    }\n" <>
  "    pub fn __purust_ctor_tag(&self) -> &'static str {\n" <>
  "        if let Value::Record_a(r) = self.resolve() { r.tag } else { panic!(\"Expected Record_a for tag\"); }\n" <>
  "    }\n"

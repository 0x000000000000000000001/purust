-- | Embedded `purust_core` FFI runtime primitives (`Error`, `CancelToken`, `aff`, `RawString`).
module Purust.CodeGen.Prelude.FfiRuntime (ffiRuntimeSource) where

import Prelude
import Data.Array as Array
import Data.String as String

-- | Level-B FFI runtime primitives emitted into `purust_core`:
-- | - `PurustExceptionError` / `Error` + `try_catch` (shared with `Purs_Effect_Exception`)
-- | - `Value` ergonomic builders & unified record accessors (`SharedRecord` + `DynamicRecord` + native records)
-- | - `CancelToken` / `CancelGuard` (`std`-only Future + callback cancellation)
-- | - `pub mod aff` (`std`-only host hook registered by `Purs_Effect_Aff` + `from_future`, `from_sync`, `from_callback`, `spawn_background`, `run_on_microtask`)
ffiRuntimeSource :: String
ffiRuntimeSource =
  "\n// ---------------------------------------------------------------------------\n" <>
  "// Level-B idiomatic FFI primitives (Error, Value helpers, CancelToken, aff)\n" <>
  "// ---------------------------------------------------------------------------\n\n" <>
  "#[derive(Debug)]\n" <>
  "pub struct PurustExceptionError {\n" <>
  "    pub message: String,\n" <>
  "    pub name: String,\n" <>
  "    pub cause: Option<std::sync::Arc<PurustExceptionError>>,\n" <>
  "}\n\n" <>
  "pub type Error = PurustExceptionError;\n\n" <>
  "impl PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    pub fn new(message: impl std::fmt::Display) -> Self {\n" <>
  "        Self {\n" <>
  "            message: purust_string_from_utf8(&message.to_string()),\n" <>
  "            name: \"Error\".to_owned(),\n" <>
  "            cause: None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_raw(message: String) -> Self {\n" <>
  "        Self { message, name: \"Error\".to_owned(), cause: None }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn with_name(name: impl std::fmt::Display, message: impl std::fmt::Display) -> Self {\n" <>
  "        Self {\n" <>
  "            message: purust_string_from_utf8(&message.to_string()),\n" <>
  "            name: purust_string_from_utf8(&name.to_string()),\n" <>
  "            cause: None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn with_cause(message: impl std::fmt::Display, cause: std::sync::Arc<Self>) -> Self {\n" <>
  "        Self {\n" <>
  "            message: purust_string_from_utf8(&message.to_string()),\n" <>
  "            name: \"Error\".to_owned(),\n" <>
  "            cause: Some(cause),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn message_utf8(&self) -> std::borrow::Cow<'_, str> {\n" <>
  "        purust_string_to_utf8_cow(&self.message)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_value(self) -> Value {\n" <>
  "        Value::Class(std::rc::Rc::new(std::sync::Arc::new(self)))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn arc_into_value(err: std::sync::Arc<Self>) -> Value {\n" <>
  "        Value::Class(std::rc::Rc::new(err))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_value(value: &Value) -> std::sync::Arc<Self> {\n" <>
  "        value.unwrap_class::<std::sync::Arc<Self>>().clone()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn raise(self) -> ! {\n" <>
  "        std::panic::resume_unwind(Box::new(std::sync::Arc::new(self)))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn raise_arc(err: std::sync::Arc<Self>) -> ! {\n" <>
  "        std::panic::resume_unwind(Box::new(err))\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl std::fmt::Display for PurustExceptionError {\n" <>
  "    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {\n" <>
  "        let msg = purust_string_to_utf8_cow(&self.message);\n" <>
  "        let name = purust_string_to_utf8_cow(&self.name);\n" <>
  "        if name.is_empty() || name == \"Error\" {\n" <>
  "            f.write_str(&msg)\n" <>
  "        } else if msg.is_empty() {\n" <>
  "            f.write_str(&name)\n" <>
  "        } else {\n" <>
  "            write!(f, \"{}: {}\", name, msg)\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl std::error::Error for PurustExceptionError {}\n\n" <>
  "impl From<String> for PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    fn from(message: String) -> Self { Self::new(message) }\n" <>
  "}\n\n" <>
  "impl From<&str> for PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    fn from(message: &str) -> Self { Self::new(message) }\n" <>
  "}\n\n" <>
  "impl From<std::io::Error> for PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    fn from(err: std::io::Error) -> Self { Self::new(err) }\n" <>
  "}\n\n" <>
  "impl From<Box<dyn std::error::Error + Send + Sync>> for PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    fn from(err: Box<dyn std::error::Error + Send + Sync>) -> Self { Self::new(err) }\n" <>
  "}\n\n" <>
  "impl From<std::sync::Arc<PurustExceptionError>> for PurustExceptionError {\n" <>
  "    #[inline]\n" <>
  "    fn from(err: std::sync::Arc<PurustExceptionError>) -> Self {\n" <>
  "        Self { message: err.message.clone(), name: err.name.clone(), cause: err.cause.clone() }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub fn try_catch<R>(action: impl FnOnce() -> R) -> Result<R, std::sync::Arc<PurustExceptionError>> {\n" <>
  "    let _pure = fast_exn::PureBoundaryGuard::enter();\n" <>
  "    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(action)) {\n" <>
  "        Ok(value) => Ok(value),\n" <>
  "        Err(payload) => match payload.downcast::<std::sync::Arc<PurustExceptionError>>() {\n" <>
  "            Ok(error) => Err(*error),\n" <>
  "            Err(payload) => std::panic::resume_unwind(payload),\n" <>
  "        },\n" <>
  "    }\n" <>
  "}\n\n" <>
  ffiFastExnGuardsSource <>
  "impl Value {\n" <>
  "    #[inline]\n" <>
  "    pub fn from_utf8(s: &str) -> Value {\n" <>
  "        Value::String(purust_string_from_utf8(s))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn as_utf8(&self) -> Option<std::borrow::Cow<'_, str>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::String(s) => Some(purust_string_to_utf8_cow(s)),\n" <>
  "            Value::SharedString(s) => Some(s.to_utf8_cow()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_null(&self) -> bool {\n" <>
  "        matches!(self.resolve(), Value::Null)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_unit(&self) -> bool {\n" <>
  "        matches!(self.resolve(), Value::Unit)\n" <>
  "    }\n" <>
  "    pub fn record<K: AsRef<str>>(fields: impl IntoIterator<Item = (K, Value)>) -> Value {\n" <>
  "        let mut record = RecordFields::new();\n" <>
  "        for (key, value) in fields {\n" <>
  "            record.insert(purust_string_from_utf8(key.as_ref()), value);\n" <>
  "        }\n" <>
  "        Value::DynamicRecord(perceus_ptr::PerceusPtr::new(record))\n" <>
  "    }\n" <>
  "    pub fn record_raw<K: Into<String>>(fields: impl IntoIterator<Item = (K, Value)>) -> Value {\n" <>
  "        let mut record = RecordFields::new();\n" <>
  "        for (key, value) in fields {\n" <>
  "            record.insert(key.into(), value);\n" <>
  "        }\n" <>
  "        Value::DynamicRecord(perceus_ptr::PerceusPtr::new(record))\n" <>
  "    }\n" <>
  "    pub fn any_record_fields(&self) -> Option<RecordFields> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastClass(native) => {\n" <>
  "                if let Some(object) = native.downcast_ref::<SharedRecord>() {\n" <>
  "                    return Some(object.snapshot_fields());\n" <>
  "                }\n" <>
  "            }\n" <>
  "            Value::Class(native) | Value::ClassShared(native) => {\n" <>
  "                if let Some(object) = native.downcast_ref::<std::rc::Rc<SharedRecord>>() {\n" <>
  "                    return Some(object.snapshot_fields());\n" <>
  "                }\n" <>
  "                if let Some(object) = native.downcast_ref::<SharedRecord>() {\n" <>
  "                    return Some(object.snapshot_fields());\n" <>
  "                }\n" <>
  "            }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        self.__purust_record_fields()\n" <>
  "    }\n" <>
  "    pub fn with_record_field(&self, key: &str, value: Value) -> Value {\n" <>
  "        let raw_key = purust_string_from_utf8(key);\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastClass(native) => {\n" <>
  "                if let Some(object) = native.downcast_ref::<SharedRecord>() {\n" <>
  "                    let next = object.snapshot();\n" <>
  "                    next.insert(raw_key, value);\n" <>
  "                    return Value::Class(std::rc::Rc::new(std::rc::Rc::new(next)));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            Value::Class(native) | Value::ClassShared(native) => {\n" <>
  "                if let Some(object) = native.downcast_ref::<std::rc::Rc<SharedRecord>>() {\n" <>
  "                    let next = object.snapshot();\n" <>
  "                    next.insert(raw_key, value);\n" <>
  "                    return Value::Class(std::rc::Rc::new(std::rc::Rc::new(next)));\n" <>
  "                }\n" <>
  "                if let Some(object) = native.downcast_ref::<SharedRecord>() {\n" <>
  "                    let next = object.snapshot();\n" <>
  "                    next.insert(raw_key, value);\n" <>
  "                    return Value::Class(std::rc::Rc::new(std::rc::Rc::new(next)));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        self.clone().__purust_set_field(&raw_key, value)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub fn purust_value_has_shared_string(v: &Value) -> bool {\n" <>
  "    match v.resolve() {\n" <>
  "        Value::SharedString(_) => true,\n" <>
  "        Value::Array(items) => items.iter().any(purust_value_has_shared_string),\n" <>
  "        Value::DynamicRecord(fields) => fields.entries.iter().any(|(_, fv)| purust_value_has_shared_string(fv)),\n" <>
  "        _ => v.any_record_fields().map_or(false, |fields| fields.entries.iter().any(|(_, fv)| purust_value_has_shared_string(fv))),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub fn purust_normalize_ffi_value_ref(v: &Value) -> Value {\n" <>
  "    match v.resolve() {\n" <>
  "        Value::SharedString(s) => Value::String(s.as_str().to_owned()),\n" <>
  "        Value::Array(items) => mk_array(items.iter().map(purust_normalize_ffi_value_ref).collect()),\n" <>
  "        _ => {\n" <>
  "            if let Some(fields) = v.any_record_fields() {\n" <>
  "                let mut next = RecordFields::with_capacity(fields.entries.len());\n" <>
  "                for (k, fv) in fields.entries {\n" <>
  "                    next.push(k, purust_normalize_ffi_value_ref(&fv));\n" <>
  "                }\n" <>
  "                Value::DynamicRecord(perceus_ptr::PerceusPtr::new(next))\n" <>
  "            } else {\n" <>
  "                v.clone()\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_normalize_ffi_value(v: Value) -> Value {\n" <>
  "    if purust_value_has_shared_string(&v) { purust_normalize_ffi_value_ref(&v) } else { v }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_normalize_ffi_slice(vals: &[Value]) -> std::borrow::Cow<'_, [Value]> {\n" <>
  "    if vals.iter().any(purust_value_has_shared_string) {\n" <>
  "        std::borrow::Cow::Owned(vals.iter().map(purust_normalize_ffi_value_ref).collect())\n" <>
  "    } else {\n" <>
  "        std::borrow::Cow::Borrowed(vals)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl From<()> for Value { #[inline] fn from(_: ()) -> Self { Value::Unit } }\n" <>
  "impl From<bool> for Value { #[inline] fn from(v: bool) -> Self { Value::Bool(v) } }\n" <>
  "impl From<i64> for Value { #[inline] fn from(v: i64) -> Self { Value::Int(v) } }\n" <>
  "impl From<i32> for Value { #[inline] fn from(v: i32) -> Self { Value::Int(v as i64) } }\n" <>
  "impl From<f64> for Value { #[inline] fn from(v: f64) -> Self { Value::Number(v) } }\n" <>
  "impl From<Vec<Value>> for Value { #[inline] fn from(v: Vec<Value>) -> Self { mk_array(v) } }\n\n" <>
  "struct CancelState {\n" <>
  "    cancelled: bool,\n" <>
  "    wakers: Vec<std::task::Waker>,\n" <>
  "    next_id: usize,\n" <>
  "    callbacks: Vec<(usize, Box<dyn FnOnce() + Send>)>,\n" <>
  "}\n\n" <>
  "#[derive(Clone)]\n" <>
  "pub struct CancelToken {\n" <>
  "    flag: std::sync::Arc<std::sync::atomic::AtomicBool>,\n" <>
  "    state: std::sync::Arc<std::sync::Mutex<CancelState>>,\n" <>
  "}\n\n" <>
  "pub struct CancelGuard {\n" <>
  "    state: Option<std::sync::Arc<std::sync::Mutex<CancelState>>>,\n" <>
  "    id: usize,\n" <>
  "}\n\n" <>
  "impl Drop for CancelGuard {\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if let Some(state) = self.state.take() {\n" <>
  "            if let Ok(mut guard) = state.lock() {\n" <>
  "                guard.callbacks.retain(|(id, _)| *id != self.id);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct CancelFuture {\n" <>
  "    token: CancelToken,\n" <>
  "}\n\n" <>
  "impl std::future::Future for CancelFuture {\n" <>
  "    type Output = ();\n" <>
  "    fn poll(self: std::pin::Pin<&mut Self>, cx: &mut std::task::Context<'_>) -> std::task::Poll<()> {\n" <>
  "        if self.token.is_cancelled() {\n" <>
  "            return std::task::Poll::Ready(());\n" <>
  "        }\n" <>
  "        let mut state = self.token.state.lock().unwrap();\n" <>
  "        if state.cancelled {\n" <>
  "            return std::task::Poll::Ready(());\n" <>
  "        }\n" <>
  "        state.wakers.push(cx.waker().clone());\n" <>
  "        std::task::Poll::Pending\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Default for CancelToken {\n" <>
  "    fn default() -> Self { Self::new() }\n" <>
  "}\n\n" <>
  "impl CancelToken {\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self {\n" <>
  "            flag: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),\n" <>
  "            state: std::sync::Arc::new(std::sync::Mutex::new(CancelState {\n" <>
  "                cancelled: false,\n" <>
  "                wakers: Vec::new(),\n" <>
  "                next_id: 1,\n" <>
  "                callbacks: Vec::new(),\n" <>
  "            })),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_cancelled(&self) -> bool {\n" <>
  "        self.flag.load(std::sync::atomic::Ordering::Acquire)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn flag(&self) -> std::sync::Arc<std::sync::atomic::AtomicBool> {\n" <>
  "        self.flag.clone()\n" <>
  "    }\n" <>
  "    pub fn cancel(&self) {\n" <>
  "        let (wakers, callbacks) = {\n" <>
  "            let mut state = self.state.lock().unwrap();\n" <>
  "            if state.cancelled { return; }\n" <>
  "            state.cancelled = true;\n" <>
  "            self.flag.store(true, std::sync::atomic::Ordering::Release);\n" <>
  "            (std::mem::take(&mut state.wakers), std::mem::take(&mut state.callbacks))\n" <>
  "        };\n" <>
  "        for waker in wakers { waker.wake(); }\n" <>
  "        for (_, cb) in callbacks { cb(); }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn cancelled(&self) -> CancelFuture {\n" <>
  "        CancelFuture { token: self.clone() }\n" <>
  "    }\n" <>
  "    pub fn on_cancel(&self, cb: impl FnOnce() + Send + 'static) -> CancelGuard {\n" <>
  "        let mut state = self.state.lock().unwrap();\n" <>
  "        if state.cancelled {\n" <>
  "            drop(state);\n" <>
  "            cb();\n" <>
  "            return CancelGuard { state: None, id: 0 };\n" <>
  "        }\n" <>
  "        let id = state.next_id;\n" <>
  "        state.next_id += 1;\n" <>
  "        state.callbacks.push((id, Box::new(cb)));\n" <>
  "        CancelGuard { state: Some(self.state.clone()), id }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub mod aff {\n" <>
  "    use super::*;\n" <>
  "    use std::any::Any;\n" <>
  "    use std::cell::RefCell;\n" <>
  "    use std::future::Future;\n" <>
  "    use std::pin::Pin;\n" <>
  "    use std::sync::atomic::{AtomicBool, Ordering};\n" <>
  "    use std::sync::{Arc, Mutex, RwLock};\n\n" <>
  "    pub type BoxFuture<T> = Pin<Box<dyn Future<Output = T> + Send>>;\n" <>
  "    pub type BoxedPayload = Box<dyn Any + Send>;\n" <>
  "    pub type AffOutcome = Result<BoxedPayload, Arc<PurustExceptionError>>;\n" <>
  "    pub type AbortFn = Box<dyn FnOnce() + Send + Sync>;\n\n" <>
  "    pub trait AffHost: Send + Sync + 'static {\n" <>
  "        fn spawn_task(\n" <>
  "            &self,\n" <>
  "            future: BoxFuture<AffOutcome>,\n" <>
  "            on_complete: Box<dyn FnOnce(AffOutcome) + 'static>,\n" <>
  "        ) -> AbortFn;\n" <>
  "        fn spawn_background(\n" <>
  "            &self,\n" <>
  "            future: BoxFuture<Result<(), Arc<PurustExceptionError>>>,\n" <>
  "        );\n" <>
  "        fn run_on_microtask(\n" <>
  "            &self,\n" <>
  "            action: Box<dyn FnOnce() -> AffOutcome + Send>,\n" <>
  "        ) -> BoxFuture<AffOutcome>;\n" <>
  "    }\n\n" <>
  "    thread_local! {\n" <>
  "        static LOCAL_HOST: RefCell<Option<Arc<dyn AffHost>>> = const { RefCell::new(None) };\n" <>
  "    }\n" <>
  "    static GLOBAL_HOST: RwLock<Option<Arc<dyn AffHost>>> = RwLock::new(None);\n\n" <>
  "    pub struct LocalHostGuard(Option<Arc<dyn AffHost>>);\n" <>
  "    impl Drop for LocalHostGuard {\n" <>
  "        fn drop(&mut self) { LOCAL_HOST.with(|slot| { slot.replace(self.0.take()); }); }\n" <>
  "    }\n\n" <>
  "    pub struct GlobalHostGuard(Option<Arc<dyn AffHost>>);\n" <>
  "    impl Drop for GlobalHostGuard {\n" <>
  "        fn drop(&mut self) {\n" <>
  "            if let Ok(mut guard) = GLOBAL_HOST.write() { *guard = self.0.take(); }\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    pub fn enter_local_host(host: Arc<dyn AffHost>) -> LocalHostGuard {\n" <>
  "        LocalHostGuard(LOCAL_HOST.with(|slot| slot.replace(Some(host))))\n" <>
  "    }\n\n" <>
  "    pub fn enter_global_host(host: Arc<dyn AffHost>) -> GlobalHostGuard {\n" <>
  "        let prev = GLOBAL_HOST.write().unwrap().replace(host);\n" <>
  "        GlobalHostGuard(prev)\n" <>
  "    }\n\n" <>
  "    fn try_current_host() -> Option<Arc<dyn AffHost>> {\n" <>
  "        if let Some(host) = LOCAL_HOST.with(|slot| slot.borrow().clone()) {\n" <>
  "            return Some(host);\n" <>
  "        }\n" <>
  "        GLOBAL_HOST.read().unwrap().clone()\n" <>
  "    }\n\n" <>
  "    pub fn has_host() -> bool {\n" <>
  "        try_current_host().is_some()\n" <>
  "    }\n\n" <>
  "    fn current_host() -> Arc<dyn AffHost> {\n" <>
  "        try_current_host()\n" <>
  "            .expect(\"purust_core::aff requires the multi-threaded Aff runtime (Effect.Aff)\")\n" <>
  "    }\n\n" <>
  "    struct MapBoxFuture<T, Map> {\n" <>
  "        fut: Pin<Box<dyn Future<Output = T> + Send>>,\n" <>
  "        map: Option<Map>,\n" <>
  "    }\n" <>
  "    impl<T, Map> Unpin for MapBoxFuture<T, Map> {}\n" <>
  "    impl<T, Out, Map> Future for MapBoxFuture<T, Map>\n" <>
  "    where\n" <>
  "        Map: FnOnce(T) -> Out,\n" <>
  "    {\n" <>
  "        type Output = Out;\n" <>
  "        fn poll(mut self: Pin<&mut Self>, cx: &mut std::task::Context<'_>) -> std::task::Poll<Out> {\n" <>
  "            match self.fut.as_mut().poll(cx) {\n" <>
  "                std::task::Poll::Ready(val) => {\n" <>
  "                    let f = self.map.take().expect(\"MapBoxFuture polled after completion\");\n" <>
  "                    std::task::Poll::Ready(f(val))\n" <>
  "                }\n" <>
  "                std::task::Poll::Pending => std::task::Poll::Pending,\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    pub fn from_future_with<F, Fut, T, E, Enc>(\n" <>
  "        abort_on_cancel: bool,\n" <>
  "        make_future: F,\n" <>
  "        encode: Enc,\n" <>
  "    ) -> Value\n" <>
  "    where\n" <>
  "        F: Fn(CancelToken) -> Fut + 'static,\n" <>
  "        Fut: Future<Output = Result<T, E>> + Send + 'static,\n" <>
  "        T: Send + 'static,\n" <>
  "        E: std::fmt::Display + Send + 'static,\n" <>
  "        Enc: Fn(T) -> Value + 'static,\n" <>
  "    {\n" <>
  "        let make_future = std::rc::Rc::new(make_future);\n" <>
  "        let encode = std::rc::Rc::new(encode);\n" <>
  "        Value::Func2(Func2::Shared(std::rc::Rc::new(move |on_error: Value, on_success: Value| {\n" <>
  "            let token = CancelToken::new();\n" <>
  "            let settled = Arc::new(AtomicBool::new(false));\n" <>
  "            let fut = make_future(token.clone());\n" <>
  "            let host = current_host();\n" <>
  "            let settled_done = settled.clone();\n" <>
  "            let encode_done = encode.clone();\n" <>
  "            let abort_fn = host.spawn_task(\n" <>
  "                Box::pin(MapBoxFuture {\n" <>
  "                    fut: Box::pin(fut),\n" <>
  "                    map: Some(|res: Result<T, E>| match res {\n" <>
  "                        Ok(val) => Ok(Box::new(val) as BoxedPayload),\n" <>
  "                        Err(err) => Err(Arc::new(PurustExceptionError::new(err))),\n" <>
  "                    }),\n" <>
  "                }),\n" <>
  "                Box::new(move |outcome| {\n" <>
  "                    if settled_done.swap(true, Ordering::AcqRel) { return; }\n" <>
  "                    match outcome {\n" <>
  "                        Ok(boxed) => {\n" <>
  "                            let val = *boxed.downcast::<T>().expect(\"purust_core::aff payload type mismatch\");\n" <>
  "                            on_success.unwrap_func1()(encode_done(val));\n" <>
  "                        }\n" <>
  "                        Err(err) => {\n" <>
  "                            on_error.unwrap_func1()(PurustExceptionError::arc_into_value(err));\n" <>
  "                        }\n" <>
  "                    }\n" <>
  "                }),\n" <>
  "            );\n" <>
  "            let abort_slot = Arc::new(Mutex::new(Some(abort_fn)));\n" <>
  "            Value::Func3(Func3::Shared(std::rc::Rc::new(\n" <>
  "                move |_reason: Value, _on_cancel_err: Value, on_cancel_ok: Value| {\n" <>
  "                    settled.store(true, Ordering::Release);\n" <>
  "                    token.cancel();\n" <>
  "                    if abort_on_cancel {\n" <>
  "                        if let Some(abort) = abort_slot.lock().unwrap().take() {\n" <>
  "                            abort();\n" <>
  "                        }\n" <>
  "                    }\n" <>
  "                    on_cancel_ok.unwrap_func1()(Value::Unit)\n" <>
  "                },\n" <>
  "            )))\n" <>
  "        })))\n" <>
  "    }\n\n" <>
  "    pub fn from_future<F, Fut, T, E>(make_future: F) -> Value\n" <>
  "    where\n" <>
  "        F: Fn(CancelToken) -> Fut + 'static,\n" <>
  "        Fut: Future<Output = Result<T, E>> + Send + 'static,\n" <>
  "        T: Into<Value> + Send + 'static,\n" <>
  "        E: std::fmt::Display + Send + 'static,\n" <>
  "    {\n" <>
  "        from_future_with(false, make_future, Into::into)\n" <>
  "    }\n\n" <>
  "    pub fn from_sync_with<F, T, E, Enc>(action: F, encode: Enc) -> Value\n" <>
  "    where\n" <>
  "        F: Fn() -> Result<T, E> + 'static,\n" <>
  "        E: std::fmt::Display,\n" <>
  "        Enc: Fn(T) -> Value + 'static,\n" <>
  "    {\n" <>
  "        Value::Func2(Func2::Shared(std::rc::Rc::new(move |on_error: Value, on_success: Value| {\n" <>
  "            match action() {\n" <>
  "                Ok(val) => { on_success.unwrap_func1()(encode(val)); }\n" <>
  "                Err(err) => { on_error.unwrap_func1()(PurustExceptionError::new(err).into_value()); }\n" <>
  "            }\n" <>
  "            Value::Func3(Func3::Shared(std::rc::Rc::new(\n" <>
  "                |_reason: Value, _on_cancel_err: Value, on_cancel_ok: Value| {\n" <>
  "                    on_cancel_ok.unwrap_func1()(Value::Unit)\n" <>
  "                },\n" <>
  "            )))\n" <>
  "        })))\n" <>
  "    }\n\n" <>
  "    pub fn from_sync<F, E>(action: F) -> Value\n" <>
  "    where\n" <>
  "        F: Fn() -> Result<Value, E> + 'static,\n" <>
  "        E: std::fmt::Display,\n" <>
  "    {\n" <>
  "        from_sync_with(action, |v| v)\n" <>
  "    }\n\n" <>
  "    pub fn from_callback<F, C>(register: F) -> Value\n" <>
  "    where\n" <>
  "        F: Fn(Box<dyn FnOnce(Value) + 'static>, Box<dyn FnOnce(PurustExceptionError) + 'static>) -> Option<C> + 'static,\n" <>
  "        C: FnOnce() + 'static,\n" <>
  "    {\n" <>
  "        Value::Func2(Func2::Shared(std::rc::Rc::new(move |on_error: Value, on_success: Value| {\n" <>
  "            let settled = Arc::new(AtomicBool::new(false));\n" <>
  "            let s_ok = settled.clone();\n" <>
  "            let resolve: Box<dyn FnOnce(Value) + 'static> = Box::new(move |v: Value| {\n" <>
  "                if s_ok.swap(true, Ordering::AcqRel) { return; }\n" <>
  "                on_success.unwrap_func1()(v);\n" <>
  "            });\n" <>
  "            let s_err = settled.clone();\n" <>
  "            let reject: Box<dyn FnOnce(PurustExceptionError) + 'static> = Box::new(move |e: PurustExceptionError| {\n" <>
  "                if s_err.swap(true, Ordering::AcqRel) { return; }\n" <>
  "                on_error.unwrap_func1()(e.into_value());\n" <>
  "            });\n" <>
  "            let cleanup = Arc::new(Mutex::new(register(resolve, reject)));\n" <>
  "            Value::Func3(Func3::Shared(std::rc::Rc::new(\n" <>
  "                move |_reason: Value, _on_cancel_err: Value, on_cancel_ok: Value| {\n" <>
  "                    settled.store(true, Ordering::Release);\n" <>
  "                    if let Some(cancel) = cleanup.lock().unwrap().take() { cancel(); }\n" <>
  "                    on_cancel_ok.unwrap_func1()(Value::Unit)\n" <>
  "                },\n" <>
  "            )))\n" <>
  "        })))\n" <>
  "    }\n\n" <>
  "    pub fn try_spawn_background<Fut, E>(future: Fut) -> bool\n" <>
  "    where\n" <>
  "        Fut: Future<Output = Result<(), E>> + Send + 'static,\n" <>
  "        E: std::fmt::Display + Send + 'static,\n" <>
  "    {\n" <>
  "        let Some(host) = try_current_host() else {\n" <>
  "            return false;\n" <>
  "        };\n" <>
  "        host.spawn_background(Box::pin(MapBoxFuture {\n" <>
  "            fut: Box::pin(future),\n" <>
  "            map: Some(|res: Result<(), E>| res.map_err(|err| Arc::new(PurustExceptionError::new(err)))),\n" <>
  "        }));\n" <>
  "        true\n" <>
  "    }\n\n" <>
  "    pub fn spawn_background<Fut, E>(future: Fut)\n" <>
  "    where\n" <>
  "        Fut: Future<Output = Result<(), E>> + Send + 'static,\n" <>
  "        E: std::fmt::Display + Send + 'static,\n" <>
  "    {\n" <>
  "        let host = current_host();\n" <>
  "        host.spawn_background(Box::pin(MapBoxFuture {\n" <>
  "            fut: Box::pin(future),\n" <>
  "            map: Some(|res: Result<(), E>| res.map_err(|err| Arc::new(PurustExceptionError::new(err)))),\n" <>
  "        }));\n" <>
  "    }\n\n" <>
  "    pub fn run_on_microtask<R, F>(action: F) -> BoxFuture<Result<R, Arc<PurustExceptionError>>>\n" <>
  "    where\n" <>
  "        R: Send + 'static,\n" <>
  "        F: FnOnce() -> R + Send + 'static,\n" <>
  "    {\n" <>
  "        let host = current_host();\n" <>
  "        let fut = host.run_on_microtask(Box::new(move || {\n" <>
  "            try_catch(action).map(|v| Box::new(v) as BoxedPayload)\n" <>
  "        }));\n" <>
  "        Box::pin(MapBoxFuture {\n" <>
  "            fut,\n" <>
  "            map: Some(|res: AffOutcome| {\n" <>
  "                res.map(|boxed| *boxed.downcast::<R>().expect(\"purust_core::aff microtask payload type mismatch\"))\n" <>
  "            }),\n" <>
  "        })\n" <>
  "    }\n" <>
  "}\n"

ffiFastExnGuardsSource :: String
ffiFastExnGuardsSource =
  "pub mod ffi_fast_exn {\n" <>
  "    use super::{fast_exn, Value};\n" <>
  "    #[inline]\n" <>
  "    pub fn guard_effect_thunk(eff: Value) -> Value {\n" <>
  "        Value::Func1(super::Func1::Shared(std::rc::Rc::new(move |_| {\n" <>
  "            let _pure = fast_exn::PureBoundaryGuard::enter();\n" <>
  "            eff.call_effect_ref()\n" <>
  "        })))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn guard_effect_thunk_nested(eff: Value) -> Value {\n" <>
  "        Value::Func1(super::Func1::Shared(std::rc::Rc::new(move |_| {\n" <>
  "            let inner = {\n" <>
  "                let _pure = fast_exn::PureBoundaryGuard::enter();\n" <>
  "                eff.call_effect_ref()\n" <>
  "            };\n" <>
  "            guard_effect_thunk(inner)\n" <>
  "        })))\n" <>
  "    }\n" <>
  String.joinWith "" (map emitArityGuards (Array.range 1 10)) <>
  "}\n\n"
  where
  emitArityGuards n =
    let
      s = show n
      params = String.joinWith ", " (map (\i -> "a" <> show i <> ": Value") (Array.range 0 (n - 1)))
      args = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 0 (n - 1)))
    in
      "    #[inline]\n" <>
      "    pub fn guard_effect_fn_" <> s <> "(f: Value) -> Value {\n" <>
      "        Value::Func" <> s <> "(super::Func" <> s <> "::Shared(std::rc::Rc::new(move |" <> params <> "| {\n" <>
      "            let _pure = fast_exn::PureBoundaryGuard::enter();\n" <>
      "            f.call_func" <> s <> "(" <> args <> ")\n" <>
      "        })))\n" <>
      "    }\n" <>
      "    #[inline]\n" <>
      "    pub fn guard_fn_effect_thunk_" <> s <> "(f: Value) -> Value {\n" <>
      "        Value::Func" <> s <> "(super::Func" <> s <> "::Shared(std::rc::Rc::new(move |" <> params <> "| {\n" <>
      "            guard_effect_thunk(f.call_func" <> s <> "(" <> args <> "))\n" <>
      "        })))\n" <>
      "    }\n" <>
      "    #[inline]\n" <>
      "    pub fn guard_fn_effect_thunk_nested_" <> s <> "(f: Value) -> Value {\n" <>
      "        Value::Func" <> s <> "(super::Func" <> s <> "::Shared(std::rc::Rc::new(move |" <> params <> "| {\n" <>
      "            guard_effect_thunk_nested(f.call_func" <> s <> "(" <> args <> "))\n" <>
      "        })))\n" <>
      "    }\n"

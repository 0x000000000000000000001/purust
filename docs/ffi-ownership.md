# Ownership, mutability, and linearity in Rust FFI

PureScript values can be aliased freely (`let h2 = h1`) and `Effect` / `Aff` actions can be replayed. To keep that semantics sound without `unsafe`, `purust` stores every `foreign import data H` handle behind `Rc<H>` (or `Arc<H>` when `Aff` / async FFI is reachable).

As a result, read-only `&H` handles stay completely unwrapped (`Rc<H>` / `Arc<H>` with zero overhead), while `&mut H` and non-`Clone` by-value moves (`H`) in `Effect` / `EffectFnAff` are wrapped automatically by `purust` with safe runtime guards (`RefCell` / `Mutex` / `Option`). In practice, real Cargo crates map cleanly onto four progressive patterns, all using **100% safe Rust (zero `unsafe`)** and **100% standard PureScript**.

| Need | Pattern | Guarantees | Ergonomics |
| --- | --- | --- | --- |
| Shared handles, pure data, `async fn` (~90% of crates) | [Direct idiomatic FFI](#case-1-shared-handles-pure-data-and-async-functions) | Full Rust & PureScript type checking, automatic `Aff` cancellation | Zero wrapper boilerplate |
| Non-`Clone` handles with `&mut self` and consuming `self` | [Direct `&mut H` / by-value `H` + `generalBracket`](#case-2-mutable-borrows-and-consuming-methods) | Automatic `RefCell` / `Mutex<Option<H>>` guard, leak-free cleanup on success/exception/cancel, clean runtime error on escaped use | Ordinary Rust `&mut H` / `H` + `Aff` `do` |
| Compile-time rejection of handle escape / use-after-close | [`ST`-style rank-2 region (`TxM s`)](#case-3-compile-time-anti-escape-with-normal-do-notation) | Compile-time `EscapedSkolem` on escape + `generalBracket` cleanup | Ordinary `do`, `MonadEffect`, `MonadAff` |
| Strict intra-block state transitions (`Open -> Closed`) | [Ad-hoc `QualifiedDo` indexed monad](#case-4-strict-intra-block-state-transitions) | Compile-time protocol transitions + `generalBracket` fallback cleanup | Local `Session.do`, zero external libs |

## Case 1: Shared handles, pure data, and async functions

Most application crates (`reqwest`, `sqlx::Pool`, `serde`, `regex`, clients backed by an internal `Arc` or interior mutability) expose `&self` methods. They bind directly with no ownership wrapper at all.

`src/Http.purs`:

```purescript
module Http (Client, newClient, getText) where

import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

foreign import data Client :: Type

foreign import newClient :: Effect Client
foreign import getTextImpl :: Client -> String -> EffectFnAff String

getText :: Client -> String -> Aff String
getText client url = fromEffectFnAff (getTextImpl client url)
```

`src/Http.rs`:

```rust
pub struct Client(reqwest::Client);

pub fn newClient() -> Client {
    Client(reqwest::Client::new())
}

pub async fn getTextImpl(client: &Client, url: &str) -> Result<String, reqwest::Error> {
    client.0.get(url).send().await?.text().await
}
```

`purust` bridges `&Client`, UTF-8 `&str`/`String`, Tokio `async fn`, `Result` errors into `Aff`, and fiber cancellation (`abort()` / `Drop`) automatically.

## Case 2: Mutable borrows and consuming methods

When a Rust type is non-`Clone`, needs `&mut self` (e.g. `query(&mut self)`), and consumes `self` on finalization (e.g. `commit(self)` / `rollback(self)`), write the idiomatic Rust signatures directly (`&mut Tx` and `Tx` by value). `purust` generates the safe synchronization and consumption wrapper automatically:

- In sync `Rc` builds, `purust` wraps `Tx` in `std::cell::RefCell<Option<Tx>>`. In threaded `Arc` / `Aff` builds, it chooses `std::sync::Mutex<Option<Tx>>` (when no `async fn` borrows `&Tx` / `&mut Tx`) or `tokio::sync::Mutex<Option<Tx>>` (when an `async fn` borrows `&Tx` / `&mut Tx`).
- By-value consumption (`commitImpl(tx: Tx)` / `rollbackImpl(tx: Tx)`) moves `Tx` out of `Option` before `.await` at most once. Any duplicate or post-close call cleanly rejects `Aff` (or raises an `Effect` error) with `"Tx already consumed"`.
- Same-call aliasing (`merge s s`) and callback reentrancy fail cleanly with `"Tx is already borrowed"` without deadlocking.
- For one-shot non-`Clone` handles that have **no** `&mut H` methods (such as `oneshot::Sender`), add a `// purust:consume` comment above the type or consuming function to opt into the same `Option` guard.
- `Effect.Aff.generalBracket` guarantees cleanup on normal completion, exceptions, **and** `Aff` fiber cancellation (`killFiber` / timeouts), where Tokio's `abort()` drops the `MutexGuard` immediately so `rollbackImpl` runs without deadlocking.

`src/Db.rs`:

```rust
pub struct Tx(RawTx);

pub async fn beginImpl(pool: &Pool) -> Result<Tx, sqlx::Error> {
    Ok(Tx(pool.begin().await?))
}

pub async fn queryImpl(tx: &mut Tx, sql: &str) -> Result<String, sqlx::Error> {
    tx.0.query(sql).await
}

pub async fn commitImpl(tx: Tx) -> Result<(), sqlx::Error> {
    tx.0.commit().await
}

pub async fn rollbackImpl(tx: Tx) -> Result<(), sqlx::Error> {
    tx.0.rollback().await
}
```

`src/Db.purs`:

```purescript
module Db (Pool, Tx, withTx, query) where

import Prelude
import Effect.Aff (Aff, generalBracket)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

foreign import data Pool :: Type
foreign import data Tx :: Type

foreign import beginImpl    :: Pool -> EffectFnAff Tx
foreign import queryImpl    :: Tx -> String -> EffectFnAff String
foreign import commitImpl   :: Tx -> EffectFnAff Unit
foreign import rollbackImpl :: Tx -> EffectFnAff Unit

query :: Tx -> String -> Aff String
query tx sql = fromEffectFnAff (queryImpl tx sql)

withTx :: forall a. Pool -> (Tx -> Aff a) -> Aff a
withTx pool action =
  generalBracket (fromEffectFnAff (beginImpl pool))
    { completed: \_ tx -> fromEffectFnAff (commitImpl tx)
    , failed:    \_ tx -> fromEffectFnAff (rollbackImpl tx)
    , killed:    \_ tx -> fromEffectFnAff (rollbackImpl tx)
    }
    action
```

Because `begin`, `commit`, and `rollback` are not exported, forgetting to close or double-committing is impossible by construction. If a caller deliberately stashes `tx` in a `Ref` and calls `query tx` after `withTx`, it fails cleanly at runtime with a catchable `Aff` error.

For resources with dynamic (non-lexical) lifetimes, such as a session opened in one HTTP handler and closed in another, exposing `open` / `close` directly over the same automatically managed `&mut H` / `H` handle works identically. (If you ever need custom idempotent close semantics, you can still wrap `Mutex<Option<T>>` manually as a plain Case 1 `&Handle`.)

## Case 3: Compile-time anti-escape with normal do notation

If a library author also wants **compile-time** rejection of handle escape and use-after-close while keeping standard `do` notation, PureScript's `ST` pattern applies directly: wrap `Aff` in a private phantom-region monad `TxM s`.

**`src/Db.rs` stays unchanged**: `purust`'s idiomatic FFI supports parameterized foreign data types (`foreign import data Tx :: Type -> Type`) directly without adding a type parameter on the Rust struct.

`src/DbScoped.purs`:

```purescript
module DbScoped (Pool, Tx, TxM, withTx, query) where

import Prelude
import Effect.Aff (Aff, generalBracket)
import Effect.Aff.Class (class MonadAff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (class MonadEffect)

foreign import data Pool :: Type
foreign import data Tx :: Type -> Type
type role Tx nominal

newtype TxM :: Type -> Type -> Type
newtype TxM s a = TxM (Aff a)
type role TxM nominal representational

derive newtype instance Functor (TxM s)
derive newtype instance Apply (TxM s)
derive newtype instance Applicative (TxM s)
derive newtype instance Bind (TxM s)
derive newtype instance Monad (TxM s)
derive newtype instance MonadEffect (TxM s)
derive newtype instance MonadAff (TxM s)

foreign import beginImpl    :: forall s. Pool -> EffectFnAff (Tx s)
foreign import queryImpl    :: forall s. Tx s -> String -> EffectFnAff String
foreign import commitImpl   :: forall s. Tx s -> EffectFnAff Unit
foreign import rollbackImpl :: forall s. Tx s -> EffectFnAff Unit

query :: forall s. Tx s -> String -> TxM s String
query tx sql = TxM (fromEffectFnAff (queryImpl tx sql))

withTx :: forall a. Pool -> (forall s. Tx s -> TxM s a) -> Aff a
withTx pool action =
  generalBracket (fromEffectFnAff (beginImpl pool))
    { completed: \_ tx -> fromEffectFnAff (commitImpl tx)
    , failed:    \_ tx -> fromEffectFnAff (rollbackImpl tx)
    , killed:    \_ tx -> fromEffectFnAff (rollbackImpl tx)
    }
    (\tx -> case action tx of TxM aff -> aff)
```

Caller code uses ordinary PureScript `do` (`liftEffect`, `liftAff`, `traverse`, `when`):

```purescript
transfer :: Pool -> Aff String
transfer pool = withTx pool \tx -> do
  _ <- query tx "UPDATE accounts SET bal = bal - 10 WHERE id = 1"
  query tx "SELECT bal FROM accounts WHERE id = 1"
```

Because `s` is rank-2 quantified (`forall s. Tx s -> TxM s a`) and no `runTxM` is exported, returning `tx`, returning `query tx "..."`, storing `tx` in an outer `Ref`, or forking `query tx` past `withTx` fails **at compile time** (`EscapedSkolem`). Multiple scoped resources compose simply by nesting `withFoo` blocks (or lifting through a small `RegionT s m` transformer).

## Case 4: Strict intra-block state transitions

A single region `s` enforces scope confinement, not mid-block invalidation. When an API genuinely needs an explicit state machine inside one block (`Init -> Authenticated -> Closed`, or rejecting `send` right after `close`), an ad-hoc indexed monad using PureScript's built-in `QualifiedDo` takes ~15 lines in the wrapper module with zero external dependencies.

`src/Session.rs`:

```rust
use tokio::sync::Mutex;

pub struct RawHandle(Mutex<Option<NativeSession>>);

pub async fn openImpl() -> Result<RawHandle, String> {
    Ok(RawHandle(Mutex::new(Some(NativeSession::open().await?))))
}

pub async fn sendImpl(h: &RawHandle, msg: &str) -> Result<(), String> {
    let mut g = h.0.lock().await;
    g.as_mut().ok_or("session closed")?.send(msg).await
}

pub async fn closeImpl(h: &RawHandle) -> Result<i32, String> {
    let raw = h.0.lock().await.take().ok_or("session closed")?;
    raw.close().await
}

pub async fn dropIfOpenImpl(h: &RawHandle) -> Result<(), String> {
    if let Some(raw) = h.0.lock().await.take() {
        let _ = raw.close().await;
    }
    Ok(())
}
```

`src/Session.purs`:

```purescript
module Session (Open, Closed, SessionM, run, send, close, pure, bind, discard) where

import Prelude (Unit, unit, (>>=))
import Prelude as P
import Effect.Aff (Aff, generalBracket)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

data Open
data Closed
foreign import data RawHandle :: Type

newtype SessionM :: Type -> Type -> Type -> Type
newtype SessionM before after a = SessionM (RawHandle -> Aff a)
type role SessionM nominal nominal representational

pure :: forall s a. a -> SessionM s s a
pure a = SessionM (\_ -> P.pure a)

bind :: forall i j k a b. SessionM i j a -> (a -> SessionM j k b) -> SessionM i k b
bind (SessionM f) k = SessionM (\h -> f h >>= \a -> case k a of SessionM g -> g h)

discard :: forall i j k a b. SessionM i j a -> (Unit -> SessionM j k b) -> SessionM i k b
discard m k = bind m (\_ -> k unit)

foreign import openImpl       :: EffectFnAff RawHandle
foreign import sendImpl       :: RawHandle -> String -> EffectFnAff Unit
foreign import closeImpl      :: RawHandle -> EffectFnAff Int
foreign import dropIfOpenImpl :: RawHandle -> EffectFnAff Unit

send :: String -> SessionM Open Open Unit
send msg = SessionM (\h -> fromEffectFnAff (sendImpl h msg))

close :: SessionM Open Closed Int
close = SessionM (\h -> fromEffectFnAff (closeImpl h))

run :: forall a. SessionM Open Closed a -> Aff a
run (SessionM body) =
  generalBracket (fromEffectFnAff openImpl)
    { completed: \_ h -> fromEffectFnAff (dropIfOpenImpl h)
    , failed:    \_ h -> fromEffectFnAff (dropIfOpenImpl h)
    , killed:    \_ h -> fromEffectFnAff (dropIfOpenImpl h)
    }
    body
```

Caller code:

```purescript
count :: Aff Int
count = Session.run Session.do
  Session.send "hello"
  n <- Session.close
  -- Session.send "after close"  -- compile error: Closed does not match Open
  Session.pure n
```

`generalBracket` + `dropIfOpenImpl` still guarantees deterministic cleanup on exception or `Aff` cancellation, even if execution never reaches `Session.close`.

## Why `purust` does not require linear types or `purescript-substructural`

Our executable experiments in [Linearity lab](../examples/linearity-lab/README.md) and [FFI session](../examples/ffi-session/README.md) confirmed that substructural libraries (opaque linear arrows `a -* b` with `Clone` / `Drop` / `Shared` capabilities, or row-indexed capability monads) *do* work on `purust` without modifying the compiler. However, investing in a full `purescript-substructural` FFI layer is currently premature for everyday `purust` use:

1. **Ergonomics**: point-free routing (`>>>`, `tensor`, `swap`, associators) gets heavy quickly beyond small pipelines, and recovering ordinary `let`/lambda syntax requires a separate lowering stage (effectively maintaining a parallel mini-language).
2. **`Aff`, exceptions, and cancellation**: linear encodings only prove consumption along *normal return paths*. Real async applications still need `generalBracket` + Rust `Drop` to guarantee cleanup under exceptions, timeouts, and `killFiber`.
3. **Not zero-cost**: an extensible substructural interpreter relies on instruction descriptions and `Box<dyn Any>` slots, so it does not eliminate runtime overhead compared to `Mutex<Option<T>>`.
4. **The four patterns above already cover practical Cargo crates**: direct idiomatic FFI, `Mutex<Option<T>>` + `generalBracket`, `ST`-style rank-2 regions, and ad-hoc `QualifiedDo` cover shared handles, `&mut`, consuming methods, compile-time scope confinement, and strict state machines in standard PureScript with zero `unsafe`.

Substructural combinators remain a valid niche for closed synchronous EDSLs or custom protocol libraries, and [examples/linearity-lab](../examples/linearity-lab/README.md) (along with its [FFI library follow-up](../examples/linearity-lab/FFI-LIBRARY.md)) stays in this repository as a reproducible reference.

See also [Idiomatic Rust FFI](ffi-idiomatic.md) and [Low-level FFI & Cargo reference](ffi.md).

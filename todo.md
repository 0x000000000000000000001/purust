# Plan d'amélioration de la DX FFI (`purust`)

Objectif : permettre d'écrire du Rust **100 % idiomatique** (`&H`, `&mut H`, consommation `H` par valeur, retours empruntés `&str` / `&[T]`, `Result<T, E>` natifs) dans les fichiers `.rs` FFI, en laissant `purust` générer automatiquement la bonne enveloppe de synchronisation / consommation à la volée, **sans `unsafe`, sans perte de performances** sur les handles en lecture seule, et en gardant les fichiers `.rs` compatibles avec `rust-analyzer`, `clippy` et `cargo test`.

## Décisions d'architecture retenues

1. **Conserver `EffectFnAff` + `fromEffectFnAff` côté PureScript** (ne pas ajouter de magie `foreign import :: Aff a`) afin de préserver la portabilité multi-backends (`js` / `gopurs` / `purust`) et l'explicitation des dépendances de module.
2. **Option 1 pour les handles opaques (`foreign import data H`) :**
   - **Cas A (lecture seule `&H`) :** aucune enveloppe (`Rc<H>` / `Arc<H>` nu, 0 surcoût).
   - **Cas B1 (au moins un `&mut H`, aucune consommation par valeur) :** enveloppe mutable automatique sans `Option` (`RefCell<H>` en mode sync `Rc`, `std::sync::Mutex<H>` ou `tokio::sync::Mutex<H>` en mode `Arc`/`async`).
   - **Cas B2 (au moins un `&mut H` + au moins une consommation `H` par valeur dans `Effect` / `EffectFnAff`, sans `#[derive(Clone)]` / `#[derive(Copy)]`) :** enveloppe mutable + consommable automatique (`RefCell<Option<H>>` ou `Mutex<Option<H>>`).
   - **Cas C (consommation `H` par valeur sans aucun `&mut H`, ex. `oneshot::Sender`) :** directive explicite en commentaire `// purust:consume` (100 % valide sous `rust-analyzer` / `cargo test`, contrairement à un attribut inconnu). Sans cette directive, un type clonable (`Uuid`, `BigInt`) reste cloné (`(*rc).clone()`), et un type non-`Clone` échoue proprement à la compilation `rustc` au lieu de créer un bug silencieux.
3. **Garde-fous sémantiques obligatoires :**
   - Jamais de consommation automatique dans une fonction **pure** (sans `Effect` ni `EffectFnAff`).
   - Jamais de consommation automatique si `#[derive(Clone)]` ou `#[derive(Copy)]` est présent sur la struct.
   - Gestion propre de l'aliasing sur un même appel (ex. `merge(dst: &mut State, src: &State)` appelé avec `merge s s`) : détection de conflit sans deadlock.
   - Respect du plafond de 800 lignes par module (`tools/check-conventions.mjs`) en isolant l'analyse et la génération d'enveloppes dans un nouveau module dédié `src/Purust/Ffi/Handles.purs`.

---

## Phase 1 : Lexer et Parser Rust (`&mut T`, `#[derive(Clone)]`, `// purust:consume`)

**Fichiers concernés :**
- `src/Purust/Ffi/Lexer.purs`
- `src/Purust/Ffi/Parser.purs`
- `src/Purust/Ffi/Types.purs`

**Travaux :**
1. **Directive `// purust:consume` dans `Lexer.purs` :**
   - Ajouter `TokConsumeDirective` dans `TokKind` (sur le même modèle que `TokExportDirective` pour `// purust:export <name>`).
   - Supporter la directive aussi bien au-dessus d'une `pub struct` / `pub use` / `pub type` (marque le type comme consommable) qu'au-dessus d'une `pub fn` (marque ses paramètres handle passés par valeur comme consommés).
2. **Type `&mut T` dans `Parser.purs` :**
   - Ajouter `RMutRef RustTy` à `data RustTy`.
   - Dans `parseRustType`, reconnaître `&mut T` et `&'a mut T` (lifetime optionnelle après `&` avant `mut`), ainsi que `&mut str` / `&mut [T]` si besoin (ou diagnostic clair si non supporté).
   - Propager `RMutRef` dans `resolveRustTy` (`Types.purs`) et `rustTyMentionsName` (`Bridge.purs`).
3. **Détection de `#[derive(... Clone ...)]` / `Copy` dans `Parser.purs` :**
   - Ajouter `clonedTypes :: Set String` et `consumedTypes :: Set String` à `ParsedRustFile`, ainsi que `isConsume :: Boolean` à `RustFn`.
   - Lors du scan des attributs `#[derive(...)]` précédant une `pub struct` / `pub enum`, enregistrer le nom du type dans `clonedTypes` si `Clone` ou `Copy` apparaît dans la liste de traits.
   - Si `TokConsumeDirective` précède un type (`pub struct` / `pub type` / `pub use`), enregistrer ce type dans `consumedTypes`.

**Critère de validation :**
- Tests unitaires de parsing (`tests/codegen/idiomatic-ffi-ergonomics.mjs` ou nouveau test dédié) vérifiant `&mut T`, `&'a mut T`, `#[derive(Clone)]`, et `// purust:consume`.

---

## Phase 2 : Analyse des modes de handles (`src/Purust/Ffi/Handles.purs`)

**Fichiers concernés :**
- Nouveau module : `src/Purust/Ffi/Handles.purs`
- `docs/internals/module-map.md` (enregistrement obligatoire 1:1 pour `npm run check:docs`)

**Travaux :**
1. Définir la représentation des modes de handle par type `foreign import data H` du module :
   ```purescript
   data LockKind
     = LockCell       -- !cfg.threaded : std::cell::RefCell (0 atomique, try_borrow / try_borrow_mut)
     | LockStdMutex   -- cfg.threaded, aucune async fn ne garde &H ou &mut H
     | LockTokioMutex -- cfg.threaded, au moins une async fn emprunte &H ou &mut H

   data HandleMode
     = HandleRaw                      -- Rc<H> / Arc<H> nu (0 surcout)
     | HandleMut LockKind             -- wrapper newtype pub struct H(<Lock><__purust_ffi::H>)
     | HandleOwned LockKind           -- wrapper newtype pub struct H(<Lock><Option<__purust_ffi::H>>)
   ```
2. Écrire `analyzeHandleModes :: IdiomaticFfiConfig -> ParsedRustFile -> Map Ident (Maybe ExprType) -> Map String HandleMode` :
   - Pour chaque type `H` dans `cfg.foreignDataNames` présent dans `parsed.pubTypes` (et non closed-record struct) :
     - Recenser toutes les `pub fn` appariées à un `foreign import` qui utilisent `H` :
       - `hasMutBorrow` : au moins un paramètre `RMutRef (RNamed H _)`.
       - `hasEffectConsume` : au moins un paramètre `RNamed H _` (par valeur) dans une fonction `Effect`, `EffectFnN` ou `EffectFnAff` (ou une fonction marquée `isConsume`), avec `not (Set.member H parsed.clonedTypes)`.
       - `hasExplicitConsume` : `Set.member H parsed.consumedTypes` ou au moins une fonction `isConsume` prenant `H` par valeur.
       - `hasAsyncBorrow` : au moins une `pub async fn` (ou `-> impl Future`) prenant `RRef (RNamed H _)` ou `RMutRef (RNamed H _)`.
         *(Note : une `pub async fn commit(tx: Tx)` qui consomme `Tx` par valeur ne nécessite PAS `LockTokioMutex`, car `.take()` relâche le verrou avant `.await`.)*
     - Choisir `LockKind` :
       - Si `not cfg.threaded` -> `LockCell`
       - Sinon si `hasAsyncBorrow` -> `LockTokioMutex`
       - Sinon -> `LockStdMutex`
     - Choisir `HandleMode` :
       - Si `hasExplicitConsume || (hasMutBorrow && hasEffectConsume)` -> `HandleOwned lockKind`
       - Sinon si `hasMutBorrow` -> `HandleMut lockKind`
       - Sinon -> `HandleRaw`
3. Écrire les émetteurs de wrapper crate-root (`emitHandleWrapper`) :
   - `HandleRaw` -> `pub use __purust_ffi::H;` (comportement actuel inchangé).
   - `HandleMut LockCell` -> `pub struct H(std::cell::RefCell<__purust_ffi::H>);`
   - `HandleMut LockStdMutex` -> `pub struct H(std::sync::Mutex<__purust_ffi::H>);`
   - `HandleMut LockTokioMutex` -> `pub struct H(tokio::sync::Mutex<__purust_ffi::H>);`
   - `HandleOwned <lock>` -> même chose avec `Option<__purust_ffi::H>`.
   - S'assurer que le wrapper reste compatible avec la passe `threadedRust` (`Purust.Threading`) sans réécriture indésirable sur `RefCell` ou `Mutex`.

**Critère de validation :**
- Vérifier que les handles lecture seule (`HandleRaw`) génèrent exactement le même code Rust qu'avant (0 régression codegen/perf).

---

## Phase 3 : Génération des ponts (`Adapt.purs` et `Bridge.purs`)

**Fichiers concernés :**
- `src/Purust/Ffi/Adapt.purs`
- `src/Purust/Ffi/Bridge.purs`
- `src/Purust/Ffi/Types.purs`

**Travaux :**
1. **Construction en retour (`emitHandleReturn`) :**
   - `HandleRaw` : `std::rc::Rc::new(expr)` (inchangé).
   - `HandleMut LockCell` : `std::rc::Rc::new(crate::H(std::cell::RefCell::new(expr)))`.
   - `HandleMut LockStdMutex` : `std::rc::Rc::new(crate::H(std::sync::Mutex::new(expr)))`.
   - `HandleMut LockTokioMutex` : `std::rc::Rc::new(crate::H(tokio::sync::Mutex::new(expr)))`.
   - `HandleOwned <lock>` : idem avec `Some(expr)`.
2. **Adaptation des paramètres (`&H`, `&mut H`, `H` par valeur) :**
   - **En contexte synchrone (`Effect`, `EffectFnN`, pure) :**
     - `LockCell` : `try_borrow()` / `try_borrow_mut()`, levant `PurustExceptionError::new("H is already borrowed").raise()` en cas de conflit ou réentrance.
     - `LockStdMutex` : `try_lock()` (ou `lock()` si pas d'aliasing sur le même appel), levant `"H is busy"` / `"H lock poisoned"` proprement.
     - `LockTokioMutex` (fonction sync sur un handle aussi utilisé en `async`) : `try_lock()`, levant `"H is busy"` (ne jamais appeler `blocking_lock()` qui panique sur un worker Tokio).
   - **En contexte asynchrone (`pub async fn` dans `EffectFnAff`) :**
     - `LockTokioMutex` pour `&H` / `&mut H` : `.lock().await`, en détectant avant le lock tout aliasing entre deux paramètres du même type `H` dans le même appel (`if std::rc::Rc::ptr_eq(&a_i, &a_j) { return Err(...); }`) pour empêcher tout deadlock.
     - `LockStdMutex` / `LockTokioMutex` pour consommation `H` par valeur (`HandleOwned`) : effectuer `.take()` dans un bloc court `{ ... }` **avant** l'appel `async` pour relâcher le verrou avant le `.await`, et renvoyer `Err("H already consumed")` si `None`.
   - **Extraction `Option` sur `HandleOwned` :**
     - `&H` -> `guard.as_ref().ok_or_else(...)` -> lève `"H already consumed"` (en `Effect`) ou `return Err(...)` (en `EffectFnAff`).
     - `&mut H` -> `guard.as_mut().ok_or_else(...)` -> idem.
     - `H` -> `guard.take().ok_or_else(...)` -> idem.
3. **Gestion des retours empruntés (`&str`, `&[T]`) et portée des verrous :**
   - Ajouter le support de `RSlice elemRust` (`&[T]`) dans `adaptReturn` (`Adapt.purs`) pour convertir directement un retour `&[T]` en `Array` PureScript (`IntArray` / `NumberArray` / `mk_array`).
   - Veiller à exécuter `adaptReturn` **avant** le `drop(guard)` afin que `pub fn name(u: &mut User) -> &str` ou `pub fn bytes(b: &Buffer) -> &[u8]` compile sans aucune lifetime qui échappe au bloc du verrou.
4. **Intégration avec `FfiDirectEff` (`Bridge.purs`) :**
   - Tout pont qui peut lever une erreur de garde (`HandleMut` / `HandleOwned`) doit positionner `noFastExn: false` sur `FfiDirectEff` (pour rester compatible avec le chemin rapide d'exceptions `Effect.Exception`).
5. **Diagnostics de compilation utiles :**
   - Si une fonction pure (hors `Effect`/`EffectFnAff`) prend `&mut H`, émettre un `compile_error!` explicite expliquant que `&mut H` requiert `Effect` ou `EffectFnAff`.
   - Si une fonction prend `&mut H` sur un type non déclaré en `foreign import data` (ex. un record fermé ou un primitive), émettre un `compile_error!` clair.

**Critère de validation :**
- Une fonction `pub fn update(h: &mut Hasher, s: &str)` et `pub fn finalize(h: Hasher) -> String` compilent et s'exécutent en mode `Rc` (`--single-threaded`) ET en mode `Arc` (`--threaded`), sans aucun `Mutex`/`Option` dans `Hasher.rs`.

---

## Phase 4 : Gestion propre des handles inter-modules (optionnel / extension)

**Fichiers concernés :**
- `src/Purust/Ffi/Types.purs` (`IdiomaticFfiConfig`)
- `src/Purust/EmitModule.purs`
- `src/Main.purs`
- `src/Purust/Cache/Driver.purs`, `Store.purs`, `Wire.purs`

**Travaux :**
1. Si nécessaire pour les projets multi-modules partageant un handle FFI entre `ModA.rs` et `ModB.rs`, propager un `handleModes :: Map (Tuple String String) HandleMode` dans `IdiomaticFfiConfig` (sur le modèle de `globalValueEnums`).
2. Inclure `handleModes` dans le fingerprint/cache de `Purust.Cache.*` pour éviter toute désynchronisation en build incrémental.

---

## Phase 5 : Qualité de vie complémentaire (petits gains DX à coût minimal)

1. **Support `Option<&mut H>` :** si pertinent, permettre `Option<&mut H>` dans `adaptArg` (symétrique de `Option<&H>`).
2. **Aide au diagnostic sur `H: !Clone` (Cas C) :** documenter dans `docs/troubleshooting.md` l'erreur `rustc` typique (`the trait Clone is not implemented for ...`) avec les deux remèdes immédiats (`&H` si emprunt, `// purust:consume` si consommation unique sans `&mut`).
3. **Simplifier les exemples de `Result<T, E>` :** supprimer les `.map_err(|e| e.to_string())` superflus dans la doc là où `E: std::fmt::Display` passe déjà directement grâce à `PurustExceptionError::new` et `from_future_with`.
4. **Bonus : souplesse multi-formes sur les types Rust valides (paramètres & retours) :**
   - **Principe strict :** n'accepter que des signatures 100 % Rust valides (jamais de pseudo-syntaxe `!Sized` comme `xs: [T]` ou `s: str`) afin de préserver `rust-analyzer`, `clippy` et `cargo test`.
   - **Variantes idiomatiques pour `Array a` :** en plus de `&[T]`, `Vec<T>` et `&Vec<T>`, accepter `Box<[T]>`, `Rc<[T]>`, `Arc<[T]>`, `Cow<'_, [T]>`, `impl AsRef<[T]>` et `impl IntoIterator<Item = T>` en paramètre (et `Box<[T]>` / `impl IntoIterator<Item = T>` en retour, en complément de `Vec<T>` et `&[T]`).
   - **Variantes idiomatiques pour `String` :** en plus de `&str`, `String`, `&String` et `RawString`, accepter `Cow<'_, str>`, `Box<str>`, `Arc<str>`, `Rc<str>`, `impl AsRef<str>` et `impl Into<String>` (utile notamment pour réexporter directement des fonctions Rust existantes).
   - **Zéro-copie sur `&[T]` :** spécialiser `RSlice` dans `Adapt.purs` pour emprunter directement la slice sous-jacente quand `Value` porte déjà un `IntArray`, `NumberArray` ou `Array<Value>` (avec fallback `Vec` uniquement sur les représentations mixtes), rendant le choix `&[T]` vs `Vec<T>` réellement significatif en performance.
   - **Garde-fou immuabilité :** rejeter explicitement `&mut [T]` et `&mut Vec<T>` sur un `Array` PureScript immuable par un `compile_error!` clair (la mutation en place ne doit rester autorisée que sur les handles opaques `foreign import data H` dans `Effect` / `EffectFnAff`).

---

## Phase 6 : Suite de tests complète (Rc + Arc + cas limites)

**Fichiers concernés :**
- `tests/codegen/idiomatic-ffi-ergonomics.mjs` (tests unitaires de codegen)
- `tests/tast/idiomatic-ffi.mjs` (compilation TAST + `cargo build` + exécution réelle)

**Cas de tests obligatoires (exécutés en mode normal `Rc` ET en mode `--threaded` `Arc`/Tokio) :**
1. **Cas A (handle lecture seule `&H`) :** vérifier l'absence totale de `RefCell` / `Mutex` / `Option` dans le Rust généré.
2. **Cas B1 (`&mut H` seul, sync et async) :**
   - `Counter` / `Logger` sync (`&mut Counter` -> `RefCell` en `Rc`, `std::sync::Mutex` en `--threaded`).
   - `AsyncClient` (`pub async fn step(c: &mut AsyncClient)` -> `tokio::sync::Mutex` + fonction sync `try_lock` sur le même type).
   - Retour emprunté sous verrou (`pub fn peek(c: &mut Buffer) -> &str` et `-> &[i64]`).
3. **Cas B2 (`&mut H` + consommation `H` par valeur, ex. `Hasher` sync + `Tx` async) :**
   - Séquence normale (`new` -> `update` x2 -> `finalize` -> valeur exacte).
   - Double consommation (`finalize` x2) -> exception `Effect` / rejet `Aff` rattrapable (`"Hasher already consumed"`), zéro panic, zéro UB.
   - Utilisation après consommation (`finalize` puis `update` ou `inspect`) -> erreur rattrapable propre.
   - `async fn commit(tx: Tx)` sans `&mut` async -> vérifier que `std::sync::Mutex` est choisi et que le verrou est relâché avant `.await`.
   - `#[derive(Clone)]` + `&mut H` -> vérifier qu'il n'est PAS consommé automatiquement.
4. **Cas C (`// purust:consume` sans `&mut H`, ex. `OneShot`) :**
   - 1er appel réussit, 2e appel lève une erreur rattrapable `"already consumed"`.
   - Contrôle négatif : type `Copy`/`Clone` (`Uuid`-like) passé par valeur dans `Effect` **sans** `// purust:consume` reste réutilisable sur 2 appels consécutifs.
5. **Cas limites de sûreté :**
   - Aliasing dans un même appel (`merge(dst: &mut State, src: &State)` appelé avec `merge s s`) -> erreur propre, **aucun deadlock** (sync `RefCell` et async `tokio::sync::Mutex`).
   - Réentrance par callback (`withCallback(h: &mut State, f: impl Fn())` où `f` rappelle une fonction sur `h`) -> erreur propre, aucun panic.
   - Fonction pure prenant `&mut H` -> rejetée à la compilation par `compile_error!`.
   - Annulation `Aff` (`killFiber`) pendant un `async fn query(tx: &mut Tx)` -> verrou libéré proprement par `Drop`, rollback dans `generalBracket` exécuté sans deadlock.
6. **Non-régression globale :**
   - `npm run check` (`check:conventions`, `check:docs`, `sync-docs --check`).
   - `npm run test:codegen`, `npm run test:tast`, `npm run test:runtime`, `npm run test:package`.
   - Vérification `altbak.pub` (0 régression de performance ou d'oracle).

---

## Phase 7 : Mise à jour de la documentation

**Fichiers concernés :**
- `docs/ffi-idiomatic.md` : ajouter `&mut H`, la consommation automatique (Cas B2), `// purust:consume` (Cas C), et le retour `&[T]`.
- `docs/ffi-ownership.md` : mettre à jour le Cas 2 (`Db.rs`) pour montrer la version sans `Mutex<Option<...>>` manuel (et conserver une note courte expliquant ce que `purust` génère sous le capot).
- `docs/troubleshooting.md` : documenter les diagnostics `&mut H` en fonction pure, aliasing / reentrancy, et `// purust:consume`.
- `README.md` : mettre à jour le tableau `Ownership, mutability, and linearity` et le lien si nécessaire.
- `docs/internals/module-map.md` : vérifier la couverture 1:1 avec `src/Purust/Ffi/Handles.purs`.
- `CHANGELOG.md` : consigner la nouveauté dans `[Unreleased]`.

---

## Phase 8 : Nettoyage et migration FFI idiomatique de l'écosystème (`b8x`, `purust`, `gopurs`, `phpurs`, `purust-*`)

Une fois la DX FFI idiomatique (`&H`, `&mut H`, consommation automatique, `// purust:consume`, `Result<T, E>`, `Option<T>`, `&str`/`&[T]`) en place, passer en revue et nettoyer les fichiers FFI existants dans l'écosystème :

1. **`b8x` :**
   - Migrer et nettoyer tous les fichiers FFI `.rs` (ex. `Postgres.rs`, `RabbitMq.rs`, `Hash.rs`, `Native.rs`, `Util/Html/Clean/Clean.rs`, etc.) vers du Rust 100 % idiomatique (zéro préfixe de module, zéro thunk `Effect` / `EffectFnAff` manuel, zéro `Mutex<Option<...>>` / `RefCell` bricolé, zéro conversion UTF-16 manuelle, zéro fuite `purust_*` évitable).
   - Harmoniser et nettoyer au passage la FFI `.go` et `.php` de `b8x` là où des reliquats manuels subsistent.
2. **`purust` :**
   - Auditer et nettoyer les fichiers FFI internes du compilateur (`src/**/*.rs`, `src/**/*.go`, `src/**/*.js`) : supprimer la plomberie legacy et les wrappers manuels devenus inutiles, tout en préservant les performances (ex. bitsets natifs, chemins chauds) et la compatibilité `build:native`.
3. **`gopurs` et `phpurs` :**
   - Auditer et nettoyer les fichiers FFI internes de `gopurs` et `phpurs` dans le même esprit de sobriété et de cohérence multi-backends (suppression des reliquats legacy, signatures idiomatiques sans fuites internes évitables).
4. **`purust-*` (si besoin) :**
   - Passer en revue les dépôts `purust-*` pour simplifier les `.rs` encore verbeux (préfixes de module, boxing `Value` manuel, wrappers `RefCell`/`Mutex` ou helpers `purust_*` évitables) uniquement lorsque cela n'impacte ni les performances ni les capacités du compilateur.

**Critères de validation :**
- Compilation et exécution complètes des suites de tests sur chaque dépôt touché (`b8x`, `purust`, `gopurs`, `phpurs`, `purust-*`).
- Zéro régression de performance (runtime et temps de compilation) et respect strict de l'isolation par worktree.

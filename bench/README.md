# Mesures et diagnostics

Ces outils s’exécutent depuis la racine du dépôt. Les mesures de référence et
le protocole de publication restent dans le
[README d’altbak.pub](../../../altbak.pub/README.md). Les temps obtenus avec
instrumentation servent au diagnostic ; ils ne remplacent pas ces baselines.

Les outils JSON utilisent Python 3, Rust/Cargo, le compilateur purust construit
et le dépôt voisin `../../altbak.pub` (harnais et corpus). Les scripts Node
requièrent les dépendances du projet. Les sorties vont dans les workspaces
désignés par les arguments, hors des sources de ces outils.

## Construire et mesurer le corpus JSON

| Outil | Rôle |
| --- | --- |
| [build-json.py](build-json.py) | Reconstruit le corpus avec les pilotes officiels d’altbak, vérifie les empreintes des entrées et préserve éventuellement le binaire avec `--snapshot`. |
| [paired.py](paired.py) | Exécute les six permutations des phases, vérifie l’oracle et les échantillons, puis rapporte les médianes ; accepte des binaires Go/C et une référence Rust préservés. |
| [consume-json.py](consume-json.py) | Construit une variante séparée incluant le consommateur PureScript dans la fenêtre chronométrée. Ce périmètre diffère de la cellule JSON publiée. |

```bash
python3 bench/build-json.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4
python3 bench/paired.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4 \
  --corpus ../../altbak.pub/test/fixtures/json-decoding/corpus.json \
  --go /chemin/benchmark-go --c /chemin/benchmark-c
```

Chaque outil Python accepte `--help` pour ses arguments.

## Comprendre les allocations

| Outil | Rôle |
| --- | --- |
| [instrument.py](instrument.py) | Modifie un workspace de diagnostic pour compter allocations, octets et temps par passe ou cas du corpus. `build-json.py` régénère les sources canoniques. |
| [stages-json.py](stages-json.py) | Copie le workspace et attribue allocations et temps à des étapes disjointes : index de texte, résultat et reste du programme. |
| [allocation-stacks.py](allocation-stacks.py) | Copie le workspace et attribue les allocations aux piles d’appel pendant une passe combinée. |
| [backtrace-main.rs](backtrace-main.rs) | Gabarit d’allocateur pour capturer un échantillon borné de backtraces avec `DIAG_BT_START`, `DIAG_BT_COUNT` et `DIAG_BT_OUT`. |
| [aggregate-bt.py](aggregate-bt.py) | Agrège les backtraces de ce gabarit et classe les sites d’allocation. |

Employer un workspace dédié : l’instrumentation y est conservée jusqu’à la
prochaine reconstruction. Pour symboliser les backtraces du gabarit, compiler
avec `CARGO_PROFILE_RELEASE_DEBUG=true`.

```bash
python3 bench/instrument.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4 \
  --purust bin/purust --corpus ../../altbak.pub/test/fixtures/json-decoding/corpus.json \
  --single-cases /tmp/json-single
python3 bench/aggregate-bt.py /chemin/allocations.log
```

## Examiner le compilateur

[dump-ir.mjs](dump-ir.mjs) écrit l’entrée réelle de la génération Rust après
PBO. Il utilise les modules JS construits dans `output/` ; `--syntax` retire
les enveloppes de type de l’affichage. Son cache PBO temporaire est supprimé
en fin d’exécution.

```bash
node bench/dump-ir.mjs /chemin/output Nom.Du.Module /tmp/module-ir.txt
```

[profile-native.mjs](profile-native.mjs) utilise `sample` sur macOS pendant
cinq secondes au début d’une phase `--trace-phases`, puis arrête cette
compilation de diagnostic. Il réutilise le TAST d’un bootstrap conservé par
`npm run build:native:rust -- --keep-workspace` et écrit le profil, le journal
et les événements horodatés dans ce workspace.

```bash
node bench/profile-native.mjs /chemin/purust-native-build-XXXXXX \
  "codegen PureScript.Backend.Optimizer.Semantics"
```

`PURUST_NATIVE` sélectionne le binaire et `PURUST_PROFILE_NAME` le préfixe
des fichiers. Pour un binaire instrumenté, `PURUST_PROFILE_LINE` remplace
le marqueur de phase par un préfixe de ligne de diagnostic.

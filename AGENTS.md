# AGENTS.md — scheme-langserver Agent Guide

Operational guidance for changes in this repository. Keep this file focused on
current conventions and traps; put design history and long investigations in
`doc/`, not here.

## 1. Project map and dependency rules

**scheme-langserver** is a Chez Scheme LSP server managed with Akku. It supports
R6RS (default), R7RS, S7, and Fluent Scheme.

- `virtual-file-system/` — documents, file/library trees, and `index-node` ASTs.
- `analysis/` — tokenizer, identifier resolution, dependency graph, macro
  expansion, type inference, and document checkers.
- `protocol/` — LSP parsing, API handlers, scheduling, and diagnostics.
- `util/` — shared utilities.
- `tests/` — SRFI-64 unit, API, integration, and robustness tests.
- `bin/` — benchmarks and log-replay tools.

| Layer | May import from |
|-------|-----------------|
| `protocol/` | `analysis/`, `virtual-file-system/`, `util/` |
| `analysis/` | `virtual-file-system/`, `util/` |
| `virtual-file-system/` | `util/` only |
| `util/` | no project-internal imports |

Never let `analysis/` import `protocol/`. Check subdirectories for more specific
`AGENTS.md` files and update applicable guidance when documented behavior changes.

## 2. Build and run

Prerequisites: Chez Scheme (`scheme`) and Akku (`akku`). Always activate the
project environment first:

```bash
source .akku/bin/activate
```

Local development build:

```bash
compile-chez-program --full-chez run.ss
```

Release build (requires static-linking prerequisites):

```bash
bash build.sh
```

Run from source or use the generated binary:

```bash
scheme --script run.ss
./run
```

Use `--full-chez` for builds: workspace-cache saving needs `fasl-write`, which is
unavailable with the petite-only runtime.

Important runtime switches:

- `-t enable|advance|disable` — basic type inference (default), expensive
  recursive-return/rest-element passes, or no type inference.
- `-a enable|disable` — automatic macro resolution and macro type inference;
  default off.
- `-m enable|disable` — multithreading; default on.
- `-c <dir>` / `--cache-path <dir>` — workspace FASL cache; default off.
- `-p akku|txt` or repeated `-f <extensions>` — mutually exclusive file filters.
- `-e r6rs|r7rs|s7|fluent` — top environment.

`analysis/top-environment.sls` owns environment parsing, validation, and basic
properties. `goldfish` normalizes to `'s7`. Keep VFS syntax matching local to
VFS rather than importing this analysis module and creating a layer cycle.

`type-inference-advanced?` is exported from
`analysis/type/substitutions/generator.sls`. Fixpoint collection always runs;
only solving and the rest-element post-pass are gated. The 11-argument
`init-server` form sets the flag before spawning workers; shorter arities inherit
the parameter's current value. Tests for these passes set the parameter directly.
The cache manifest distinguishes basic and advanced sessions.

## 3. Tests and fixtures

Tests use `(srfi :64 testing)` and end with a failing-process exit code:

```scheme
(test-begin "group-name")
  (test-equal expected actual)
  (test-assert (predicate? value))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
```

Run one test while developing, then the relevant suite or full suite:

```bash
source .akku/bin/activate
scheme --script tests/analysis/dependency/test-file-linkage.sps
bash test.sh
scheme --script tests/robustness/robustness-lsp-replay.sps
```

After editing `.sls` files, clear stale compiled project libraries before testing:

```bash
rm -rf .akku/libobj/scheme-langserver
```

This avoids stale code, unbound-variable errors, and FASL version mismatches.

The pre-commit hook runs protocol API tests and can take several minutes on a
cold cache. Never bypass it with `git commit --no-verify`; fix the failure or
warm the cache with `bash test.sh`.

Workspace fixtures live in `tests/resources/workspace-fixtures/<name>/`. Use
`.scm.txt` when the `'txt` filter should accept fixture sources:

```scheme
(let* ([fixture (string-append (current-directory)
                               "/tests/resources/workspace-fixtures/simple-lib")]
       [workspace (init-workspace fixture 'txt 'r6rs #f #f)])
  ...)
```

`init-workspace` arguments are: absolute path, file filter (`'akku`, `'txt`, an
extension list, or a predicate), top environment, threaded?, type-inference?,
and optional cache path. Use `#f` for threading and type inference unless the
test needs them. Use `walk-file` to find a file recursively.

## 4. Coding style

Match surrounding code. In particular:

- Two spaces, LF endings, no tabs or column alignment.
- `let`/`let*` bindings indent four spaces from the keyword; bodies indent two.
- Functions and variables use `kebab-case`; record accessors use
  `<record>-<field>`; private helpers commonly use `private:<name>`.
- Library names follow `(library (scheme-langserver <path>) ...)`.
- Group imports by subsystem with blank lines between groups.
- Use `for-each`, not `map`, when discarding results for side effects.
- Use `string=?` for strings, `equal?` for deep structures, `eq?` for symbols,
  and `=` only for numbers.

```scheme
(test-begin "group-name")
  (let* ([foo (init-foo)]
      [bar (workspace-bar foo)]
      [baz (construct-baz bar)])
    (process-baz baz)
    (test-equal #t
      (contain?
        (type:interpret-result-list baz)
        check-base)))
(test-end)
```

Do not add comments that merely restate code or record obsolete change history.
Update comments and docstrings when behavior changes.

## 5. Identifier rules and virtual file system

Identifier rules model lexical scope with three `index-node` fields:

| Field | Meaning |
|-------|---------|
| `references-export-to-other-node` | This node defines the identifier. |
| `references-import-in-this-node` | This node and descendants can see these references. |
| `excluded-references` | These references are hidden from this node downward. |

When changing binding forms (`lambda`, `let`, `do`, `define`, `syntax-case`,
etc.), preserve all three kinds of edges. Test both positive visibility and
negative cases such as a `do` variable in its own initializer.

Shared/cyclic literals require care:

- `match-index-node` getters follow `index-node-shared-reference` while matching.
- Call `dereference-index-node` before mutating a node, relying on canonical
  identity, or directly traversing children outside the match protocol.
- Shared-reference helpers and `collect-parameter-pairs` /
  `check-duplicate-identifiers` live in `analysis/identifier/util.sls`.

`identifier-reference-usage-count` is mutable. Increment it only when
`abstract-interpreter.sls` resolves an actual leaf use, not inside
`find-available-references-for`, which also serves internal lookups. Unused
imports and locals are checked separately under `analysis/document-checker/`.

Do not reintroduce post-phase undefined-identifier diagnostics without reliable
binding-position tracking: `find-available-references-for` also returns empty
for local bindings, so a naive implementation produces false positives.

Other frequent traps:

- `directory-list` returns bare filenames; prepend the parent directory and
  `directory-separator` when constructing paths.
- Prefer `(source-file->annotations source path)` when source is already in
  memory; the one-argument form rereads disk.
- Library files have a `(library ...)` header; scripts do not. Scripts attach to
  the root library node and bypass the linkage graph during refresh.
- Matrix storage is row-major; derive dimension with
  `(sqrt (vector-length matrix))`.
- `path->uri` / `uri->path` live in `util/path.sls`; file URIs use
  `file:///absolute/path`.

## 6. Type rules and pattern matchers

### Type distinctions

`nothing?` is Bottom: no value can inhabit it, and it is a subtype of every
type. Use it for expressions that cannot return normally, not for inference
failure, resource exhaustion, or an empty interpretation-result list. Those
remain `something?` or `'()`; `inner:void?` is a normal return type. Ordinary
interpretation removes Bottom when any other candidate is present. Fixpoint uses
`type:environment-preserve-bottom?` to delay that normalization until solved
candidates have been collected.

The interpreter normalizes only nonproductive cycle residues: a repeated
`index-node` whose path crosses no `inner:list?`, `inner:pair?`, `inner:vector?`,
or arrow constructor. Nested calls drop these residues when concrete candidates
exist; only the outermost call replaces leftovers with `something?`. Cycles
through a type constructor may be genuine recursive types and must be preserved.
Never remove all unresolved `index-node` cycles indiscriminately.

`inner:pair?` means any cons cell; `inner:list?` means a proper list. The `cons`
rule returns `inner:pair?`, while `append` and `reverse` return `inner:list?`.
Replacing an `append` accumulator with `cons` can therefore break named-let
substitution generation even though the runtime value is a proper list.
Semtype encodes fixed positional lists as nested pair products and supports one
`...` or `**1` segment, including a fixed suffix. Multiple repetition markers
remain unsupported. Recursive judgments use per-derivation coinductive relations
and memo tables; universe, empty, and repeated-list identities are thread-local.
Convertible arrows use argument-list domains and contravariant function
subtyping. Record values use their predicator `identifier-reference` as the
nominal type; constructors/getters/setters use ordinary arrow signatures without
a record-specific DSL marker. Predicator calls and binder nodes attach their
boolean arrow directly. The interpreter must not expand predicator references
in type positions: they are nominal types, not predicate calls. Semtype converts
predicator references and their parent chains, so children inhabit their parent
family while unrelated records are disjoint.

Record fields intentionally stay `something?`. Do not refine shared definition
signatures from constructor call sites: different instances can have different
field types, and the locally visible calls are not a closed world. Default
constructors preserve only the field count, including parent fields; custom
`protocol` constructors use a variadic `something?` domain. Reanalysis replaces
signatures instead of appending them. Type-mismatch checking must stay silent
for unknown types, compatible overloads, or resource degradation; report only
definite incompatibility across all available signatures. Type-mismatch
checking is advance-only: basic keeps the 2.2.0 behavior and does not run the
additional whole-workspace diagnostic interpreter. Advance retains deep
interpretation with its separate limits.

`type:default-max-results` controls the result limit used by the short
resource-context constructors. Parameterize it for benchmarks instead of patching
source constants; the five-argument constructor overrides it explicitly.
`type:default-max-allocated-bytes` is an optional, default-off soft allocation
budget; the six-argument constructor overrides it explicitly. It samples Chez's
process-wide `bytes-allocated`, so concurrent contexts can affect one another.
It is not a per-thread allocation count, resident-memory measure, or hard cap.

Run type benchmarks through the fresh-process wrappers, serially:

```bash
source .akku/bin/activate
bash bin/benchmark-type-inference.sh basic 100
bash bin/benchmark-max-results.sh 100
bash bin/benchmark-type-quality.sh 100
```

They default to a 600-second timeout and 4 GiB address-space limit per case and
report peak RSS. `BENCHMARK_TIMEOUT_SECONDS`, `BENCHMARK_MAX_AS_KIB`, and
`BENCHMARK_OUTPUT_DIR` are configurable; setting the address-space limit to 0
disables it explicitly. Do not run these benchmarks concurrently with the full
test suite or another memory-heavy analysis.

### `syntax-candy` and R6RS meta-rules

- `...` means zero or more; `**1` means one or more.
- A trailing `something?` is a mandatory one-argument segment, not a rest marker.
- Zero-consumption by `...` is supported; `**1` must consume at least one.
- Meta-level arrow application is arity-checked. A wrong template silently leaves
  valid calls untyped, so check mandatory segments against the builtin's real
  arity range.
- Keep meta-rule validation in tests, not server startup. Run
  `tests/analysis/type/substitutions/test-rnrs-meta-rules-validation.sps` for
  shape, duplicate, sentinel, and repetition checks; route special forms directly
  in `generator.sls` without a runtime registry.
- Express optional trailing arguments with overloads per arity, or a trailing
  `something? ...` when any extra count is accepted.
- Preserve list-valued bindings with `candy:match-left` when input contains
  elastic segments; `match-right` can fragment them. When a caller needs both
  matchability and left bindings, use `candy:match-left-if-possible` instead of
  computing the same segmentation and matrix twice. Its empty successful result
  is `'()`, which is true in Scheme conditionals; failure is `#f`.
- Segmentation caches are per-thread weak-identity tables. Do not replace them
  with shared mutable hashtables or unbounded strong caches.

### `ufo-match` and `match-index-node`

- `:_` is the non-binding wildcard; `_` is an ordinary pattern variable.
- Every file using `match-index-node` operators must directly import
  `(ufo-match-steer)`: R6RS imports are not transitive, and auxiliary keywords
  otherwise degrade into ordinary symbols.
- Use `x **1` as an improper tail. `(x **1)` as a sublist is not equivalent.
- `(:= proc <bare-var>)` may produce an opaque `match-tail`; prefer binding child
  nodes with `(xs ...)` and mapping over them.

`analysis/type/substitutions/rules/trivial.sls` has an `index-of` that expects a
list, not a vector. Passing a vector can raise inside an engine and starve a
multithreaded request worker.

## 7. Macro expansion and macro type inference

Automatic macro analysis is IR-only and macro-agnostic. Read
`doc/analysis/ir-auto-route-walkthrough.md` before nontrivial changes.

- The identifier router's generic arm handles library-resolved
  `define-syntax`-headed call sites through `ir-auto-route:try-expand`.
  Hand-written include/resolve, `ufo-try`, and goldfish rules retain priority.
- `ir-auto-route:enabled?` defaults off. `run.ss -a enable` or `init-server`'s
  ninth argument sets it before workers spawn; shorter arities inherit it.
- `analysis/identifier/expander/chez-ir.sls` wraps Chez's `sc-expand` records
  switch. It must remain `#!chezscheme` on the first line, immediately before
  `(library ...)`, because it uses kernel primitives.
- Bootstrap with `(environment ...)` first. Never load an already registered
  library again: duplicate Chez compilation instances break cross-instance
  calls. Use the source-load fallback only when the library is not locatable.
- Expansion environments use Chez, the macro's library, and the document's own
  imports. The interaction environment is a last resort; probes must check both
  global lookup and quoted-symbol presence. Never probe with `_`.
- The compiled-binary fallback intentionally uses a top-level literal
  `(environment ...)`. Do not move it into a lambda without testing a freshly
  compiled binary.
- Macro type inference is expansion-driven through `type:expand-and-infer`.
  Its virtual document is built with `make-index-node`, inherits the caller's
  ordered references, and registers local binders before running the real
  generator. `generator.sls` injects the entry point to avoid a library cycle.
- Keep negative caching and `chez-ir-rebuild-budget`: pathological expansions
  must be stopped during reconstruction, not after allocating the whole tree.
  Expansion failure intentionally produces no derived references; inspect
  `ir-auto-route:stats` / `REPLAY_TRACE` when debugging.

Key regression tests include `test-ir-auto-route-no-double-load.sps`,
`test-sc-expand-differential.sps`, `test-ir-auto-route-load.sps`, and
`test-ir-type-flow.sps`. `chez-ir-call-site-type-flows` is a differential-test
oracle, not the production inference engine.

## 8. Workspace cache

The cache uses native Chez `fasl-read` / `fasl-write` to persist the VFS,
documents, identifier-reference network, and dependency graph, skipping a full
`init-references` on restart. Manifest mismatch or load failure falls back to a
cold start; changed files are refreshed incrementally. Diagnostics are persisted,
while undiagnosed paths are cleared before saving.

```bash
./run --cache-path ~/.cache/scheme-langserver
```

After rebuilding the server or changing analysis rules, stop the old server
before deleting its cache. Otherwise stale references or diagnoses can be loaded,
and the old server's graceful shutdown can recreate the deleted cache. This is
especially important for same-commit/dirty-tree rebuilds whose version string
may not change.

On this repository, warm-cache initialization is much faster than cold analysis,
but saving the full graph at graceful exit has a measurable cost. Use
`README.md` and `doc/analysis/workspace.md` for current benchmarks rather than
copying new timing history into this guide.

## 9. Concurrency and tokenizer invariants

- Keep `request-queue-pop`'s empty-queue wait recursion in tail position and
  dequeue only in the loop's else branch. Falling through after recursion loses
  requests and corrupts queue state.
- In multithreaded mode, handle `shutdown` and `exit` on the main thread. Chez
  `(exit)` on a pool worker terminates only that thread. Queue draining is
  bounded, and cache saving is serialized with workspace updates.
- `init-references` runs inside a workspace cancellation barrier. A cancelled
  engine resumes while the barrier is active and stops only after all
  `threaded-map` children join. The depth must survive engine-driven
  `dynamic-wind` unwinding; clear it only on actual return or exception.
- Do not share mutable hashtables or memo caches across worker threads without
  synchronization. Reference memos are per-thread; thread parameters are
  inherited by forks, so cache identity also uses `get-thread-id` rather than
  only checking for `#f`.
- Ordinary request errors are caught by `private:try-catch`; the consumer loop
  also guards engine/runtime escapes. Check logs before assuming a missing LSP
  response is a queue bug.
- Tolerant tokenizer patches preserve source positions by equal-length
  replacement, except the explicit old-FASL give-up path. Do not introduce
  length-changing patches without redesigning position biases.
- Stop tokenization on `eof-object?`, including `#!eof`, and re-raise
  `tokenizer-error0` without wrapping it once per outer datum.

## 10. Debugging and useful commands

Structured logs contain timestamped `read-message` / `send-message` pairs.
Compare timestamps for the same request id. If reads continue but responses
stop, inspect the request worker, workspace mutex, and engine exceptions.

Replay a client log placed at `~/ready-for-analyse.log`:

```bash
source .akku/bin/activate
rm -rf .akku/libobj/scheme-langserver
scheme --script bin/log-debug.sps           # deterministic, single-threaded
scheme --script bin/parallel-log-debug.sps  # concurrent
```

Replays write `~/scheme-langserver.out` and `~/scheme-langserver.log`. When
responses are absent, check client cancellation and normal broken-pipe errors at
EOF first. `didChange` does not auto-cancel pending requests; unexpected response
loss often indicates stale `.so` files or an exception in the replay log.

```bash
# Find tests for a procedure or module
grep -r "library-import-process" tests/

# Count responses in replay output
grep -c '"id":' ~/scheme-langserver.out
```

To check whether a symbol is exported, inspect the library's `(export ...)`
form rather than guessing from its definition.

## 11. Current open issues

| Location | Issue | Impact |
|----------|-------|--------|
| `analysis/abstract-interpreter.sls` | Self-defined macro partial evaluation lacks a recursion guard. | Medium: possible infinite loop. |
| Workspace initialization | Very large or macro-dense projects can still exceed client timeouts; expansion attempts need measurement and possibly a budget. | Performance caveat. |

Detailed design and debugging material lives in:

- `doc/analysis/identifier.md`
- `doc/analysis/ir-auto-route-walkthrough.md`
- `doc/analysis/type/type.md`
- `doc/analysis/workspace.md`
- `doc/analysis/dependency/file-linkage.md`
- `doc/protocol/analysis/request-queue.md`
- `doc/testing/debugging.md`

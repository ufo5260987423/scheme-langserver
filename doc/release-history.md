# Release History

## 2.3.1

Bug-fix release preserving macro-expanded bindings whose uses occur outside the macro call's source span.

### What's new in 2.3.1
- **Macro expansion / identifier analysis**:
  - Fixed route-3 use-less-binding merging to apply the same source-span filtering when deciding whether a binding has covered uses and when synthesizing its references. Bindings introduced inside a macro call are no longer discarded merely because every use occurs later in the caller, as in `(defvar x)` followed by `(+ x 2)`.
  - Added a real-workspace regression fixture covering definition/reference recovery for these escaping uses.

## 2.3.0

Document synchronization and type-semantics release: unsaved buffers are indexed from the text the client sends, type inference gains a Bottom type and nominal record types under explicit resource budgets, and a batch of protocol robustness fixes lands from external contributors.

### What's new in 2.3.0
- **Document sync**:
  - Buffers opened before they exist on disk are now indexed: `didOpen` registers the document from the text the client sent (bypassing the file filter, creating folder nodes for directories that don't exist yet), `didClose` drops a document that was never saved (unregistering any library it defined and pruning folders that only existed for it), and `didChange` for an unknown document is ignored instead of raising.
  - `didOpen` for a new on-disk file attaches it incrementally (`attach-new-file-and-refresh`) and refreshes only its importers, replacing the previous full workspace refresh.
- **Type system**:
  - New Bottom type (`nothing?`) for expressions that cannot return normally; non-productive interpretation-cycle residues are normalized while genuine recursive types through pair/list/vector/arrow constructors are preserved.
  - Record values are typed by their predicator reference as a nominal type: children inhabit their parent family, unrelated records are disjoint. Record fields stay conservative (`something?`), and constructor signatures preserve field counts.
  - Interpreter resource use is bounded: result-count limits plus an optional allocation budget, with fresh-process benchmark wrappers (`bin/benchmark-*.sh`) reporting peak RSS. Deep whole-workspace type-mismatch diagnostics now run only under `-t advance`; basic keeps the 2.2.0 behavior.
  - Semtype fixes: fixed positional lists as nested pair products (one `...`/`**1` segment), preserved list/arrow semantics, `rnrs-meta-rules` signatures audited and validated against real arities, vector literals and `case` clauses typed, variadic signatures preserved when no candidates exist.
- **Analysis**:
  - Library-form `include` references are supported.
  - The dependency graph recognizes `alias` import clauses, and re-exports count as import usage (fewer unused-import false positives).
  - R7RS standard-library names corrected to their hyphenated forms (`(scheme process-context)`, `(scheme case-lambda)`).
- **Protocol robustness** (external contributions, PRs #91–#97):
  - Notifications no longer receive error responses.
  - `initialize` falls back to `rootPath` and `workspaceFolders` when `rootUri` is null (e.g. Helix).
  - Completion no longer crashes on whitespace inside a top-level list.
  - The tokenizer no longer crashes on an empty document.
  - Request cancellation is deferred while reference analysis holds the workspace.
- **Internal**: top-environment configuration centralized in `analysis/top-environment.sls`; VFS and util helpers extracted; unused `init-server` arities pruned; shared millisecond-clock helper; docs and comments refreshed.

## 2.2.0

Type-inference quality and performance release: set-theoretic type semantics, recursive-return and variadic-rest inference (opt-in), and fixes for proper-cyclic-literal hangs.

### What's new in 2.2.0
- **Type semantics engine** (`analysis/type/semantic-subtyping/`): set-theoretic type-equivalence and semantic subtyping with per-thread memos, arrow-dominance elimination, and a two-order display invariant. Hover and the full type report now compact candidate overloads semantically (no information loss; e.g. `natural-order-compare`'s 73-signature numeric-tower cross product collapses to 6 mutually-exclusive signatures).
- **Recursive-return fixpoint (P1)** and **dotted-rest element inference (P3)**: recursive calls converge to concrete return types (Dialyzer-style iteration, direct/mutual recursion, named let), and variadic functions get concrete rest-element signatures from call sites and `apply` tails.
- **`-t advance` gate**: both expensive passes run only in the new `advance` level of the tri-state `-t/--type-inference` option (`enable` (default) / `advance` / `disable`). Measured on this repo (834 documents): full init with type inference **~11 s basic vs ~32 s advance**; a pathological single interpretation in srfi-115's `regexp-impl.scm` (~22 s) only runs under `advance`. The workspace-cache manifest (format-version 3) keys on the flag.
- **Fixes**: proper cyclic literals (`#0=(1 2 3 . #0#)`) hung the fixpoint pass's define-name collection (missing visited set) — workspace init on such files went from >90 s hang to ~17 ms; a self-cyclic literal inside a lambda body hung `fixpoint-find-calls` forever (the visited set did not cut recursion, and collection rides the generator walk, so basic mode hung too) — it now cuts recursion outright and shared subtrees are walked once; `rnrs-meta-rules` arities audited against the DSL arity gate; type-DSL fixes (zero-consumption elastic `...` segments bind empty, arrow returns no longer dropped in `type:->?`).
- **Tooling**: `bin/output-type-analysis.ss` opts in to full inference, no longer truncates its report, and safely overwrites an existing output file.
- **Internal**: the seven type-analysis documents merged into a single `doc/analysis/type/type.md` (landed P0–P3 plan content removed); stale comments swept across analysis/protocol/tests/bin (route-2-era wording, dead doc links, dead fixpoint parameter); `test-define.sps` opts into the advanced gate (was red since the gate landed).

## 2.1.11
Macro release: automatic macro resolution rebuilt on Chez's own expander IR, macro-aware type inference, and a fix that makes macro expansion work in compiled binaries.

### What's new in 2.1.11
- **Macro resolution (identifier analysis)**:
  - The self-built macro expander pipeline ("route 2") is retired. Automatic macro resolution is now IR-only and macro-agnostic: the router arms Chez's own expander (`sc-expand`, via the undocumented records switch) at every macro call site, extracts bindings/references from the resulting Lsrc IR, and synthesizes them onto the document. This covers the `ufo-match` family, `match-index-node`, and — through a new generic arm — every macro resolvable via library imports, including user-defined macros.
  - Expansion environments bootstrap with exact compile-time semantics: the call site's own imports are honored, workspace libraries are loaded only as a fallback (never double-loading an already-registered library), and two-sided probes (global-lookup + quoted-symbol containment) guard against lenient interaction-environment false positives.
  - Pattern-variable bindings are now anchored at pattern positions (Chez's own attribution), and each `case-lambda`/syntax clause gets its own scope.
  - New opt-in switch `-a` / `--auto-expand` (also an `init-server` argument and a config-file key); default off.
- **Type inference**:
  - Macro type inference is expansion-driven, mirroring the identifier side: Chez expands the call site, the expansion is rebuilt as a fully annotated s-expression (single-clause `case-lambda` applications beta-reduced to `let`s), interpreted in a bounded virtual document that inherits the caller's reference table, and the results map back by source position. The value-flow chain now closes end-to-end through pattern variables.
  - Resource controls make whole-repo type inference feasible: import-set caching per document text, negative caching of unexpandable call sites, per-call-site expansion retention bounds, and a rebuild budget that aborts pathological expansions during construction (one `match-index-node` call site in this repo expands to 3.5 M nodes). Whole repo + type inference: 474 ms init, 471 MB peak (previously OOM at 12 GB).
- **Bug fixes**:
  - Compiled binaries could never expand macros whose home library is compiled into the binary itself (practically `virtual-file-system/index-node`, i.e. every `match-index-node` call site when the server analyzes its own sources): runtime `(environment ...)` reports "library not found" and the `(load source)` fallback registers a second compilation instance that poisons all subsequent cross-instance calls. Fixed by embedding compile-time-resolved environments for such libraries (`private:embedded-self-lib-envs`).
  - `init-server`'s shorter arities no longer drop the auto-expand setting when delegating.
  - The ~38 s cold-initialization issue is resolved: the root cause was ~3200 macro-expansion attempts during init, mostly on pathological macros in test fixtures; caches and budgets above remove the blow-up (measured: LSP handshake ~8 s without macro parsing, ~18 s with, on this repo).
- **Performance**:
  - Memoized `chez-ir` walkers (available? self-check, accessors of record types), merged the references/bindings walks into a single traversal, and compute `cxr->steps` once per walk.
- **Internal**:
  - Reorganized `doc/` (31 files, −3094 lines): deleted outdated documents, merged duplicates, archived route-2 history; added a full IR auto-route mechanism walkthrough.
  - Removed the EXPAND_DEBUG instrumentation layer and route-2 dead code; cleaned plugin-reported diagnostics and unused imports.

## 2.1.10
Bug-fix release hardening the tokenizer against whole-workspace `initialize` failures, plus a new top environment.

### What's new in 2.1.10
- **Bug fixes**:
  - Files with content after `#!eof` (e.g. Chez's own `examples/template.ss`, which has a shell script after `#!eof`) no longer fail the whole workspace initialize: the tokenizer now stops reading at `#!eof` like the Chez reader does, and `tokenizer-error0` is no longer re-wrapped once per parsed top-level form (which produced multi-MB nested error conditions).
  - Files whose first datum is not parenthesized (a string literal, symbol, quote, `#t`, character, ...) no longer fail initialize. `consume-sps-auxiliary` previously scanned through such files to EOF and started parsing on the file's last character; it now stops at any datum start (seen in production on Chez mats build artifacts like `testfile-cp.ss`, a bare 21-byte string literal).
- **New**:
  - Fluent Scheme (Ansys embedded Petite Chez) top environment.
- **Internal**:
  - Migrated remaining `ufo-match` match-process rules to `match-index-node`.
  - Fixed an intermittent multi-threaded failure under load ("queue is empty", lost requests, shutdown hang; cf. cisco/ChezScheme#1055): the request queue's empty-wait loop was not tail-recursive, so recursive frames each dequeued again after the inner frame returned. Diagnosed by Matthew Flatt.

## 2.1.9
Performance release migrating AST dispatch across the analyzer to `match-index-node`/`ufo-match-steer`.

### What's new in 2.1.9
- **Performance**:
  - Migrated identifier rules, type-substitution rules, and the abstract interpreter to compiled `match-index-node` pattern dispatch. Analysis is 32–51% faster across benchmarks: `init-workspace` without type inference 42.4s → 23.2s, with type inference 64.5s → 34.1s; per-document type interpretation and hover similarly improved.
  - The analyzer codebase shrank by ~1,100 lines (about 5%) as handwritten `car`/`cdr` destructuring was replaced by patterns, also reducing GC pressure (init-workspace GC time 10.7s → 1.9s with type inference).
- **Workspace cache**:
  - Diagnostics are persisted in the workspace cache and republished immediately after a cache load.
  - Static file watchers are registered and open files are protected from external modification overwrites.
  - Fixed `didOpen` not synchronizing document text.
- **Dependencies**:
  - `ufo-match-steer` is now consumed from the online Akku archive (1.1.7) instead of a local directory override.
- **Internal**:
  - Cleaned up unused imports and dead code; `_`-prefixed parameters are exempt from unused-variable diagnostics.
  - `let*`/`letrec*` no longer incorrectly report duplicate identifiers.

## 2.1.8
Bug-fix release correcting completion item insertion for Helix and fixing the Debian Docker build.

### What's new in 2.1.8
- **Completion**:
  - Fixed truncated insertion in Helix (and other `textEdit`-capable clients). Completion items now include a proper `textEdit` that replaces the full prefix range, plus a correct suffix-only `insertText` for clients that do not support `textEdit`.
- **Build / Docker**:
  - Removed the non-existent `libuuid-dev` package from `Dockerfile`; Debian provides uuid development files via `uuid-dev`.
  - Updated the default `VERSION` build-arg in `Dockerfile` and `Dockerfile.musl` to 2.1.8.
- **Tests**:
  - Updated stale pattern-expander and record-type test expectations after recent `let.sls` and `trivial.sls` changes.

## 2.1.7
Bug-fix release improving log replay robustness, custom file-filter support, identifier analysis for script-level `define-record-type`, and various internal fixes.

### What's new in 2.1.7
- **Log replay**:
  - `bin/log-debug.sps` and `bin/parallel-log-debug.sps` now support multi-line JSON messages in production logs by buffering body lines until the next `read-message`/`send-message` marker.

- **Workspace / file-filter**:
  - New `file-filter` API supports presets (`'akku`, `'txt`, `'scheme`), custom extension lists, and predicate procedures. CLI split into `--package-manager/-p` (preset) and `--file-filter/-f` (extension list).
  - `.sld` is included in the standard Scheme extension set.

- **Identifier analysis**:
  - Fixed a crash when a `define-record-type` with single-argument immutable fields (e.g. `(immutable expression)`) appears at the top level of a script file. The rule now correctly falls back to the document's ordered reference list when the parent index-node is `()`.
  - `dereference-index-node` is inlined and repeated dereferences are avoided for better performance.

- **Type inference**:
  - Trivial type rule for `include`/`resolve` libraries now resolves pointer references to real definitions.

- **Internal**:
  - Replaced custom I/O helpers with Chez built-ins.
  - Multi-thread server initialization now uses Chez's built-in `threaded?` check.
  - `ufo-match` wildcard pattern uses `:_` instead of `_` to comply with R6RS restrictions on syntax-rules auxiliary literals.


## 2.1.6
Bug-fix release completing shared/cyclic literal handling in binding forms and enabling workspace cache saves from compiled binaries.

### What's new in 2.1.6
- **Identifier analysis**:
  - All remaining binding-form rules (`let`, `let*`, `letrec`, `let-values`, `do`, `fluid-let`, `let-syntax`, `letrec-syntax`, `with-syntax`, `syntax-case`, `syntax-rules`, `define-syntax`, `define-record-type`, `s7/lambda*`, `s7/define*`) now dereference shared index-nodes before accessing children, preventing crashes or infinite loops on cyclic parameter/binding lists.
  - New regression test `tests/analysis/identifier/rules/test-shared-reference-binding-forms.sps` covers these edge cases.
- **Build**:
  - Release and development builds now use `compile-chez-program --full-chez`, so the compiled `./run` binary retains the `$write-fasl-bytevectors` primitive and can save the workspace FASL cache.
  - `Dockerfile`, `Dockerfile.musl`, and CI workflows updated to install the static libraries (`libuuid`, `libncurses`, `libtinfo`) required for linking against `full-chez.a`.

## 2.1.5
Bug-fix release fixing infinite recursion and memory growth caused by cyclic/shared Scheme literals.

### What's new in 2.1.5
- **AST**:
  - `init-index-node` now detects cyclic and shared reader graph notation (`#n=` / `#n#`) via an internal `compound->node` hashtable.
  - Reference occurrences become leaf index-nodes with a new `shared-reference` field pointing to the defining node, keeping the AST acyclic.
- **Bug fixes**:
  - Fixes the memory leak/hang when analyzing files like swish `src/swish/db.ss`, which contains `#0=(101 . #0#)`.
- **Type inference**:
  - Reference nodes generate a type constraint equating their type with the referenced definition node.

## 2.1.4
Feature and bug-fix release improving rest/dotted parameter handling and type inference.

### What's new in 2.1.4
- **Type inference**:
  - Rest/dotted parameters in `define`, `lambda`, and `case-lambda` now produce function signatures containing `(inner:list? something? ...)`.
- **Identifier analysis**:
  - Rest/dotted parameter bindings in `define`, `case-lambda`, and `do` loop variables now point to the correct per-symbol index-node.
- **AST**:
  - Dotted-pair structure is now preserved in the index-node tree via synthetic annotations, preventing dot-position symbols from being dropped.

## 2.1.3

Feature release adding a Chez FASL workspace cache with incremental refresh.

### What's new in 2.1.3
- **Workspace cache**:
  - New `--cache-path <dir>` CLI option persists the analyzed workspace state to a Chez FASL file (`<cache-path>/workspace.fasl`).
  - On restart, unchanged files skip the expensive `init-references` phase; changed/added/deleted files are refreshed incrementally.
  - Cache manifest includes langserver version, Chez version, machine type, and record-layout fingerprint; any mismatch falls back to a cold start.
  - Non-serializable procedure fields (`index-node-expansion-generator`, `identifier-reference-syntax-expander`) are cleared before save and regenerated on demand.
  - Typical speedups: ~20x on small fixtures, ~30–50x on larger projects.
- **Docs**: Updated `README.md`, `AGENTS.md`, `doc/analysis/workspace.md`, and `doc/build-and-startup.md` with cache usage and implementation details.

## 2.1.2
Bug-fix release restoring bracket-mismatch diagnostics in the fault-tolerant tokenizer.

### What's new in 2.1.2
- **Tokenizer**:
  - Restore clear diagnostics for unmatched parentheses and brackets (e.g. `unclosed parenthesis`, `unexpected close bracket`) during fault-tolerant parsing, while keeping the R7RS/S7 compatibility fixes from 2.1.1.

## 2.1.1
Bug-fix release with R7RS/S7 tokenizer compatibility, identifier analysis fixes, and improved diagnostics.

### What's new in 2.1.1
- **Bug fixes**:
  - Fix `typed-lambda` / `lambda` dotted formals crash when encountering typed pair parameters like `(ht hash-table?)`.
  - Fix `identifier-compare?` to guard `symbol->string` with `symbol?` checks.
  - Fix `rename` / `alias` import unused-import false positives.
  - Skip reference initialization for files with empty `index-node-list`.
- **Tokenizer**:
  - R7RS compatibility: `#u8(...)` → `#vu8(...)`, `#\null` → `#\nul`, `#\escape` → `#\esc`, `#;` datum comments.
  - S7 compatibility: `#<eof>`, `#<undefined>`, `#<fails:...>`, `#<predicate?>`, `#_id`, `#"..."` raw strings.
- **Diagnostics**: Analysis errors now use `display-condition` for clearer compound-condition output.
- **Docs**: Added `doc/top-environment.md` documenting the `top-environment` mechanism.

## 2.1.0
Major release with expanded diagnostics, macro auto-resolution, performance optimizations, and Docker CI upgraded to Chez 10.4.1.

### What's new in 2.1.0
- **LSP protocol**: `workspace/symbol` search is now supported.
- **Diagnostics**:
  - Diagnostics now include standard LSP `source` and `code` fields.
  - **Duplicate identifier detection** in binding forms (`lambda`, `case-lambda`, `let`, `letrec`, `let-values`, `do`, `define`, `with-syntax`).
  - **Unused import detection** for `only`, `except`, `rename`, and `alias` modifiers.
  - Tokenizer syntax errors are now surfaced as document diagnostics.
  - Silent type-inference and type-rule failures are diagnosed.
  - Empty diagnostic arrays are sent to clear stale client-side errors.
- **Macro auto-resolution**: extended from `syntax-rules` to `syntax-case`, `let-syntax`, and `letrec-syntax`. Multi-layer macro cascade reference propagation is fixed.
- **Type inference**: `define-record-type` now infers record types; `car`/`cdr` family macros (`caar`, `cadr`, `caddr`, `cadddr`, `caaar`, `cadar`, etc.) have dedicated type rules.
- **Performance**: OPT-1~5 optimizations (expander-doc caching, hashtable reverse maps, tail-recursive accumulators, incremental all-pairs maintenance); MEM-1/3/6 memory optimizations for auto macro expansion; dedupe and reference hot-paths switched to `eq?` hashtables; matrix operations rewritten with `cons`+`reverse`.
- **Robustness**: hardened LSP message parsing against EOF, invalid `Content-Length`, and malformed JSON; `shutdown`/`exit` lifecycle fully compliant with the LSP spec; `didChange` auto-cancellation removed to comply with the spec; request-queue concurrency hardened with cancel barriers and log-mutex.
- **Infrastructure**: Docker build chain upgraded from Chez 9.6.4 to 10.4.1; `chez-exe` switched to the `ufo5260987423/chez-exe` fork for 10.x compatibility; test suite refactored to use AST search instead of hard-coded positions.

## 2.0.3
Fixed pretty-print bugs that were mixed with standard I/O.

## 2.0.2
Publish diagnoses, though now only can figure out "fail to find library".

## 2.0.1
Fix many bugs.

## 2.0.0
Fix many bugs and switch between different top environments.

## 1.2.9
Now, enjoy type inference!

## 1.2.8
Now hover and auto completion is ready for use. I also have done many things about parsing fault tolerance.

## 1.2.7
Fix bugs on uri parsing, do you know LSP request uri may wrongly process escape characters?

## 1.2.6
Fault tolerant parser.

## 1.2.5
Fix: Some protocol api bugs. And now it's basically smooth with Magic Scheme and Vscode.

## 1.2.4
Fix: hover api. It failed when processing meta.

## 1.2.3
Why completion api doesn't work well? I don't know and just fix.

## 1.2.2
I just fixed some bugs processing my own other projects.

## 1.2.1
I just fixed some bugs processing SS/SCM codes.

## 1.2.0
Re-construct the identifier catching mechanism with abstract interpreter.

## 1.1.1
Scheme-langserver now releases type information used in corresponding libraries! Its soundness is still not guaranteed!

## 1.1.0
Type inference has been embedded into autocompletion! And it uses a homemade DSL.

## 1.0.13
Fix bug: sometimes can't shutdown server. Optimization: re-construct document-sync mechanism.

## 1.0.12
Add ss/scm-import-rnrs option.

## 1.0.11
Gradual Typing system, all basic rules have been passed.

## 1.0.10
Fix bugs in 1.0.9.

## 1.0.9
Abandoned: add parallel and synchronize mechanism.

## 1.0.8
Build index as document synchronizing instead of workspace initializing.

## 1.0.7
Catch syntax-* identifier bindings.

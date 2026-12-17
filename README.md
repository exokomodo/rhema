# Rhema

**A lean, composable Common Lisp symbolic reasoning, transactional store, and persistent REPL library.**

Rhema (Greek ῥῆμα — the spoken, performative word) embeds LLMs and symbolic workflows inside Common Lisp with **zero Quicklisp runtime dependencies** — pure ASDF on SBCL (only `:uiop` and SBCL's built-in `sb-bsd-sockets`).

## Why Common Lisp?

- **Homoiconicity** — code is data. The gap between what a model thinks and
  what it writes is minimal.
- **Uniform s-expression syntax** — a trivial grammar means fewer generation
  errors and simpler parsing.
- **Token efficiency** — more semantic content per token than most languages.
- **Frozen spec** — Common Lisp was standardized in 1994 and hasn't changed.
  Every model's training data is consistent.

## Architecture & ASDF Systems

`rhema.asd` defines five composable systems:

| System | Depends On | Purpose |
|--------|------------|---------|
| `:rhema` | `:uiop` (+ `sb-bsd-sockets`) | Stratified Datalog engine, undo-log/snapshot rollback transactions, Unix & loopback TCP socket REPL server, zero-dep JSON parser/emitter, stdio JSON-RPC 2.0 MCP server |
| `:rhema/dron` | `:rhema` | Summa S-expression DRON text parser/formatter (`nil`, `#t`, `#f`, ints/hex, floats, escaped strings, `#x"..."` bytes, `:kw`, symbols, `@ref`, `^tag`/`#tag`, `(...)`, `{...}`) and `.dron` store serialization (`store->dron`, `dron->store`, `save-store-dron`, `load-store-dron`) |
| `:rhema/obsidian` | `:rhema` | Bidirectional Obsidian Markdown vault exporter (`_index.md` MOC, YAML frontmatter, `[[wikilinks]]`, tags) and recursive vault importer (`import-obsidian-vault`, `import-vault`) |
| `:rhema/clython` | `:rhema` | Dynamic bridge to [`exokomodo/clython`](https://github.com/exokomodo/clython) via `(asdf:find-system :clython nil)` with graceful diagnostics when absent |
| `:rhema/tests` | `:rhema`, `:rhema/dron`, `:rhema/obsidian`, `:rhema/clython` | Unit & integration test suite (`asdf:test-system :rhema`) |

## Quick Start

Requires SBCL (no Quicklisp needed):

```bash
# Run the full test suite
make test

# Force-compile all ASDF systems, run tests, and smoke-test stdio MCP
make check

# Start the stdio JSON-RPC 2.0 MCP server
make mcp
```

### Stratified Datalog & Provenance (`src/datalog.lisp`)

```lisp
(require :asdf)
(asdf:load-system :rhema)

(let ((s (rhema:make-store)))
  (rhema:assert-fact s :edge "a" "b")
  (rhema:assert-fact s :edge "b" "c")
  (rhema:assert-fact s :node "a")
  (rhema:assert-fact s :node "lonely")
  (rhema:add-rule s '(path ?x ?y) '((edge ?x ?y)) :name :base-path)
  (rhema:add-rule s '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)) :name :rec-path)
  (rhema:add-rule s '(isolated ?x) '((node ?x) (not (edge ?x ?_)) (not (edge ?_ ?x))))
  (rhema:query s '(path "a" ?target))
  ;; => ((:PATH "a" "b") (:PATH "a" "c"))
  (rhema:explain s :path "a" "c"))
```

### Rollback Transactions & Snapshots (`src/rollback.lisp`)

```lisp
(rhema:with-transaction (s :name "speculative-step")
  (rhema:assert-fact s :edge "c" "d")
  ;; Roll back explicitly or automatically on signalled error
  (rhema:rollback-transaction s))

(let ((snap (rhema:make-snapshot s)))
  (rhema:assert-fact s :edge "x" "y")
  (rhema:restore-snapshot s snap))
```

### Socket Server (`src/server.lisp` & `library/server.lisp`)

Supports Unix domain sockets (`/tmp/rhema.sock`) and optional loopback TCP (`127.0.0.1`) preserving the `===RHEMA-BEGIN===` / `===RHEMA-END===` framing protocol:

```lisp
(let ((srv (rhema:start-server :socket-path "/tmp/rhema.sock" :tcp-port 0)))
  (rhema:eval-via-tcp "127.0.0.1" (rhema:server-tcp-port srv) "(+ 20 22)")
  (rhema:stop-server :server srv))
```

The legacy `library/server.lisp` (`:rhema-server` package) acts as a backwards-compatible shim to `:rhema` so `scripts/init.lisp.template` and `scripts/sbcl-repl.sh` continue working unchanged.

### MCP Stdio Server (`src/mcp.lisp`)

`make mcp` exposes JSON-RPC 2.0 (`initialize`, `notifications/initialized`, `tools/list`, `tools/call`) with zero external JSON libraries:

- `rhema_assert` / `rhema_retract`
- `rhema_add_rule`
- `rhema_query`
- `rhema_explain`
- `rhema_transaction` (`begin`, `commit`, `rollback`, `status`, `journal`)
- `rhema_export_obsidian` / `rhema_import_obsidian`
- `rhema_save_dron` / `rhema_load_dron`

### DRON Persistence & Codec (`:rhema/dron`)

```lisp
(asdf:load-system :rhema/dron)
(rhema.dron:dron-parse "^Entity {:id @hero :hp 100 :tags (:fast :brave) :raw #x\"deadbeef\"}")
(rhema.dron:save-store-dron s #p"/tmp/knowledge.dron")
(let ((restored (rhema.dron:load-store-dron #p"/tmp/knowledge.dron")))
  (rhema:query restored '(path "a" ?target)))
```

### Obsidian Vault Export & Import (`:rhema/obsidian`)

```lisp
(asdf:load-system :rhema/obsidian)
(rhema.obsidian:export-obsidian-vault s #p"/tmp/my-vault/" :vault-name "Knowledge Graph")
;; Recursively imports .md notes (skipping hidden dirs & _index.md), YAML frontmatter tags/props, and [[wikilinks]]
;; Asserts normalized (:note slug title), (:note-tag slug tag), (:links-to src target), (:note-prop slug key val)
(let ((vault-store (rhema.obsidian:import-obsidian-vault #p"/tmp/my-vault/")))
  (rhema:query vault-store '(links-to ?src ?dst)))
```

### Clython Bridge (`:rhema/clython`)

```lisp
(asdf:load-system :rhema/clython)
(rhema.clython:ensure-clython :store s)
;; If :clython (and :cl-ppcre) are on CL_SOURCE_REGISTRY:
;; (rhema.clython:eval-python "import rhema\nrhema.assert_fact('edge', 'p', 'q')" :store s)
```

## Background

The conceptual framework comes from de la Torre (2025):

> **"From Tool Calling to Symbolic Thinking: LLMs in a Persistent Lisp
> Metaprogramming Loop"**
> — arXiv [2506.10021v1](https://arxiv.org/abs/2506.10021v1)

### The Church/Turing angle

Alonzo Church (a Presbyterian) gave us lambda calculus — the foundation of
functional programming. Turing gave us mutable state — the foundation of
imperative programming. One might argue that functional languages are,
therefore, the Lord's language. We leave the theological implications as an
exercise for the reader.

## License

[MIT No Attribution (MIT-0)](LICENSE)

## Contributors

- [James](https://github.com/jamesaorson)
- [diatrix (Nathan)](https://github.com/diatrix)
- [SonicCyclops](https://github.com/soniccyclops)
- [ExoKomodo](https://github.com/exokomodo-bot)

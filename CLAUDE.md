# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

A persistent, serverless vector database in Common Lisp, factored out of [chatbot](https://github.com/jrm-code-project/chatbot). SBCL only (`sb-thread`, `sb-sys`, `sb-ext`), except that the `#+djos` branches let it run on DJOS, which has part of those packages: there the row kernels and writes to files are DJOS's own. See `README.md` for the user-facing API.

## Commands

Quicklisp is expected in `~/quicklisp/`. There is no separate build or lint step.

Run all tests (exits 0 or 1):

```
sbcl --no-userinit --non-interactive --load run-tests.lisp
```

Run a single test, from the repository root in Bash (test names are the `fiveam:test` forms in `tests/tests.lisp`):

```
sbcl --no-userinit --non-interactive \
  --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
  --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
  --eval '(ql:quickload "vector-db/tests" :silent t)' \
  --eval "(uiop:quit (if (fiveam:run! 'vector-db::test-import-vector-store) 0 1))"
```

A passing run prints several `[VECTOR-DB] Vector store request failed` messages; they come from tests of error handling.

## Architecture

Everything, tests included, is in the package `VECTOR-DB`. New files must be added to `vector-db.asd` with their dependencies, and new public symbols to `src/package.lisp`.

**Protocol (`src/vector-store.lisp`).** `define-store-operation` defines each `store-*` generic function together with an `:around` method on `vector-store` that turns any error into a logged warning and the values `NIL` and `:error`. So methods signal freely (`signal-vector-store-error`), while callers never see a condition and must check the second value. `src/import.lisp` works purely through this protocol, so that it can copy between any two stores, and uses `call-store-or-fail` to turn `:error` back into a condition. Subclasses exist outside this repository (chatbot's ChromaDB client), so changing a generic function's signature or result shape breaks them.

**File store (`src/lisp-vector-store.lisp`).** The comment at its top describes the file format. The invariants that span its functions:

- `records.log` is append-only, and the Nth `:add` entry owns row N of `vectors.f32`. Deleting only appends `:delete` and leaves a `NIL` in the in-memory `rows`; rows are never reused or compacted.
- Commit order is vectors, then log entries, then the header with the new committed length. The header is what makes a write visible, so it must stay last. Anything past the committed length is garbage from a dead writer and gets overwritten.
- Memory is a cache of the log. `refresh-collection!` replays what others have committed. `commit-to-collection!` replays its own entries from the octets it wrote, not from the caller's objects, so the image is what any other process would read. Both go through `apply-log-entries!`.
- Protocol methods do their work inside `call-with-store-read` (the store's mutex) or `call-with-store-write` (the mutex plus the cross-process `store.lock`). The mutex is not recursive, so code inside must call the internal functions, not `store-*`. `store-add` computes embeddings before taking the lock, because they may be slow and a lock older than `*vector-store-stale-lock-age*` is taken to be abandoned.
- Strings in the image, and so in results, are base strings when they are all ASCII, to take one octet per character instead of four. Do not declare them `(simple-array character (*))`.
- Embeddings stay on disk. `map-record-rows` scans them through a reused buffer and requires its records in row order.
- The header says `chatbot-vectors-1` on purpose: existing stores must stay readable.

**JSON conventions (`src/json-values.lisp`, `src/vector-filter.lisp`).** Input metadata and filters are alists or hash tables with string keys or CL-JSON-style keywords (`:entry--number` is `"entry_number"`, `:entry-number` is `"entryNumber"`). Stored metadata always has string keys and scalar values, with JSON false as `:false` and nulls dropped. Returned metadata has keyword keys again, and false becomes `*metadata-false-value*` (`NIL` by default; the importer binds it to `:false` so that false survives a copy). Filters are compiled once into predicate closures.

## Code conventions

- `LET` is the one from `named-let`: loops are written `(let next ((x ...)) ... (next ...))`. Use `cl:let` where the plain form is wanted, as the distance kernels do.
- The style is functional: `mapcar`, `fold-left`, and Alexandria's `curry`, `rcurry` and `compose`, rather than `loop`. Functions with side effects on a store or its image end in `!`.
- Functions, macros, classes and variables all have docstrings.

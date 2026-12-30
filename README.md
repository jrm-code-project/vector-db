# vector-db

A persistent vector database in Common Lisp. It needs no server: a store is a directory of files, which any number of
threads and processes can use at once. A query compares every vector, so its result is exact. It was factored out of
[chatbot](https://github.com/jrm-code-project/chatbot). It requires SBCL, or DJOS.

```commonlisp
(asdf:load-system "vector-db")
(use-package "VECTOR-DB")

(defvar *store* (make-lisp-vector-store "~/vectors/"))
(ensure-collection *store* "Diary")
(store-add *store* "Diary" '("a" "b")
           :embeddings '((0.0 1.0) (1.0 0.0))
           :documents '("A rainy day" "A walk")
           :metadatas '(((:year . 2025)) ((:year . 2026))))
(store-query *store* "Diary" '((0.9 0.1)) :n-results 1 :where '((:year . (("$gte" . 2026)))))
```

- **Records** are an id, an embedding, a document and flat metadata. A collection may be named by its name or its id.
- **Distance** is squared Euclidean, or what `:metadata '(("hnsw:space" . "cosine"))` (or `"ip"`) says when the collection is created.
- **Filters**: `:where` and `:where-document` use ChromaDB's operators (`$gt`, `$in`, `$or`, `$contains`, ...).
- **Results** have the shape of a ChromaDB response decoded by CL-JSON.
- **Failures** do not signal. The operation logs a warning and returns `NIL` and `:error`.
- **Other stores**: subclass `vector-store` and write methods for the `store-*` generic functions.
  `(import-vector-store! source target)` copies one store into another.

| Variable | Purpose |
| --- | --- |
| `*embedding-function*` | Embeds a document that `store-add` gets without an embedding. `NIL`, the default, makes that an error. |
| `*log-function*` | Gets a message and an alist of details for each warning. By default they go to `*error-output*`. |

`src/lisp-vector-store.lisp` describes the file format. Its header still says `chatbot-vectors-1`, so existing stores stay readable.

Tests: `sbcl --no-userinit --non-interactive --load run-tests.lisp`, or `(asdf:test-system "vector-db")`.

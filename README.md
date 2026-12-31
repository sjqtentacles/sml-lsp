# sml-lsp

> A pure Standard ML language server (LSP over JSON-RPC) for Standard ML.

[![CI](https://github.com/sjqtentacles/sml-lsp/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-lsp/actions)

A **Language Server Protocol** server for Standard ML, speaking JSON-RPC over
stdio. The protocol logic is a **pure** function from an incoming JSON-RPC
message to the serialized outgoing messages, so it is fully deterministic and
testable with recorded transcripts; the only impure part is a thin
`Content-Length`-framed stdio loop (`serve`). Byte-identical under
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

It vendors [`sml-mlast`](https://github.com/sjqtentacles/sml-mlast) (parser /
diagnostics), [`sml-fmt`](https://github.com/sjqtentacles/sml-fmt) (formatting),
and [`sml-json`](https://github.com/sjqtentacles/sml-json) (JSON-RPC encoding).

## Capabilities

| LSP request                    | Behaviour |
| ------------------------------ | --------- |
| `initialize` / `shutdown`      | lifecycle handshake, advertises capabilities; under `serve`, requests before `initialize` get `-32002`; requests after `shutdown` get `-32600` |
| `exit`                         | ends `serve`; nothing is answered afterwards |
| `textDocument/didOpen`/`didChange` | stores the document, publishes diagnostics |
| `textDocument/publishDiagnostics`  | the parse error from `sml-mlast` (severity 1), at the token or literal at fault |
| `textDocument/documentSymbol`  | top-level `val`/`fun`/`type`/`structure`/… symbols |
| `textDocument/hover`           | kind + name of the declaration the identifier refers to |
| `textDocument/definition`      | jumps to the declaration in scope at that point; `null` when the file does not settle it (see below) |
| `textDocument/formatting`      | a whole-document edit produced by `sml-fmt`; a document with comments is refused (`-32803`); the vendored `sml-fmt` keeps comments now, but the server does not rely on that yet |

## API

```sml
type state
val initial   : state          (* accepts requests at once *)
val uninitialized : state      (* waits for `initialize`; `serve` starts here *)
val handleMsg : state -> string -> state * string list  (* pure core *)
val run       : state -> string list -> string list     (* fold a transcript *)
val serve     : unit -> unit                             (* impure stdio loop *)
val serveStatus : unit -> OS.Process.status              (* same, with exit status *)
```

## Install (smlpkg)

```sh
smlpkg add github.com/sjqtentacles/sml-lsp
```

or add it to your package's `sml.pkg`:

```
require {
  github.com/sjqtentacles/sml-lsp
}
```

## Build & test

```sh
make test        # MLton: build + run the JSON-RPC transcript suite
make test-poly   # Poly/ML: run the same suite
make all-tests   # both compilers
make example     # run a sample transcript through the server core
```

Both compilers report `143 passed, 0 failed` with byte-identical output. The
suite pins golden JSON-RPC responses for the lifecycle, diagnostics,
documentSymbol, hover, go-to-definition, formatting, and error handling.

Definition and hover follow the SML'97 scope rules (`LspScope`, `src/scope.sml`):
shadowing, `let`/`local`, patterns, `and`/`rec`, separate name spaces for values,
types and modules, `S.x` into structures, signatures and functors of the same
file, and `open`. The answer is `null`, not a guess, for Basis names and names
from other files, for a name that an `open` of a structure declared elsewhere
may have replaced, and for a capitalised pattern variable that may be a
constructor from another file. While the document does not parse, or uses a form
outside the `sml-mlast` subset, both fall back to the first declaration of that
name.

Columns are UTF-16 code units, the LSP default. Malformed messages are answered
with `-32700` or `-32600`, and missing or malformed parameters with `-32602`.

JSON-RPC integer ids and positions are carried through the vendored `sml-json`
AST as arbitrary-precision `IntInf.int`, so an id past 2^31 (e.g. a millisecond
epoch stamp) round-trips losslessly and byte-identically under both MLton
(fixed-width default `int`) and Poly/ML (63-bit `int`) instead of overflowing
MLton's `int` at parse time.

## Example

`make example` drives the pure core over a recorded transcript:

```
=== JSON-RPC transcript (responses) ===
{"jsonrpc":"2.0","id":1,"result":{"capabilities":{"textDocumentSync":1,"documentSymbolProvider":true,"hoverProvider":true,"definitionProvider":true,"documentFormattingProvider":true},"serverInfo":{"name":"sml-lsp","version":"0.1.0"}}}
{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"file:///demo.sml","diagnostics":[]}}
{"jsonrpc":"2.0","id":2,"result":[{"name":"answer","kind":13,"location":{"uri":"file:///demo.sml","range":{"start":{"line":0,"character":4},"end":{"line":0,"character":10}}}},{"name":"inc","kind":12,"location":{"uri":"file:///demo.sml","range":{"start":{"line":1,"character":4},"end":{"line":1,"character":7}}}}]}
{"jsonrpc":"2.0","id":3,"result":{"contents":{"kind":"plaintext","value":"fun inc"}}}
{"jsonrpc":"2.0","id":4,"result":null}

=== diagnostics on a broken document ===
{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"file:///demo.sml","diagnostics":[{"range":{"start":{"line":0,"character":9},"end":{"line":0,"character":9}},"severity":1,"source":"sml-mlast","message":"expected expression, got <eof>"}]}}
```

## Layout

Layout B (vendoring): own sources live in `src/`; the
[`sml-mlast`](https://github.com/sjqtentacles/sml-mlast),
[`sml-fmt`](https://github.com/sjqtentacles/sml-fmt),
[`sml-json`](https://github.com/sjqtentacles/sml-json), and transitive
`sml-parsec` trees are vendored under `lib/github.com/sjqtentacles/` and loaded
first. `documentSymbol` comes from a lightweight source scan, which also works
while a document does not parse; hover and definition use the positioned AST.

## License

MIT — see [LICENSE](LICENSE).

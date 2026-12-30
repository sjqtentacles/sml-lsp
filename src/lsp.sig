(* lsp.sig

   A Language Server Protocol server for Standard ML over JSON-RPC. The pure
   request/response handlers (`handleMsg`, `run`) are driven by recorded
   JSON-RPC transcripts and are fully deterministic; `serve` is the only impure
   shell (the Content-Length framed stdio loop), kept thin.

   Capabilities: diagnostics (parse errors via sml-mlast), documentSymbol,
   hover, go-to-definition, and document formatting (delegated to sml-fmt).
   Definition is null for a name the document does not resolve (see scope.sig);
   in a document that does not parse it is the first declaration of that name.

   Lifecycle: from `uninitialized` (where `serve` starts), requests before
   `initialize` get error -32002. In every session, requests after `shutdown`
   get -32600 and nothing is answered after `exit`. Notifications other than
   `exit` are dropped in those phases. *)

signature LSP =
sig
  type state

  (* No open documents. `initial` accepts any request at once; `uninitialized`
     waits for the `initialize` request first, as LSP requires of a server. *)
  val initial : state
  val uninitialized : state

  (* Process one JSON-RPC message (request or notification) given as text;
     return the updated state and the serialized output messages (responses
     and/or notifications), in order. Unparseable text is answered with error
     -32700, a message with neither a method nor a result/error with -32600,
     and a request with missing or malformed parameters with -32602. Pure. *)
  val handleMsg : state -> string -> state * string list

  (* Fold handleMsg over a transcript, returning all outputs in order. The
     testable pure core. *)
  val run : state -> string list -> string list

  (* Impure stdio shell: read Content-Length framed JSON-RPC from stdin, write
     framed responses to stdout, until `exit` or end of input. *)
  val serve : unit -> unit

  (* `serve`, returning the process status LSP asks for: success only when
     `shutdown` was received first. *)
  val serveStatus : unit -> OS.Process.status
end

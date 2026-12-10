(** JSON-RPC 2.0 with LSP [Content-Length] framing. *)

type message =
  | Request of { id : Yojson.Safe.t; method_ : string; params : Yojson.Safe.t }
  | Notification of { method_ : string; params : Yojson.Safe.t }
  | Response of {
      id : Yojson.Safe.t;
      result : Yojson.Safe.t option;
      error : Yojson.Safe.t option;
    }
  | Invalid of string

val read_message : in_channel -> message option
(** Read one framed message. [None] at EOF. Never raises. *)

val write_message : out_channel -> Yojson.Safe.t -> unit
(** Write one framed JSON object to [out] and flush. *)

val respond_ok : out_channel -> id:Yojson.Safe.t -> Yojson.Safe.t -> unit
val respond_null : out_channel -> id:Yojson.Safe.t -> unit

val respond_error :
  out_channel -> id:Yojson.Safe.t -> code:int -> message:string -> unit

val notify : out_channel -> method_:string -> Yojson.Safe.t -> unit

(** Typed contract calls.

    A call carries its target, its function name and selector, a deferred
    argument encoder, and a return decoder. The mutability index records the
    Solidity state mutability. [Wei_eio.Provider.read] only accepts `` `View ``
    and `` `Pure `` calls, and the write functions only accept `` `Nonpayable ``
    and `` `Payable `` calls, so a state-changing call cannot be read and a view
    call cannot be sent as a transaction.

    The encoder is deferred because generated functions are curried: a binding
    applies its arguments and the encoder runs when the provider is ready to
    send the call. An encoding failure, such as an out-of-range small integer,
    is reported as {!Wei.Error.Encode}. *)

type ('mutability, 'a) t
(** A typed call. ['mutability] is one of [ `View ], [ `Pure ], [ `Nonpayable ],
    or [ `Payable ], and ['a] is the decoded return type. *)

val make :
  target:Address.t ->
  name:string ->
  selector:string ->
  encode:(unit -> (string, Abi.error) result) ->
  decode:(string -> ('a, Abi.error) result) ->
  ('mutability, 'a) t
(** [make ~target ~name ~selector ~encode ~decode] is a call.

    [name] is the Solidity function name and is used in error reports.
    [selector] is the four-byte selector as a hexadecimal string, including the
    [0x] prefix. [encode] produces the complete calldata, selector included.
    [decode] decodes the returned bytes. *)

val target : ('mutability, 'a) t -> Address.t
(** [target call] is the contract address. *)

val name : ('mutability, 'a) t -> string
(** [name call] is the Solidity function name. *)

val selector : ('mutability, 'a) t -> string
(** [selector call] is the four-byte selector as a [0x]-prefixed hex string. *)

val encode : ('mutability, 'a) t -> (string, Abi.error) result
(** [encode call] runs the deferred encoder and returns the calldata. *)

val decode : ('mutability, 'a) t -> string -> ('a, Abi.error) result
(** [decode call data] decodes the returned bytes. *)

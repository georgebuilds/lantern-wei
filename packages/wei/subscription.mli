(** Ethereum WebSocket subscriptions.

    The subscription kinds here are the ones that the Eio watchers use. The JSON
    codecs are pure, so a notification can be tested from recorded JSON without
    a socket. *)

type kind =
  | New_heads
  | Logs of Log.filter
      (** A [logs] subscription. Only the address and topic filters are sent: a
          subscription follows the chain, so block ranges and a block hash do
          not apply. *)

val name : kind -> string
(** [name kind] is the subscription name, ["newHeads"] or ["logs"]. *)

val params : kind -> Yojson.Safe.t list
(** [params kind] is the parameter list for [eth_subscribe]. *)

type event =
  | Header of Block.header
  | Log of Log.t
      (** A log notification keeps the node's [removed] flag, so a consumer can
          distinguish an orphaned log. *)

type notification = { subscription : string; event : event }
(** One [eth_subscription] notification. *)

val notification_of_json :
  kind -> Yojson.Safe.t -> (notification, string) result
(** [notification_of_json kind json] decodes an [eth_subscription] message. The
    kind selects the result decoder: a block header for {!New_heads} and a log
    for {!Logs}. *)

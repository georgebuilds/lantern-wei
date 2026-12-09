(** A small RFC 6455 WebSocket client.

    This module is private to [wei_eio]. It implements only the client side of
    the protocol: the opening handshake, masked text and binary frames,
    fragmentation, ping and pong, close with a reason, and bounded messages. The
    subscription layer in {!Wei_eio.Watch} is its only caller.

    Client masks come from `Mirage_crypto_rng`, never from [Random]. *)

type error =
  | Tls of string
  | Connection of string
  | Handshake_rejected of { status : int; reason : string }
  | Invalid_handshake of string
  | Protocol_error of string
  | Message_too_large of { limit : int }
  | Closed of string
  | Timeout

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a diagnostic that never includes a URI
    with credentials. *)

type t
(** A connected WebSocket client. *)

val validate_uri : Uri.t -> unit
(** [validate_uri uri] raises [Invalid_argument] unless [uri] is an absolute
    [ws] or [wss] URI with a host. A [wss] URI whose host is an IP literal is
    rejected, because the TLS certificate cannot be verified against an IP
    address. *)

val connect :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?https:Tls.Config.client ->
  ?headers:(string * string) list ->
  ?timeout_s:float ->
  ?max_message_bytes:int ->
  ?max_frame_bytes:int ->
  Uri.t ->
  (t, error) result
(** [connect ~sw ~net ~clock uri] opens a TCP connection, performs the TLS
    handshake for [wss], and completes the RFC 6455 opening handshake.

    - [https] overrides the system TLS configuration for [wss]. The default is
      {!Wei_eio.Transport.default_https}.
    - [headers] are added to the handshake request. Names and values must not
      contain a newline.
    - [timeout_s] bounds the whole opening sequence. The default is no timeout.
    - [max_message_bytes] bounds a reassembled message. The default is 16 MiB.
    - [max_frame_bytes] bounds one frame payload. The default is 16 MiB.

    The connection is closed when [sw] finishes. Call {!release} to close it
    sooner. *)

val send_text : t -> string -> (unit, error) result
(** [send_text connection text] sends one unfragmented text frame. *)

val send_binary : t -> string -> (unit, error) result
(** [send_binary connection bytes] sends one unfragmented binary frame. *)

type message =
  | Text of string
  | Binary of string
  | Ping of string
  | Pong of string
  | Close of { code : int option; reason : string }
      (** A close frame from the peer. The code is [None] for an empty close
          payload. *)

val recv : t -> (message, error) result
(** [recv connection] reads the next complete message. Fragmented data frames
    are reassembled. A ping is answered with a pong before it is returned. A
    close frame marks the connection closed.

    An oversized frame or message returns {!Message_too_large} before the
    payload is allocated. A protocol violation returns {!Protocol_error}. *)

val close : t -> ?code:int -> ?reason:string -> unit -> (unit, error) result
(** [close connection ?code ?reason ()] sends a close frame. The code defaults
    to [1000] and the reason to the empty string. Sending a second close frame
    is a no-op. This does not wait for the peer's close; call {!recv} for that.
*)

val release : t -> unit
(** [release connection] closes the underlying flow. It is idempotent and does
    not send a close frame. *)

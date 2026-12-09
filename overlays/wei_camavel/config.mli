(** Startup configuration for the Camavel overlay.

    The decoder reads the [WEI_*] variables through {!Camavel.Config.Source}, so
    it composes with an application's own configuration and reports every
    problem as {!Camavel.Config.Boot_error.issue}. RPC URLs are wrapped in
    {!Camavel_http.Secret.t} and never appear in the printer.

    {b Raw private keys are not supported.} A keystore path and a password file
    are the only signer configuration the overlay accepts. *)

(** {1 Types} *)

type signer = {
  keystore_path : string;  (** The keystore v3 JSON file. *)
  password_file : string;  (** The file that holds the keystore password. *)
}
(** A signer configured through files, never through an environment key. *)

type t
(** Parsed overlay configuration. *)

type error = Camavel.Config.Boot_error.t
(** Every decoding problem, with a variable name and a stable code. *)

(** {1 Decoding} *)

val decode :
  ?app_env:Camavel.Config.App_env.t ->
  Camavel.Config.Source.t ->
  (t, error) result
(** [decode ?app_env source] reads [WEI_RPC_URLS], [WEI_CHAIN_ID],
    [WEI_SIWE_DOMAIN], [WEI_SIGNER_KEYSTORE], and [WEI_SIGNER_PASSWORD_FILE].

    [WEI_RPC_URLS] is a required, ordered, comma-separated list of absolute
    [http] or [https] endpoints. [WEI_CHAIN_ID] is a required positive decimal
    integer. [WEI_SIWE_DOMAIN] is required when [app_env] is
    {!Camavel.Config.App_env.Production}, and it is a bare authority such as
    [app.example.com], without a scheme or path. The keystore and password file
    must be configured together.

    When [app_env] is omitted, [APP_ENV] is decoded from [source] and defaults
    to development. *)

val load :
  ?dotenv:(string * string) list ->
  ?env:(string -> string option) ->
  ?app_env:Camavel.Config.App_env.t ->
  unit ->
  (t, error) result
(** [load] is {!decode} over a process environment, with optional dotenv pairs.
    The process environment takes precedence. *)

(** {1 Accessors} *)

val rpc_urls : t -> Camavel_http.Secret.t list
(** The ordered endpoints. Their printers always print ["<REDACTED>"]. *)

val chain_id : t -> Z.t
(** The expected chain id. *)

val siwe_domain : t -> string option
(** The expected EIP-4361 domain, when configured. *)

val signer : t -> signer option
(** The optional keystore signer configuration. *)

val pp : Format.formatter -> t -> unit
(** [pp] prints the chain id, the number of endpoints, the domain, and whether a
    signer is configured. It never prints an endpoint or a password path. *)

(** {1 Connecting} *)

val transport :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  t ->
  (Wei_eio.Transport.t, string) result
(** [transport ~net ~clock config] builds an ordered HTTP fallback over
    {!rpc_urls}. Endpoint errors are labelled [rpc-1], [rpc-2], and so on,
    rather than by host or path. *)

val provider :
  t -> Wei_eio.Transport.t -> (Wei_eio.Provider.t, Wei.Error.t) result
(** [provider config transport] reads [eth_chainId] and fails when it does not
    equal {!chain_id}. The provider is checked once, at startup. *)

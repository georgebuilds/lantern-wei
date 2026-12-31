(** Sign-In with Ethereum for Camavel.

    The workflow follows EIP-4361 and {!Camavel_socialite}: a random nonce is
    stored in the Camavel session, the browser signs the canonical message, and
    verification atomically claims the nonce in server-side storage before any
    other check. A captured pre-login cookie, message, and signature cannot be
    replayed during the nonce TTL because the claim is set-if-absent.

    {!create} takes an injected {!Client.t} and a required {!nonce_claim}
    callback. The provider-backed client checks ordinary key signatures locally
    and falls back to an EIP-1271 [isValidSignature(bytes32,bytes)] call for
    contract wallets. Tests inject a deterministic client and an in-memory or
    database claim store instead of a network.

    Wallet-only registration is not implemented. A wallet must already be linked
    to a Camavel account. An authenticated principal can link a wallet through
    the same verification flow. *)

(** {1 Errors} *)

type error =
  | Invalid_body of string
  | Invalid_message of Wei.Siwe.error
  | Missing_nonce
  | Invalid_nonce_state of string
  | Expired_nonce
  | Nonce_claimed
      (** Another request already claimed this nonce, or an earlier request with
          the same captured cookie used it. *)
  | Nonce_store_error of string
      (** The required {!nonce_claim} callback failed. Verification fails closed
          and does not set a principal. *)
  | Verification of Wei_eio.Siwe.error
      (** A domain, URI, chain, nonce, time-window, or signature failure. *)
  | Unlinked_wallet of Wei.Address.t
  | Wallet_linked_elsewhere
  | Account_store_error of string

val pp_error : Format.formatter -> error -> unit
(** [pp_error formatter error] prints a human-readable description. *)

val error_to_string : error -> string
(** [error_to_string] is a human-readable diagnostic. It never includes a
    signature or a nonce. *)

(** {1 Clients} *)

module Client : sig
  type t

  val provider : Wei_eio.Provider.t -> t
  (** [provider provider] verifies EIP-1271 contract wallets with an [eth_call]
      to the message address. Ordinary key recovery is done by
      {!Wei.Siwe.verify} before this client is consulted. *)

  val of_fun :
    (address:Wei.Address.t ->
    digest:Wei.Hash.t ->
    signature:string ->
    (bool, Wei.Error.t) result) ->
    t
  (** [of_fun check] constructs a deterministic client. [signature] is the raw
      signature bytes, not hexadecimal. This is the test injection point. *)

  val verify :
    t ->
    address:Wei.Address.t ->
    digest:Wei.Hash.t ->
    signature:string ->
    (bool, Wei.Error.t) result
end

(** {1 Accounts} *)

type accounts = {
  find_principal :
    Wei.Address.t -> (Camavel_http.Session.Principal.t option, string) result;
      (** Find the account that already owns [address]. [Ok None] means the
          wallet is not linked. *)
  link_wallet :
    principal:Camavel_http.Session.Principal.t ->
    address:Wei.Address.t ->
    (unit, [ `Already_linked | `Store_error of string ]) result;
      (** Persist a new wallet link. [Already_linked] means another account owns
          the wallet. Linking the same wallet to the same principal is
          idempotent and returns [Ok ()]. *)
}
(** The application owns wallet persistence, because only it knows its account
    table and transaction boundaries. *)

(** {1 Nonce claims} *)

type nonce_claim = nonce:string -> expires_at_s:float -> (bool, string) result
(** [nonce_claim ~nonce ~expires_at_s] atomically records [nonce] in server-side
    storage if and only if no unexpired record already exists. It returns
    [Ok true] to the request that created the record, [Ok false] to every
    replay, and [Error reason] when the store is unavailable. A typical
    implementation is an in-memory table behind a mutex or a database insert
    with a unique nonce key and [ON CONFLICT DO NOTHING]. [expires_at_s] is the
    nonce creation time plus [nonce_ttl_s], so the store can prune old rows. The
    callback is required at construction. There is no session-only fallback, and
    a store error fails the verification closed. *)

(** {1 Configuration and construction} *)

type t
(** A configured SIWE handler. *)

val default_nonce_ttl_s : int
(** Equal to [600] seconds. *)

val default_session_key : string
(** Equal to ["_wei_camavel.siwe.pending"]. *)

val create :
  ?now:(unit -> float) ->
  ?clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?nonce_ttl_s:int ->
  ?time_skew_s:int ->
  ?session_key:string ->
  ?nonce_rate_limit:int ->
  ?verify_rate_limit:int ->
  ?proxies:Camavel_http.Trusted_proxy.t ->
  rate_limiter:Camavel_http.Rate_limit.Store.t ->
  client:Client.t ->
  accounts:accounts ->
  claim_nonce:nonce_claim ->
  domain:string ->
  uri:string ->
  chain_id:Z.t ->
  unit ->
  t
(** [create ~rate_limiter ~client ~accounts ~claim_nonce ~domain ~uri ~chain_id
     ()] validates the configuration and builds the SIWE handler.

    [domain] is the EIP-4361 authority, such as [app.example.com], and [uri] is
    the absolute URI that the message must name. [chain_id] is the expected
    chain. [claim_nonce] is the required atomic claim described in
    {!nonce_claim}; it is called before the message is parsed or its signature
    checked. [nonce_ttl_s] must be in [30..3600] and [time_skew_s] in [0..300].
    The default rate limits are 30 nonce requests and 20 verification attempts
    per minute per client IP; [?proxies] configures the trusted proxy list used
    to resolve that IP. From Camavel 0.3.2, IPv6 clients in one [/64] network
    share a limit. Time comes from [?now], then [?clock], then
    [Unix.gettimeofday]. *)

(** {1 Operations} *)

val nonce : t -> session:Camavel_http.Session.t -> string
(** [nonce t ~session] generates a fresh 128-bit nonce, replaces any pending
    nonce in [session], and returns the nonce. *)

val verify :
  t ->
  session:Camavel_http.Session.t ->
  message:string ->
  signature:string ->
  (Camavel_http.Session.Principal.t, error) result
(** [verify t ~session ~message ~signature] reads the pending nonce, rejects an
    expired one, atomically claims it with {!nonce_claim}, checks the EIP-4361
    domain, URI, chain id, nonce, and time window, verifies the signature with
    key recovery and then EIP-1271 when needed, links a wallet to an
    authenticated principal, or logs in the account that already owns the
    wallet. The claim happens before any other check, so a failed attempt burns
    the nonce. On success it regenerates the session, rotates CSRF, and sets the
    principal. A replay, including a replay with a captured pre-login cookie,
    returns {!Nonce_claimed}. A claim store failure returns {!Nonce_store_error}
    and sets no principal. *)

(** {1 Routes} *)

val routes : t -> Camavel.Env.t Camavel_http.Router.entry list
(** [routes t] is [POST /siwe/nonce] and [POST /siwe/verify]. Both routes use
    {!Camavel_http.Csrf.Enforce}; the handler verifies the session token against
    [Camavel.Config.allowed_origins]. Rate limits run as Camavel middleware. The
    application still installs the session middleware around the router. *)

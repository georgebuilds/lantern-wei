type transport_reason =
  | Timeout
  | Connection of string
  | Tls of string
  | Http_status of { status : int; retry_after_s : float option }
  | Oversized_response of { limit : int }
  | Malformed_response of string
  | No_endpoints

type transport = { endpoint : string; reason : transport_reason }
type rpc = { code : int; message : string; data : string option }

type revert = Abi.revert =
  | Reason of string
  | Panic of U256.t
  | Custom of { selector : string; data : string }
  | Empty

type t =
  | Transport of transport
  | Rpc of rpc
  | Reverted of revert
  | Decode of { method_ : string; reason : string }
  | Encode of { method_ : string; reason : string }
  | Signer of string

let lowercase_contains text needle =
  let text = String.lowercase_ascii text in
  let needle = String.lowercase_ascii needle in
  let text_length = String.length text
  and needle_length = String.length needle in
  let rec search index =
    if index + needle_length > text_length then false
    else if String.sub text index needle_length = needle then true
    else search (index + 1)
  in
  needle_length = 0 || search 0

let is_retryable_reason = function
  | Timeout | Connection _ -> true
  | Http_status { status; _ } ->
      status = 408 || status = 429 || (status >= 500 && status <= 599)
  | Tls _ | Oversized_response _ | Malformed_response _ | No_endpoints -> false

let is_retryable = function
  | Transport { reason; _ } -> is_retryable_reason reason
  | Rpc { code = -32005; _ } -> true
  | Rpc { message; _ } -> lowercase_contains message "rate limit"
  | Reverted _ | Decode _ | Encode _ | Signer _ -> false

let pp_transport_reason ppf = function
  | Timeout -> Format.pp_print_string ppf "request timed out"
  | Connection message -> Format.fprintf ppf "connection failed: %s" message
  | Tls message -> Format.fprintf ppf "TLS failed: %s" message
  | Http_status { status; retry_after_s } -> (
      Format.fprintf ppf "HTTP status %d" status;
      match retry_after_s with
      | Some seconds -> Format.fprintf ppf " (Retry-After %.3g s)" seconds
      | None -> ())
  | Oversized_response { limit } ->
      Format.fprintf ppf "response exceeded the %d-byte limit" limit
  | Malformed_response message ->
      Format.fprintf ppf "malformed response: %s" message
  | No_endpoints -> Format.pp_print_string ppf "no endpoints configured"

let pp_transport ppf { endpoint; reason } =
  Format.fprintf ppf "%s: %a" endpoint pp_transport_reason reason

let pp_rpc ppf { code; message; data } =
  Format.fprintf ppf "JSON-RPC error %d: %s" code message;
  match data with
  | Some data -> Format.fprintf ppf " (data %s)" data
  | None -> ()

let pp ppf = function
  | Transport transport -> pp_transport ppf transport
  | Rpc rpc -> pp_rpc ppf rpc
  | Reverted revert -> Abi.pp_revert ppf revert
  | Decode { method_; reason } ->
      Format.fprintf ppf "%s: could not decode the response: %s" method_ reason
  | Encode { method_; reason } ->
      Format.fprintf ppf "%s: could not encode the request: %s" method_ reason
  | Signer message -> Format.fprintf ppf "signer failed: %s" message

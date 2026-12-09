let hash message =
  Digestif.KECCAK_256.(to_raw_string (digest_string message))
  |> Hash.of_bytes |> Result.get_ok

let () =
  Alcotest.run "wei"
    [
      ("hex", Test_hex.tests);
      ("keccak", Test_keccak.tests);
      ("address", Test_address.tests);
      ("u256/i256", Test_u256.tests);
      ("units", Test_units.tests);
      ("rlp", Test_rlp.tests);
      ("abi", Test_abi.tests);
      ("abi_json", Test_abi_json.tests);
      ("transaction", Test_transaction.tests);
      ("multicall", Test_multicall.tests);
      ("rpc", Test_rpc.tests);
      ("message", Test_message.tests);
      ("typed_data", Test_typed_data.tests);
      ("siwe", Test_siwe.tests);
      ("signature", Test_signature.tests);
      ("signer", Test_signer.tests);
      ("keystore", Test_keystore.tests);
      ("kms", Test_kms.tests);
    ]

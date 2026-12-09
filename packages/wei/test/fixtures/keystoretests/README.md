# Keystore test fixtures

`basic_tests.json` is the published `KeyStoreTests` fixture from
[`ethereum/tests`](https://github.com/ethereum/tests) at commit
`f1c999febc70721ad89260ad8f7addd44ed35104`, with the upstream MIT license in
`LICENSE`.

The file contains five cases: a PBKDF2 keystore, a scrypt keystore, a
Python-generated PBKDF2 case with an odd IV value, an "evil nonce" case with
an all-`ff` IV, and a MyCrypto scrypt keystore. The runner parses every case,
decrypts it with the listed password, and checks the derived address. It also
rewrites each parsed keystore and decrypts the rewrite, which covers the JSON
writer.

Source:
<https://github.com/ethereum/tests/blob/f1c999febc70721ad89260ad8f7addd44ed35104/KeyStoreTests/basic_tests.json>

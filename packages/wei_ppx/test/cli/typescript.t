  $ ./wei-bindgen.exe typescript erc20.json --name erc20 --address 31337:0x0000000000000000000000000000000000000001 --out erc20.ts
  $ ./wei-bindgen.exe typescript erc20.json --name erc20 --address 31337:0x0000000000000000000000000000000000000001 --out erc20.ts --check
  $ printf '\n' >> erc20.ts
  $ ./wei-bindgen.exe typescript erc20.json --name erc20 --address 31337:0x0000000000000000000000000000000000000001 --out erc20.ts --check
  wei-bindgen: erc20.ts is stale; run wei-bindgen typescript erc20.json --name erc20 --out erc20.ts
  [1]
  $ ./wei-bindgen.exe typescript erc20.json --name erc20 --address 31337:0x0000000000000000000000000000000000000001 --out erc20.ts
  $ ./wei-bindgen.exe typescript erc20.json --name erc20 --address 31337:0x0000000000000000000000000000000000000001 --out erc20.ts --check

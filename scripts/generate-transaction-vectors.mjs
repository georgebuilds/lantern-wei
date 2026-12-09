#!/usr/bin/env node
// Generates independent transaction vectors with ethers 6.17.0.
//
// Usage:
//   mkdir -p .notes/oracle && cd .notes/oracle
//   npm init -y && npm install ethers@6.17.0
//   node ../../../scripts/generate-transaction-vectors.mjs
//
// The output is committed by hand in packages/wei/test/transaction_vectors.ml.
// This script is a reproducibility aid, not a test dependency.

import { ethers } from "ethers";

const key1 =
  "0x4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318";
const key2 =
  "0x1234567890123456789012345678901234567890123456789012345678901234";

const wallet1 = new ethers.Wallet(key1);
const wallet2 = new ethers.Wallet(key2);

const transactions = [];
const add = (name, raw) => {
  const parsed = ethers.Transaction.from(raw);
  transactions.push({
    name,
    raw,
    hash: parsed.hash,
    signing_hash: parsed.unsignedHash,
    sender: parsed.from,
    chain_id: parsed.chainId === null ? null : String(parsed.chainId),
  });
};

add(
  "legacy_pre155",
  await wallet1.signTransaction({
    type: 0,
    nonce: 7,
    gasPrice: 1_000_000_000n,
    gasLimit: 21_000n,
    to: "0x000000000000000000000000000000000000dead",
    value: 12_345n,
    data: "0x",
  }),
);
add(
  "legacy_eip155",
  await wallet1.signTransaction({
    type: 0,
    chainId: 1,
    nonce: 7,
    gasPrice: 1_000_000_000n,
    gasLimit: 21_000n,
    to: "0x000000000000000000000000000000000000dead",
    value: 12_345n,
    data: "0x",
  }),
);
add(
  "legacy_create",
  await wallet1.signTransaction({
    type: 0,
    chainId: 11_155_111,
    nonce: 0,
    gasPrice: 2_000_000_000n,
    gasLimit: 100_000n,
    to: null,
    value: 0n,
    data: "0x6001600155",
  }),
);
add(
  "eip2930_access",
  await wallet1.signTransaction({
    type: 1,
    chainId: 1,
    nonce: 3,
    gasPrice: 1_500_000_000n,
    gasLimit: 50_000n,
    to: "0x000000000000000000000000000000000000beef",
    value: 0n,
    data: "0xdeadbeef",
    accessList: [
      {
        address: "0x000000000000000000000000000000000000cafe",
        storageKeys: [
          "0x0000000000000000000000000000000000000000000000000000000000000001",
          "0x0000000000000000000000000000000000000000000000000000000000000002",
        ],
      },
    ],
  }),
);
add(
  "eip1559_create",
  await wallet1.signTransaction({
    type: 2,
    chainId: 1,
    nonce: 9,
    maxPriorityFeePerGas: 1_000_000_000n,
    maxFeePerGas: 3_000_000_000n,
    gasLimit: 200_000n,
    to: null,
    value: 42n,
    data: "0x1234",
  }),
);
add(
  "eip4844_two_blobs",
  await wallet1.signTransaction({
    type: 3,
    chainId: 1,
    nonce: 11,
    maxPriorityFeePerGas: 1_000_000_000n,
    maxFeePerGas: 4_000_000_000n,
    gasLimit: 100_000n,
    to: "0x000000000000000000000000000000000000dead",
    value: 0n,
    data: "0x",
    accessList: [],
    maxFeePerBlobGas: 5_000_000_000n,
    blobVersionedHashes: [
      "0x0100000000000000000000000000000000000000000000000000000000000001",
      "0x0100000000000000000000000000000000000000000000000000000000000002",
    ],
  }),
);

const authorization1 = {
  chainId: 1,
  address: "0x000000000000000000000000000000000000beef",
  nonce: 0,
};
const authorization2 = {
  chainId: 0,
  address: "0x000000000000000000000000000000000000cafe",
  nonce: 5,
};
const signature1 = wallet2.signingKey.sign(
  ethers.hashAuthorization(authorization1),
);
const signature2 = wallet2.signingKey.sign(
  ethers.hashAuthorization(authorization2),
);

const authorizations = [
  ["authorization_chain1", authorization1, signature1],
  ["authorization_chain0", authorization2, signature2],
].map(([name, authorization, signature]) => ({
  name,
  chain_id: String(authorization.chainId),
  address: authorization.address,
  nonce: String(authorization.nonce),
  hash: ethers.hashAuthorization(authorization),
  signer: wallet2.address,
  r: signature.r,
  s: signature.s,
  y_parity: signature.yParity,
}));

add(
  "eip7702_two_authorizations",
  await wallet1.signTransaction({
    type: 4,
    chainId: 1,
    nonce: 13,
    maxPriorityFeePerGas: 1_000_000_000n,
    maxFeePerGas: 5_000_000_000n,
    gasLimit: 300_000n,
    to: "0x000000000000000000000000000000000000dead",
    value: 0n,
    data: "0x",
    accessList: [],
    authorizationList: [
      { ...authorization1, signature: signature1 },
      { ...authorization2, signature: signature2 },
    ],
  }),
);

console.log(JSON.stringify({ transactions, authorizations }, null, 2));

// Type-level checks for the emitted ABI against viem. `tsc --noEmit` is the
// test: every annotation below must be inferred, and every ts-expect-error
// must actually be a type error.
import { createPublicClient, createWalletClient, http } from "viem";
import { privateKeyToAccount } from "viem/accounts";
import { mainnet } from "viem/chains";
import { erc20Abi, erc20Address } from "./generated/erc20";

const transport = http("http://127.0.0.1:8545");
const client = createPublicClient({ transport });
const account = privateKeyToAccount(
  "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80",
);
const wallet = createWalletClient({ account, chain: mainnet, transport });
const owner = "0x0000000000000000000000000000000000000001" as const;
const spender = "0x0000000000000000000000000000000000000002" as const;

async function checkReads(): Promise<void> {
  const balance: bigint = await client.readContract({
    address: erc20Address[1],
    abi: erc20Abi,
    functionName: "balanceOf",
    args: [owner],
  });
  const allowance: bigint = await client.readContract({
    address: erc20Address[1],
    abi: erc20Abi,
    functionName: "allowance",
    args: [owner, spender],
  });
  const supply: bigint = await client.readContract({
    address: erc20Address[1],
    abi: erc20Abi,
    functionName: "totalSupply",
  });

  await client.readContract({
    address: erc20Address[1],
    abi: erc20Abi,
    // @ts-expect-error the function name is not in the ABI.
    functionName: "missing",
  });

  void balance;
  void allowance;
  void supply;
}

async function checkWrites(): Promise<void> {
  const hash: `0x${string}` = await wallet.writeContract({
    address: erc20Address[1],
    abi: erc20Abi,
    functionName: "transfer",
    args: [spender, 1n],
  });

  const approval: `0x${string}` = await wallet.writeContract({
    address: erc20Address[1],
    abi: erc20Abi,
    functionName: "approve",
    args: [spender, 1n],
  });

  void hash;
  void approval;
}

async function checkLogs(): Promise<void> {
  const logs = await client.getContractEvents({
    address: erc20Address[1],
    abi: erc20Abi,
    eventName: "Transfer",
    args: { from: owner },
    fromBlock: 0n,
  });
  const value: bigint | undefined = logs[0]?.args.value;
  const to: `0x${string}` | undefined = logs[0]?.args.to;
  void value;
  void to;
}

void checkReads();
void checkWrites();
void checkLogs();

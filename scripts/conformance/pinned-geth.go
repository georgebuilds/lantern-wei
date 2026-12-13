package main

import (
	"bytes"
	"context"
	"encoding/json"
	"fmt"
	"io"
	"math/big"
	"net/http"
	"net/http/httptest"
	"strings"

	"github.com/ethereum/go-ethereum/common"
	"github.com/ethereum/go-ethereum/consensus/beacon"
	"github.com/ethereum/go-ethereum/consensus/ethash"
	"github.com/ethereum/go-ethereum/core"
	"github.com/ethereum/go-ethereum/core/rawdb"
	"github.com/ethereum/go-ethereum/core/types"
	"github.com/ethereum/go-ethereum/crypto"
	"github.com/ethereum/go-ethereum/eth"
	"github.com/ethereum/go-ethereum/eth/ethconfig"
	"github.com/ethereum/go-ethereum/node"
	"github.com/ethereum/go-ethereum/params"
	"github.com/ethereum/go-ethereum/rpc"
)

func must[T any](value T, err error) T {
	if err != nil {
		panic(err)
	}
	return value
}

func require(ok bool, label string, values ...any) {
	if !ok {
		panic(fmt.Sprint(append([]any{label, ": "}, values...)...))
	}
}

func main() {
	// Deterministic fixture key. This process has no external RPC or peers.
	key := must(crypto.HexToECDSA(strings.Repeat("01", 32)))
	sender := crypto.PubkeyToAddress(key.PublicKey)
	contract := crypto.CreateAddress(sender, 0)
	config := *params.AllDevChainProtocolChanges
	config.PragueTime, config.OsakaTime, config.AmsterdamTime, config.BogotaTime = nil, nil, nil, nil
	genesis := &core.Genesis{
		Config: &config, GasLimit: 30_000_000, Difficulty: big.NewInt(0),
		Alloc: types.GenesisAlloc{sender: {Balance: big.NewInt(1_000_000_000_000_000_000)}},
	}
	tx := func(nonce uint64, to *common.Address, value int64, init []byte) *types.Transaction {
		return must(types.SignTx(types.NewTx(&types.LegacyTx{
			Nonce: nonce, To: to, Value: big.NewInt(value), Gas: 150_000,
			GasPrice: big.NewInt(2_000_000_000), Data: init,
		}), types.LatestSigner(&config), key))
	}
	build := func(seed int) *types.Block {
		// Store the seed in slot zero, then install SLOAD/RETURN runtime.
		// The trailing byte varies by branch and is unreachable.
		init := common.FromHex(fmt.Sprintf("0x60%02x600055600c6011600039600c6000f360005460005260206000f3%02x", seed, seed))
		db, blocks, receipts := core.GenerateChainWithGenesis(genesis, beacon.New(ethash.NewFaker()), 1,
			func(_ int, b *core.BlockGen) {
				b.AddTx(tx(0, nil, int64(seed), init))
				if seed == 2 {
					b.AddTx(tx(1, &sender, 0, nil))
				}
			})
		defer db.Close()
		for _, receipt := range receipts[0] {
			require(receipt.Status == types.ReceiptStatusSuccessful, "transaction execution")
		}
		return blocks[0]
	}
	a, b := build(1), build(2)
	require(a.NumberU64() == b.NumberU64() && a.ParentHash() == b.ParentHash() && a.Root() != b.Root(), "distinct siblings")

	stack := must(node.New(&node.Config{Name: "pinned-state-evidence"}))
	conf := ethconfig.Defaults
	conf.Genesis, conf.StateScheme, conf.NoPruning, conf.SnapshotCache = genesis, rawdb.HashScheme, true, 0
	conf.SyncMode = ethconfig.FullSync
	backend := must(eth.New(stack, &conf))
	chain := backend.BlockChain()
	rpc := rpc.NewServer()
	defer rpc.Stop()
	for _, api := range backend.APIs() {
		if api.Namespace == "eth" {
			if err := rpc.RegisterName(api.Namespace, api.Service); err != nil {
				panic(err)
			}
		}
	}
	defer stack.Close()
	server := httptest.NewServer(rpc)
	defer server.Close()
	type reply struct {
		Result json.RawMessage
		Error  *struct {
			Code    int
			Message string
		}
	}
	send := func(method string, params ...any) reply {
		request := must(json.Marshal(map[string]any{"jsonrpc": "2.0", "id": 1, "method": method, "params": params}))
		response := must(http.Post(server.URL, "application/json", bytes.NewReader(request)))
		defer response.Body.Close()
		body := bytes.TrimSpace(must(io.ReadAll(response.Body)))
		require(response.StatusCode == 200, "HTTP status", response.StatusCode)
		fmt.Printf("%s\t%s\n", request, body)
		var returned reply
		if err := json.Unmarshal(body, &returned); err != nil {
			panic(err)
		}
		return returned
	}
	setHead := func(block *types.Block) {
		must(chain.InsertBlockWithoutSetHead(context.Background(), block, false))
		must(chain.SetCanonical(block))
		require(chain.CurrentBlock().Hash() == block.Hash(), "current head")
		fmt.Printf("canonical %s root %s height %d\n", block.Hash(), block.Root(), block.NumberU64())
	}
	selector := func(hash common.Hash, canonical any) map[string]any {
		pin := map[string]any{"blockHash": hash}
		if canonical != nil {
			pin["requireCanonical"] = canonical
		}
		return pin
	}
	check := func(block *types.Block, seed int, flag any, errorMessage string) {
		pin := selector(block.Hash(), flag)
		word := fmt.Sprintf("0x%064x", seed)
		tests := []struct {
			method string
			params []any
			value  string
		}{
			{"eth_call", []any{map[string]any{"to": contract, "data": "0x"}, pin}, word},
			{"eth_getBalance", []any{contract, pin}, fmt.Sprintf("0x%x", seed)},
			{"eth_getTransactionCount", []any{sender, pin}, fmt.Sprintf("0x%x", seed)},
			{"eth_getCode", []any{contract, pin}, fmt.Sprintf("0x60005460005260206000f3%02x", seed)},
			{"eth_getStorageAt", []any{contract, "0x0", pin}, word},
		}
		for _, test := range tests {
			result := send(test.method, test.params...)
			if errorMessage == "" {
				require(result.Error == nil && string(result.Result) == fmt.Sprintf("%q", test.value), test.method, string(result.Result))
			} else {
				require(result.Error != nil && strings.Contains(result.Error.Message, errorMessage), test.method, result.Error)
			}
		}
	}
	require(string(send("eth_chainId", []any{}...).Result) == `"0x539"`, "chain ID")
	setHead(a)
	check(a, 1, true, "")
	setHead(b)
	require(chain.GetBlockByHash(a.Hash()) != nil && chain.GetBlockByHash(b.Hash()) != nil, "retained headers")
	require(chain.HasState(a.Root()) && chain.HasState(b.Root()), "retained roots")
	canonical := send("eth_getBlockByNumber", "0x1", false)
	var header struct{ Hash common.Hash }
	if err := json.Unmarshal(canonical.Result, &header); err != nil {
		panic(err)
	}
	require(header.Hash == b.Hash(), "canonical by height")
	check(a, 1, nil, "")
	check(a, 1, false, "")
	check(a, 1, true, "not currently canonical")
	check(b, 2, true, "")
}

# Changelog for cardano-rpc

## 12.0.0.0 -- 2026-12-24

- Build against `cardano-api` 12.0.
  (breaking)
  [PR 1454](https://github.com/intersectmbo/cardano-api/pull/1454)

## 11.7.0.0 -- 2026-12-23

- Build against `cardano-api` 11.15.
  (breaking)
  [PR 1450](https://github.com/intersectmbo/cardano-api/pull/1450)

## 11.6.0.1 -- 2026-12-19

Support and require compilation against cardano-api 11.14.

## 11.6.0.0 -- 2026-12-15

- On macOS, `WaitForTx` streams could end with `DEADLINE_EXCEEDED` right after their first update, instead of only after 10 minutes without an update, and the cached Shelley genesis expired at once, so each query that needed it read the file again. Linux and Windows were not affected.
  (bugfix)
  [PR 1430](https://github.com/intersectmbo/cardano-api/pull/1430)

- UTxO RPC requests that name an output index above 65535 are now rejected with `INVALID_ARGUMENT` instead of silently wrapping the index and returning a different UTxO. A `ReadUtxos` request key with a malformed transaction hash is now also rejected with `INVALID_ARGUMENT`.
  (bugfix)
  [PR 1429](https://github.com/intersectmbo/cardano-api/pull/1429)

- The gRPC server now honours the `field_mask` of the Query service methods `ReadUtxos`, `SearchUtxos`, `ReadGenesis` and `ReadEraSummary`, which previously accepted the mask and ignored it. Each method returns only the selected fields and skips the node queries and genesis file reads that unselected top-level fields of the response would need, so a client that asks for fewer fields gets a smaller response and often a cheaper one. Selecting any part of the Cardano genesis configuration or of an era boundary still converts all of it. The mask rules are the same as for `ReadParams` and `WatchMempool`.
  (feature)
  [PR 1407](https://github.com/intersectmbo/cardano-api/pull/1407)

- The gRPC server now honours the `field_mask` of the Sync service methods `FetchBlock` and `FollowTip`, which previously accepted the mask and ignored it. Each response, and each message streamed by `FollowTip`, contains only the selected fields, and the server reads from the node only the parts of a block that the mask needs: the raw bytes for `native_bytes`, only the header for `cardano.header` without the body, and the parsed block for `cardano.body`. `FollowTip` reads the chain tip only when `tip` is selected. The mask rules are the same as for `ReadParams` and `WatchMempool`.
  
  `FetchBlock` still returns `NOT_FOUND` for a missing block under any mask, but it now checks the hash of every reference before it reads any block, so an invalid hash in a later reference is reported before a missing block in an earlier one. `FollowTip` still sends one message per chain event, and a mask never changes which action (apply, undo or reset) a message carries; a message whose action the mask leaves out arrives without it.
  
  `Cardano.Rpc.Server.NodeKernelAccess` adds `fetchBlockReading` and `withFollowerReading`, which read only the chosen parts of each block. `followTipStream` in `Cardano.Rpc.Server.Internal.UtxoRpc.Sync` no longer takes the slot-to-timestamp action, now takes the field mask after the undo limit, and its follower and re-fetch function now yield actions that build the block message instead of the raw bytes and parsed block, while the tip read returns `Maybe BlockRef` without the `Proto` wrapper. To migrate, open the follower with `withFollowerReading` and build each block message with `anyChainBlockRead` from `Cardano.Rpc.Server.Internal.UtxoRpc.Type.Block`, passing it the slot-to-timestamp action.
  (feature, breaking)
  [PR 1397](https://github.com/intersectmbo/cardano-api/pull/1397)

- The gRPC server now rejects a `start_token` in the UTxO RPC `SearchUtxos` method that is not a token returned by an earlier page, with the gRPC status `INVALID_ARGUMENT`. Previously such a token was silently ignored and the results restarted from the first page. An absent or empty `start_token` still returns the first page.
  
  For library users, `paginateByTxIn` in `Cardano.Rpc.Server.Internal.UtxoRpc.Query` now takes the parsed cursor (`Maybe TxIn`) instead of the raw token; parse the request's `start_token` with `parseStartToken`.
  (bugfix, breaking)
  [PR 1397](https://github.com/intersectmbo/cardano-api/pull/1397)

- The gRPC server now honours the `field_mask` of `ReadParams` (Query service) and `WatchMempool` (Submit service), which previously accepted the mask and ignored it. `ReadParams` returns only the selected fields and skips the node queries it does not need: the protocol parameters query when `values` is not selected, and the chain tip queries when `ledger_tip` is not selected. `WatchMempool` returns only the selected fields of each streamed transaction, for example `tx.native_bytes`, and serialises and converts a transaction only when the mask or the request predicate needs it. Paths start at the response message and may continue through repeated fields, where they apply to every element. Paths that do not name a field are ignored without an error. An absent or empty mask, or a `*` path, returns every field, and a mask whose paths are all ignored returns an empty response. The masks of the other methods (`ReadGenesis`, `ReadEraSummary`, `ReadUtxos`, `SearchUtxos`, `FetchBlock` and `FollowTip`) are still ignored.
  (feature)
  [PR 1394](https://github.com/intersectmbo/cardano-api/pull/1394)

- Handle guarding script witness indices in transaction evaluation, preserving the index and reporting the unspecified redeemer purpose until UTxORPC supports guarding scripts.
  (bugfix)
  [PR 1381](https://github.com/intersectmbo/cardano-api/pull/1381)

- Handle `RequireGuard` in the legacy simple script to UTxORPC converter, matching the ledger-direct converter by emitting an empty native script message until UTxORPC supports guards. Preserve the positions of guards nested in script lists.
  (bugfix)
  [PR 1374](https://github.com/intersectmbo/cardano-api/pull/1374)

- `ChainChange` and `ChainFollower` in `Cardano.Rpc.Server.NodeKernelAccess` now take the type of the per-block payload as a parameter. `withFollower` keeps giving the raw block bytes together with the parsed block, as `ChainFollower (ByteString, BlockInMode)`, and the new `withBlockFollower` gives only the parsed block, as `ChainFollower BlockInMode`. Code that names the old unparameterised `ChainChange` or `ChainFollower` types must add the payload type. The follower API now lives in the internal module `Cardano.Rpc.Server.NodeKernelAccess.Internal.Follower` and is re-exported from `Cardano.Rpc.Server.NodeKernelAccess`.
  
  `ChainFollower` also has a new `tryNextChange` field that returns the next change without blocking, and `NodeKernelAccess` now also exports the STM reads `readChainTipPoint`, `readMempoolSnapshot` and `readCurrentEra`, so callers can wait for the chain tip or mempool to change. The new `positionFollowerAtCurrentTip` moves a freshly opened follower to the current chain tip and returns that point.
  (breaking)
  [PR 1351](https://github.com/intersectmbo/cardano-api/pull/1351)

- Add the `WaitForTx` method to the UTxO RPC submit service, which streams the progress of the given transactions until they are confirmed on chain. A `WaitForTx` stream that sends no update for 10 minutes ends with `DEADLINE_EXCEEDED`. Clients can reopen it, but the new stream does not report confirmations that occurred before it opened. A request with more than 500 transaction references is rejected with `INVALID_ARGUMENT`.
  (feature)
  [PR 1351](https://github.com/intersectmbo/cardano-api/pull/1351)

- `MempoolWatchSnapshot` in `Cardano.Rpc.Server.NodeKernelAccess` no longer has the `mempoolWatchTicketNumbers` and `mempoolWatchSlotNo` fields; only `mempoolWatchTxsAfter` remains, so read new entries through it. `nextMempoolWatchSnapshot` and the next-snapshot callback of `watchMempoolStream` now take the last seen `TicketNo` instead of the previous snapshot, and return once the mempool holds an entry newer than that ticket. A waiting `WatchMempool` stream therefore wakes only when a transaction newer than the last one it sent arrives, so removals and slot-only changes no longer wake it. Its messages are unchanged.
  (breaking)
  [PR 1351](https://github.com/intersectmbo/cardano-api/pull/1351)

- Require cardano-api 11.13 or newer.
  (breaking)
  [PR 1440](https://github.com/intersectmbo/cardano-api/pull/1440)

## 11.5.0.0 -- 2026-10-07

- The IPv4 address of a stake pool relay is no longer byte-reversed in the stake pool registration certificates of transactions returned over gRPC; this is fixed by requiring cardano-ledger-binary 1.9.1.0 (IntersectMBO/cardano-cli#1442).
  (bugfix)
  [PR 1360](https://github.com/intersectmbo/cardano-api/pull/1360)

- `SearchUtxos` now rejects a predicate that names more than 20,000 address terms, with repeated addresses counting towards the limit, returning an `INVALID_ARGUMENT` status; `ReadUtxos` already applies the same limit to its keys.
  `SearchUtxos` pages are now produced without first building and sorting the full set of matching UTxOs, which lowers the memory and CPU cost of each request for addresses holding many UTxOs.
  Page contents and pagination tokens are unchanged.
  Matching each UTxO against the predicate no longer gets slower as the predicate names more addresses, so a request naming many addresses costs no more per UTxO than one naming a single address.
  (bugfix, optimisation)
  [PR 1358](https://github.com/intersectmbo/cardano-api/pull/1358)

- Add the `WatchMempool` method to the UTxO RPC submit service, which streams transactions entering the node's mempool, optionally filtered by a transaction predicate.
  (feature, breaking)
  [PR 1350](https://github.com/intersectmbo/cardano-api/pull/1350)

- Add the `ReadMempool` method to the UTxO RPC submit service, which returns the transactions currently in the node's mempool.
  (feature)
  [PR 1348](https://github.com/intersectmbo/cardano-api/pull/1348)

## 11.4.0.0 -- 2026-09-16

- The cardano-rpc gRPC server now implements the gRPC Server Reflection Protocol (grpc.reflection.v1 and grpc.reflection.v1alpha), so tools such as grpcurl, Postman and buf can list and describe the server's available services and message schemas without needing local .proto files.
  (feature)
  [PR 1334](https://github.com/intersectmbo/cardano-api/pull/1334)

- Implement the `ReadEraSummary` gRPC method, returning the era name and the start and end boundaries (Unix-epoch milliseconds, slot, epoch) of every era in the chain's history. The `NodeKernelAccess` type is now abstract; use the functions of `Cardano.Rpc.Server.NodeKernelAccess` instead of its record fields.
  (feature, breaking)
  [PR 1325](https://github.com/intersectmbo/cardano-api/pull/1325)

## 11.3.0.0 -- 2026-09-04

- The cardano-rpc gRPC server can now listen on HTTP/2 (h2c) or HTTP/2 over TLS on a configured IP address and port instead of only a unix domain socket, configured via new cardano-node options such as `--grpc-listen-port` and `--grpc-tls-certificate`. `RpcConfigF`'s `rpcSocketPath` field was replaced by the new `RpcEndpoint` sum type. Error responses no longer include internal diagnostic detail such as call stacks. Script evaluation requests are rejected when the transaction exceeds the protocol maximum size or carries more than 100 redeemers. UTxO reads are limited to 20000 keys and block fetches to 500 references per request.
  (feature, breaking)
  [PR 1322](https://github.com/intersectmbo/cardano-api/pull/1322)

- Update the vendored UTxO RPC v1beta proto definitions to the latest upstream utxorpc/spec (v0.19.2 plus the unreleased EvalReport optional-field flags from [utxorpc/spec#203](https://github.com/utxorpc/spec/pull/203), a wire-compatible change), including resetting FetchBlock to the upstream repeated request/response shape (the single-item variant moved to the upcoming utxorpc v1). Expose all v1beta service methods: the unimplemented ones (ReadData, ReadTx, ReadEraSummary, ReadState, ReadMempool, WaitForTx, WatchMempool, DumpHistory) respond with the UNIMPLEMENTED gRPC status. Populate the new `Tx.votes` field (governance votes, Conway onwards) and the new `TxOutput.original_cbor` field (canonical re-encoding of the output; the ledger does not retain the original on-chain TxOut bytes).
  (feature, breaking)
  [PR 1303](https://github.com/intersectmbo/cardano-api/pull/1303)

## 11.2.0.0 -- 2026-08-25

- Fixed the UTxO RPC `ReadGenesis` response reporting no initial funds for networks created with `cardano-cli create-testnet-data`, and stopped the node retaining the parsed genesis in memory for its whole lifetime. The Shelley genesis is now read from disk when `ReadGenesis` is served, verified against the genesis hash computed at node startup, and kept for five minutes after the last request; a genesis file that changed since startup fails the request with `FAILED_PRECONDITION`. Breaking change: `mkNodeKernelAccess` no longer takes `ProtocolInfoArgs` and takes the Shelley genesis file path instead.
  (bugfix, breaking)
  [PR 1305](https://github.com/intersectmbo/cardano-api/pull/1305)

## 11.1.0.0 -- 2026-08-17

- Add the `QueryService.ReadGenesis` UTxO RPC method, returning the full per-era genesis configuration.
  (feature)
  [PR 1277](https://github.com/intersectmbo/cardano-api/pull/1277)

- Implement the FollowTip SyncService method: streams fully parsed blocks as the chain advances, starting from the first intersection point found on the chain (an empty-hash block ref denotes origin). An empty intersect list follows from the current tip; an unmatched intersect list fails with NOT_FOUND. Rollbacks are delivered as undo actions carrying the rolled-back blocks where they can be reconstructed from ChainDB, falling back to reset otherwise.
  (feature)
  [PR 1268](https://github.com/intersectmbo/cardano-api/pull/1268)

- Implement the ReadTip SyncService method: returns the current chain tip as slot, block hash, height and timestamp.
  (feature)
  [PR 1259](https://github.com/intersectmbo/cardano-api/pull/1259)

- Fix wire encoding of two TxOutput fields: address now carries raw ledger address bytes instead of bech32/base58 text, and Datum.hash now carries the 32-byte datum hash instead of the datum CBOR for inline datums, matching other UTxO RPC implementations.
  (bugfix)
  [PR 1258](https://github.com/intersectmbo/cardano-api/pull/1258)

- Approximate out-of-range rationals in RationalNumber conversions instead of wrapping. Preparatory refactoring for FetchBlock transaction bodies: split UtxoRpc.Type into Type.* modules, use Proto-wrapped messages in conversion functions, generalise txOutToUtxoRpcTxOutput over eras, expose request helpers, and return the parsed block from fetchBlock.
  (bugfix, refactoring)
  [PR 1253](https://github.com/intersectmbo/cardano-api/pull/1253)

- Fix server crash when a client-supplied RationalNumber has a zero denominator (the protobuf field default): the value is now rejected as invalid instead of throwing.
  (bugfix)
  [PR 1253](https://github.com/intersectmbo/cardano-api/pull/1253)

- FetchBlock now returns fully populated transactions for blocks in every era, including Byron. Previously the response contained only the block header and raw block bytes.
  (feature)
  [PR 1247](https://github.com/intersectmbo/cardano-api/pull/1247)

- FetchBlock: add Block.timestamp via slot-to-UTC conversion using EraHistory. Breaking: `mkNodeKernelAccess` now takes `TopLevelConfig`; `NodeKernelAccess` field `nkaChainDB` renamed to `chainDb`.
  (feature, breaking)
  [PR 1242](https://github.com/intersectmbo/cardano-api/pull/1242)

- FetchBlock: add Block.timestamp via slot-to-UTC conversion using EraHistory. Breaking: `mkNodeKernelAccess` now takes `TopLevelConfig`; `NodeKernelAccess` field `nkaChainDB` renamed to `chainDb`.
  (feature, breaking)
  [PR 1242](https://github.com/intersectmbo/cardano-api/pull/1242)

- `Cardano.Rpc.Server.Internal.UtxoRpc.Type.txInTxOutToAnyUtxoData` now serialises the UTxO RPC `nativeBytes` for tx outputs using the era's ledger CBOR (`L.serialize' (eraProtVerHigh era)`) instead of the unversioned `Cardano.Binary.serialize'`. Downstream gRPC consumers will see the era's canonical encoding rather than the previous era-agnostic bytes.
  (bugfix)
  [PR 1221](https://github.com/intersectmbo/cardano-api/pull/1221)

## 11.0.0.0 -- 2026-05-26

- gRPC: Guard against fetching the entire UTxO set. ReadUtxos now returns an empty response when no keys are provided. SearchUtxos now rejects predicates that cannot be narrowed to specific addresses with INVALID_ARGUMENT, instead of falling back to QueryUTxOWhole.
  (breaking)
  [PR 1214](https://github.com/intersectmbo/cardano-api/pull/1214)

- Add evalTx gRPC method to the UTxO RPC submit service, evaluating a CBOR-serialised transaction against the current ledger state and returning per-redeemer execution units, computed minimum fee, script evaluation errors, and balance check results without submitting.
  (feature)
  [PR 1193](https://github.com/intersectmbo/cardano-api/pull/1193)

- Bump `proto-lens` lower bound to `>=0.7.1.7`.
  (compatible)
  [PR 1185](https://github.com/intersectmbo/cardano-api/pull/1185)

- Add lower bound to proto-lens >= 0.7.1.6
  (compatible)
  [PR 1149](https://github.com/intersectmbo/cardano-api/pull/1149)

- gRPC: add tip timestamp to ChainPoint response
  (bugfix)
  [PR 1134](https://github.com/intersectmbo/cardano-api/pull/1134)

- Add searchUtxos gRPC method to the UTxO RPC query service, implementing predicate-based UTxO filtering with address, asset, and boolean combinators, plus cursor-based pagination.
  (feature)
  [PR 1123](https://github.com/intersectmbo/cardano-api/pull/1123)

## 10.2.0.0

- Integrate new Ledger and Consensus packages for Node 10.7.
  (breaking)
  [PR 1050](https://github.com/IntersectMBO/cardano-api/pull/1050)

- Add lower bound to proto-lens >= 0.7.1.6
  (compatible)
  [PR 1149](https://github.com/IntersectMBO/cardano-api/pull/1149)

## 10.1.0.0

- Remove configuration reload action in cardano-rpc server startup
  (breaking, refactoring)
  [PR 1114](https://github.com/IntersectMBO/cardano-api/pull/1114)

- Upgrade proto definitions to utxorpc v1 beta https://github.com/utxorpc/spec/pull/183
  (feature, breaking)
  [PR 1080](https://github.com/IntersectMBO/cardano-api/pull/1080)

- Add `SerialiseAsRawBytes Word64` instance to `Cardano.Api.Serialise.Raw`
  Add `Text` reexport to `Cardano.Api.Pretty. Add `DecoderError` reexport to `Cardano.Api.Serialise.Cbor`
  gRPC: Add tracing datatypes
  (compatible)
  [PR 1079](https://github.com/IntersectMBO/cardano-api/pull/1079)

- gRPC: Add TxOut CBOR representation to `readUtxos` method, fix address serialisation in TxOutput.
  (bugfix)
  [PR 1021](https://github.com/IntersectMBO/cardano-api/pull/1021)

- Add decoded PlutusData and NativeScript in proto definition #947
  (feature, compatible)
  [PR 947](https://github.com/IntersectMBO/cardano-api/pull/947)

- Add getProtocolParamsJson gRPC endpoint
  (feature, compatible)
  [PR 919](https://github.com/IntersectMBO/cardano-api/pull/919)

- Add UTxO RPC: submitTx method
  (feature)
  [PR 905](https://github.com/IntersectMBO/cardano-api/pull/905)

- Update `proto-js-bundle` nix output to create bundles for all the `.proto` files
  (feature)
  [PR 913](https://github.com/IntersectMBO/cardano-api/pull/913)

- Add nix output that produces a bundle with a web-grpc client for `cardano-rpc`
  (feature)
  [PR 911](https://github.com/IntersectMBO/cardano-api/pull/911)

- Add `readUtxos` UTxO RPC query
  (feature)
  [PR 889](https://github.com/IntersectMBO/cardano-api/pull/889)

- add UTxO RPC protocol parameters query
  (feature)
  [PR 888](https://github.com/IntersectMBO/cardano-api/pull/888)

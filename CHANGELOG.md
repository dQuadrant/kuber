## v4.3.0 : cardano-api 12 and Cardano Node 11.2 Support
This release moves Kuber to `cardano-api` 12. It also fixes faults in proposals, votes, minting and Hydra heads.

### Highlights
- Upgraded to `cardano-api ^>= 12.0`, `ouroboros-consensus ^>= 6.1` and `ouroboros-network ^>= 3.0`.
- **cardano-node 11.2.4** is the default in `docker-compose.yml` and in the Hydra devnet.
- `kuber-hydra` works with **Hydra 2.5.0**.
- Fixed: the votes of several voters, the keys of proposals, scripts given as `txid#ix`, and the metadata of minted tokens.

### Before you upgrade
- Kuber needs **cardano-node 10.7 or newer**. It speaks node-to-client versions 23 and 24.
- No HTTP route or field was removed. Some error texts differ.
- Kuber now refuses some requests that it accepted before. They are listed below.
- Haskell: `txCertificate`, `txCertificate_` and `CertificateModal` take the `Certificate` type of `Cardano.Api.Experimental.Certificate`. cardano-api removed the old type.

### Now refused
- Unknown names in `parameterUpdate`, `updateCommittee` and `newConstitution`. Before, they were ignored.
- A proposal with two actions, or with one key in two spellings.
- The same proposal twice in one transaction.
- `"noconfidence": false`. Before, it was a no-confidence motion.
- Token `metadata` that a transaction cannot hold, such as `true`, `null` or `1.5`. Before, it was left out.
- A transaction input index above 65535.
- A request whose only funds are in a UTxO that it also references. Name that UTxO in `inputs`, too.
- UTxOs of different addresses in one `GET /hydra/decommit`. Decommit the UTxOs of one address at a time.

### Proposals and votes
- Every voter in a transaction gets its own votes. Before, each voter got the votes of all voters.
- The voter of a vote can also have the name `key`.
- Capital letters in the keys of a proposal do not matter. Before, a proposal with `hardFork` instead of `hardfork` became an info action.
- A given `prevGovAction` also counts for `"noConfidence": true`. Before, it was ignored.
- `updateCommittee` takes the key `quorum`. The old spelling `qourum` still works.
- A proposal without a script can be in the same transaction as one with a script.
- In such a transaction the proposals with a script come first. The ids of the governance actions follow this order.
- A parameter update reads `MinFeeB` and `MinFeeRefScriptCostPerByte`. Before, they were ignored.

### Minting and scripts
- A mint or proposal with `"script": "txid#ix"` finds that script by itself. The UTxO is not needed in `referenceInputs` any more.
- A Plutus script that is given this way gets its collateral.
- The keys of a simple script that is given this way sign the mint if they are in `selections`, like those of an inline script.

### Metadata
- The `metadata` of a minted token is added to the transaction, below the policy id and the token name (CIP-25). Before, it was left out.
- If the `metadata` of the transaction has the same field, its value is used.
- Long texts without spaces are split, too.
- A value in lower-case hex (`0x...`) stays bytes. More than 64 bytes are split into parts of 64 bytes.

### Funds, change and collateral
- Every `txid#ix` in `selections` can be spent. Before, only the last one was used.
- A UTxO that is only referenced is not spent. To spend it as well, name it in `inputs`.
- It is the collateral only if the wallet has no other UTxO for it.
- The change of a transaction takes a UTxO with a datum or a script only if no other UTxO is enough.
- Several `collaterals` that are also in `selections` count only once as funds.
- A transaction that only gets a refund, such as a stake deregistration, takes a UTxO of the wallet as its input. Before, the build stopped with `TxBodyEmptyTxIns`.

### Hydra
- `POST /hydra/init` and `POST /hydra/fanout` report success with Hydra 2. Before, they answered with an error although the command worked.
- If Hydra does not know a command, Kuber answers with the reason. Hydra 2 has no `abort`, for example.
- `GET /hydra/query/state` describes the states `FanoutProgress` and `Finalized`.
- A script UTxO in the head can be redeemed. Before, the build stopped with `Unknown scriptHash for Redeeming script`.
- A key in `inputs` spends the UTxOs of that key only. Before, every UTxO in the head became an input.
- Collaterals, reference inputs and reference scripts are looked up in the head.
- The fee of a transaction in the head counts `txFeeFixed` and `minFeeRefScriptCostPerByte` of the head.
- `kuber-hydra` writes every line of its log at once.

### Devnet and docker-compose
- `docker-compose up -d` starts Kuber again. The default network had a space in front of its name.
- Kuber starts again by itself until the node has created its socket.
- The devnet in `kuber-hydra/devnet` runs cardano-node 11.2.4 and Hydra 2.5.0 at protocol version 11. Run `./reset-cluster.sh` for a fresh one.
- Its commits are in the head after a few seconds.
- Its head takes no fee, now also for reference scripts.
- `KUBER_VERSION` selects another version of `kuber-hydra`.

### Server
- `/api/v1/time/toslot` answers a time before the chain start with an error message.
- The log has one short line for each transaction that is built: how many inputs, outputs and other parts the request has.

### Haskell library and client
- The client writes mints, proposals and script inputs the way the server reads them.
- The client also sends the execution units of a script input that is given with its UTxO, and the reference script of a given UTxO.
- The client reads all protocol parameters of the server. Before, `txFeePerByte` and others had the value 0.
- The client says why it cannot read a response of the server.
- `Cardano.Kuber.Api` exports `txMints`, `TxMintData` and `TxMintingScriptSource`, to mint with token metadata or with a reference script.
- It also exports `txCollateral` and `txCollateralUtxo`, to choose the collateral, and `txPayToScriptWithDataInTx`, to put a datum into the transaction.
- New: `executeRawTxBuilder` and `txBuilderSummary` in `Cardano.Kuber.Api`, and `timestampToSlotEither` in `Cardano.Kuber.Util`.
- `cabal.project` no longer pins single Cardano packages. The package index dates decide the versions.

### Quality
- New test suite `unit`: it builds transactions without a node. Run it with `cabal test unit`.
- It runs on GitHub for every pull request.

### Compatibility
- cardano-api: 12.0
- cardano-node: 10.7 or newer, tested with 11.0.1 and 11.2.4
- Hydra: tested with 2.5.0
- Transactions: Babbage and Conway. Guard scripts and Plutus V4 scripts are refused.
- Images: `ghcr.io/dquadrant/kuber:v4.3.0` and `ghcr.io/dquadrant/kuber-hydra:v4.3.0`, for amd64 and arm64
- The files behind the `kuber` tags `v4.1.0` to `v4.2.0` are gone. Use `v4.2.1` or newer.

## v4.2.1 : Images That Can Be Pulled
- The `ghcr.io/dquadrant/kuber` images can be pulled again, for amd64 and arm64. The files behind the tags `v4.1.0` to `v4.2.0` are gone, so use `v4.2.1` or newer.
- The code is that of `v4.2.0`.

## v4.2.0 : Cardano Node 11 Support and Query API Cleanup
This release builds on `v4.1.2` with a platform upgrade to Cardano node 11, chain-query API cleanup, and stronger integration test coverage.

### Highlights
- Upgraded Kuber packages and Docker defaults to support **cardano-node 11.0.1** and `cardano-api ^>= 11.0`.
- Added documented support for the `/api/v3/era-history` endpoint.
- Removed the older `LocalChainQuery` interface in favor of the current chain-query path used across the library, server, and client.
- Expanded integration and API test coverage around node-v11 compatibility and query behavior.

### Platform and Compatibility
- Updated package constraints across `kuber`, `kuber-server`, and `kuber-hydra` for the Cardano node 11 toolchain.
- Raised the default Cardano node image in `docker-compose.yml` and the Hydra devnet to **cardano-node 11.0.1**.
- Refreshed cabal configuration and build inputs required by the newer network and ledger packages.

### API and Library Changes
- Added `era-history` to the published Kuber API reference docs.
- Simplified chain-query internals by removing `LocalChainQuery` and aligning the HTTP/client and local-node codepaths.
- Updated transaction, parser, and data-model handling for the Cardano node 11 era and import changes.

### Quality
- Added shared integration test setup and broadened coverage in API, parser, and transaction tests.
- Fixed tests and supporting fixtures to match the updated query and transaction behavior.

##### Libraries
- cardano-api:11.0

##### Tested with
- cardano-node:11.0.1
- hydra-node:2.1.0

## v4.1.0 : Docker, Hydra WebSocket, and Devnet Upgrades
This release builds on `v4.0.0` with new features, bug fixes, devnet tooling improvements, and Docker/CI enhancements.

### New Features
- Added a standard `cardano-submit-api` compatible endpoint to `kuber-server`.
- Docker entrypoint now auto-switches between `kuber-server` and `kuber-hydra` based on the `HYDRA_URL` environment variable.
- Added WebSocket connect timeout for the Hydra node connection.
- Added Docker image CI pipeline to build and publish images for both `kuber` and `kuber-hydra` on tag push.

### Fixes
- Prevent insufficient input errors in Hydra by starting tx fee at 0 for already balanced transactions.
- Docs: Fixed `mintResult` response missing `hash` and `cborHex` fields in native token minting.
- Docs: Fixed native token asset name with underscores causing a minting error.

### Hydra WebSocket Improvements
- Hydra connection URL is now parsed and validated at startup.
- Strengthened URL verification to surface misconfiguration errors earlier.

### Devnet Tooling
- Upgraded devnet to **Hydra 1.3.0**.
- Added a `reset-cluster.sh` script for resetting the local devnet cluster.
- Added Cardano node configs and genesis files for the devnet cluster.
- Updated devnet docker-compose peer addresses and contestation period.
- Improved credential generation and UTxO seeding scripts.

### Docs
- Added a full end-to-end example guide.
- Updated docs to support **kuber-client v4.0.1**.
- Added Hydra JS client guides for local devnet and testnet/mainnet.

##### Libraries
- cardano-api:10.1
- [kuber-client:v4.0.1](https://www.npmjs.com/package/kuber-client/v/4.0.1)

##### Tested with
- hydra-node:1.3.0

## v4.0.0 : Docs Revamp and Hydra Polish
This release includes all changes from `v4.0.0-rc1` and the following updates.

### Highlights
- Reorganized and refreshed the docs, especially the Hydra and tx builder references.
- Added common Kuber functions to the Hydra JS client docs.

### Fixes
- Refactored and fixed decommit API endpoints in `kuber-hydra`.

### Docs and tooling
- Added `yarn doc:validate`.
- Improved getting started content and navigation.
- Fixed broken links for `kuber-hydra` and `kuber-client`.
- Updated the README and cleaned up docs organization.

##### Libraries
- cardano-api:10.1
- [kuber-client:v3.3.5](https://www.npmjs.com/package/kuber-client/v/3.3.5)

##### Tested with
- hydra-node:0.22.4-d505ff119c4bc62f008b6fcff3416cffc3d6df5b


## v4.0.0-rc1 : Hydra Integration
This release introduces **kuber-hydra**, a dedicated module that adds full Hydra head
support to Kuber. The new module exposes a set of **command** and **query** APIs for
**committing**, **decommitting**, **closing**, **fan‑out**, **contesting**, and **querying** the state of a
Hydra head, along with a **transaction‑builder** helper and APIs.

**Note :** `kuber-hydra` executable additionally exposes all layer1 endpoints making it versatile for both hydra and l1 interaction.

##### DependsOn
- cardano-api:10.1

##### Tested with
- hydra-node:0.22.0-65b4c1201e7533d4269d42e2ca1c8b53f999454f

### Changes: kuber-hydra
- Added new module `kuber-hydra` with:
  - **Command endpoints** under `/api/hydra`:
    - **POST** /hydra/init
    - **POST** /hydra/abort
    - **POST** /hydra/commit
    - **POST** /hydra/decommit
    - **POST** /hydra/close
    - **POST** /hydra/contest
    - **POST** /hydra/fanout
    - **POST** /hydra/tx
    - **POST** /hydra/submit
  - **Query endpoints** under `/api/hydra/query`:
    - **GET** /hydra/query/utxo
    - **GET** /hydra/query/head
    - **GET** /hydra/query/protocol-parameters
    - **GET** /hydra/query/state
    - **GET** /hydra/query/commits
- Implemented a Hydra transaction‑builder that:
  - Selects inputs/outputs
  - Handles optional signing keys
  - Filters UTxOs by txin and address
- Updated Hydra‑specific documentation and added sequence diagrams illustrating
  typical Hydra head interactions.

## v3.1.2 : Upgrade cardano-api to 10.x

### Changes
  - Bump cardano-api version to 10.1


## v3.1.1 : Collateral Selection Fix

### Fixes
  - Collateral selection logic now prefers 5Ada inputs
  - Multiple collateral inputs if collateral is not sufficient with 1 utxo.

## v3.1.0 : Stable Conway Era Support
This stable release supports adds full support for new conway governance features.

##### DependsOn
- cardano-api:9.2.0.0

### Changes: kuber-server
- new endpoint `/api/v3/health` now returns nodes current tip and secondsSince last block was minted. If lastBlock was seen before 300 secs, status code will be `503`

### Changes: lib:kuber
- when not set, kuber will automatically fill in following field by querying ledger state
  - `proposal.deposit`
  - `proposal.previousGovActionId`
  - `proposal.executionUnits`
  - `certificates.deposit`

### Fixes
- Fix catchError function on Unhandled error
- Add exception handler on txSubmission
- Use FrameworkError explicitly to improve error handling
- Make Kontract instance of MonadError and Alternative
- Show proper error message for plutus error
- add ex-unit test
- Fix fromJson of proposal field
- fix utxoModal parsing problem

#### Known Issues:
-  **(lib:kuber)**  : `Kontract` will omit following fields when using `RemoteKuberConnection` :  **$.proposal[s]**, **$.votes[s]** or **$.certificate[s]**

#### Litmiations:
 - voting with script key is not supported


## v3.0.0-rc2 : Tx build bug fix , Add tests
- Fix Bug : Server got irresponsive after requesting `/api/v1/tx` with plutus included transaction
- Add tests to validate that the kuber apis are working via LocalNode Socket connection.

#### Known Issues:
- `Kontract` is not working via `RemoteKuberConnection`
- If node is at Babbage era when kuber-server starts, after node reaches Conway era, restart is required  to enable Conway features.
- `$.validtyStart` is broken and is ignored.

## v3.0.0-rc1 : Full Refactor and ConwayEra Support

### Changes on kuber-server
- Add new chain-query api-endpoints.
    * **GET** /api/v3/protocol-params
    * **GET** /api/v3/chain-point
    * **GET** /api/v3/utxo
    * **GET** /api/v3/system-start
    * **GET** /api/v3/genesis-params
- Update default healthcheck url in docker image. (`/api/v3/chain-point` is used for healthcheck )
- Server starts by querying NodeEra and enables fields based on `BabbageEra` or `ConwayEra`
- TxBuilder json now supports following new fields.
    * **$.proposal[s]** Conway Era Governance proposals.
    * **$.votes[s]** Conway Era votes.
    * **$.certificate[s]** Registration and dregistration certs only for Conway era. (Not available when node is running in babbage era).


#### Known Issues:
- If node is at Babbage era when kuber-server starts, after node reaches Conway era, restart is required  to enable Conway features.
- `$.validtyStart` is broken and is ignored.


### Changes on Kontract-example [WIP]
- Introduced new package to showcase usage of `Kontract`


### Changes on lib:kuber
- Update code comments for better haddock docs generation
- Implement both `ToJson` and `FromJson` for all the entities used in api
- Reorganize code and  introduction of  `Kontact` for offchain code.
- Support For ConwayEra **[BREAKING change ]**
- `TxBuilder`  is now parametrized on `era` suppporting `Babbage` and `Conway` eras, with `IsTxBuilderEra` constraint.
- Kuber Offchain code required Local Node Socket. **WIP** support running kuber code by connecting to kuber server
- Remove `ChainConnectInfo`and related classes.  Instead, use `LocalNodeConnectInfo CardanoMode` directly.

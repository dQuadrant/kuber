## v4.3.0 : cardano-api 12 and Cardano Node 11.2 Support
This release moves Kuber to `cardano-api` 12.

### Highlights
- Upgraded to `cardano-api ^>= 12.0`, `ouroboros-consensus ^>= 6.1` and `ouroboros-network ^>= 3.0`.
- Raised the default Cardano node image in `docker-compose.yml` to **cardano-node 11.2.4**.
- Fixed the votes of several voters, the reference scripts of mints and proposals, the metadata of minted tokens, and redeeming in a Hydra head.

### Platform and Compatibility
- Kuber now speaks node-to-client versions 23 and 24. It needs **cardano-node 10.7 or newer**.
- Tested with cardano-node 11.0.1 and 11.2.4.
- Kuber still builds Babbage and Conway transactions only. Guard scripts and Plutus V4 scripts are refused.
- `docker-compose up -d` starts Kuber again. The default network had a space in front of its name, and Kuber now starts again until the socket of the node exists.
- `cabal.project` no longer pins single Cardano packages. The package index dates decide the versions.

### API and Library Changes
- `txCertificate`, `txCertificate_` and `CertificateModal` take the `Certificate` type of `Cardano.Api.Experimental.Certificate`. cardano-api removed the old type.
- A transaction input index above 65535 is refused as invalid.
- Token `metadata` that a transaction cannot hold, such as `true`, `null` or `1.5`, is refused with `BadMetadata`. Before, it was left out.
- The JSON that the Haskell client writes for a mint has the metadata of a token next to its amount, where the server reads it.
- The JSON that the Haskell client writes for a proposal is the one that the server reads.
- The JSON that the Haskell client writes for a script input is the one that the server reads, too.
- Unknown names in `parameterUpdate` are refused with the name. Before, they were ignored.
- The same is true for `updateCommittee` and `newConstitution`.
- The Haskell client refuses unknown names in the protocol parameters, too.
- A proposal with two actions is refused.
- `Cardano.Kuber.Api` exports `txMints`, `TxMintData` and `TxMintingScriptSource`, to mint with token metadata or with a reference script.
- It also exports `txCollateral` and `txCollateralUtxo`, to choose the collateral, and `txPayToScriptWithDataInTx`, to put a datum into the transaction.
- The Haskell client reads all protocol parameters of the server. Before, `txFeePerByte` and others had the value 0.
- The Haskell client says why it cannot read a response of the server.
- New in the library: `executeRawTxBuilder` and `txBuilderSummary` in `Cardano.Kuber.Api`, and `timestampToSlotEither` in `Cardano.Kuber.Util`.
- The log has one short line for each transaction that is built: how many inputs, outputs and other parts the request has.
- The HTTP routes and fields are unchanged. Some error texts differ.

### Fixes
- Every voter in a transaction gets its own votes. Before, each voter got the votes of all voters.
- The voter of a vote can also have the name `key`.
- A mint or proposal with `"script": "txid#ix"` finds that script by itself. The UTxO is not needed in `referenceInputs` any more, and a Plutus script gets its collateral.
- The keys of a simple script that is given as `txid#ix` sign the mint if they are in `selections`, like those of an inline script.
- A UTxO that is only referenced is never spent to balance the transaction. It is the collateral only if the wallet has no other UTxO for it. To spend it as well, name it in `inputs`.
- Every `txid#ix` in `selections` can be spent. Before, only the last one was used.
- Several `collaterals` that are also in `selections` count only once as funds.
- The change of a transaction takes a UTxO with a datum or a script only if no other UTxO is enough.
- The `metadata` of a minted token is added to the transaction, below the policy id and the token name (CIP-25). Before, it was left out.
- The `metadata` of a minted token is added to the transaction, below the policy id and the token name (CIP-25). Before, it was left out. If the `metadata` of the transaction has the same field, its value is used.
- Long texts without spaces in `metadata` are split, too.
- A value of up to 64 bytes in hex (`0x...`) in `metadata` stays one value.
- A transaction that only gets a refund, such as a stake deregistration, takes a UTxO of the wallet as its input. Before, the build stopped with `TxBodyEmptyTxIns`.
- `/api/v1/time/toslot` answers a time before the chain start with an error message.
- The keys of a proposal are read in any spelling. Before, a proposal with `hardFork` instead of `hardfork` became an info action.
- `updateCommittee` takes the key `quorum`. The old spelling `qourum` still works.
- A proposal without a script can be in the same transaction as one with a script.
- A proposal that is given twice is refused with a clear message.
- `MinFeeB` and `MinFeeRefScriptCostPerByte` are read from given protocol parameters and from a parameter update proposal. Before, they were ignored.

### Hydra
- `POST /hydra/init` and `POST /hydra/fanout` report success with Hydra 2. Before, they answered with an error although the command worked.
- `GET /hydra/query/state` describes the state of a running fan-out.
- `GET /hydra/query/state` describes the state `Finalized` after the fan-out.
- kuber-hydra writes every line of its log at once.
- `GET /hydra/decommit` takes the UTxOs of one address at a time. UTxOs of different addresses are refused.
- If Hydra does not know a command, Kuber answers with the reason. Before, `POST /hydra/abort?wait=true` never got an answer from Hydra 2, which has no abort.
- A script UTxO in the head can be redeemed. Before, the build stopped with `Unknown scriptHash for Redeeming script`.
- A key in `inputs` spends the UTxOs of that key only. Before, every UTxO in the head became an input.
- Collaterals, reference inputs and reference scripts are looked up in the head.
- The fee of a transaction in the head counts `txFeeFixed` and `minFeeRefScriptCostPerByte` of the head.
- Devnet: the fee for reference scripts is 0 in the head, like the other fees.
- The devnet in `kuber-hydra/devnet` runs **cardano-node 11.2.4** and **Hydra 2.5.0** by default, at protocol version 11. Run `./reset-cluster.sh` for a fresh one.
- Its commits are in the head after a few seconds. `KUBER_VERSION` selects another version of `kuber-hydra`.
- Tested with Hydra 2.5.0.

### Quality
- Added the test suite `unit`, which builds transactions without a node. Run it with `cabal test unit`.

##### Libraries
- cardano-api:12.0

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

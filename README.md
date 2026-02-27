# Stacks DAO Toolkit

A comprehensive DAO governance toolkit built on the Stacks blockchain using Clarity smart contracts. This toolkit provides modular, composable contracts for building decentralized autonomous organizations.

## Contracts

### dao-core

Core DAO framework providing foundational infrastructure:

- DAO initialization with name and configuration parameters
- Member registration and management
- Role-based access control (admin, member, observer)
- Configurable parameters (voting period, quorum, pass threshold)
- Pause/unpause mechanism for emergency situations
- Upgrade address for future contract migration

### treasury-manager

Full-featured treasury management system:

- STX deposit and balance tracking
- Spending proposal creation and lifecycle
- Budget allocation by named category
- Multi-signature approval for large withdrawals (configurable threshold)
- Treasury statistics and reporting

### token-voting

Token-weighted voting system with advanced features:

- Proposal creation and weighted vote casting
- Voting power based on token balance
- Vote delegation to other addresses
- Optional quadratic voting mode
- Proposal execution after passing
- Per-user vote history tracking

### proposal-engine

Advanced proposal lifecycle management:

- Multiple proposal types: text, parameter, code, treasury
- Discussion period before voting begins
- Comment system for proposal discussions
- Amendment submission and acceptance
- Full lifecycle: draft -> discussion -> voting -> executed/rejected

### membership-nft

NFT-based membership system:

- SIP-009 compliant membership NFT minting
- Three membership tiers: contributor, core, founding
- Tier upgrades by authorized admins
- Revocable memberships
- Per-tier statistics and membership reporting

## Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Node.js (for running tests)

### Setup

```bash
git clone https://github.com/serayd61/stacks-dao-toolkit.git
cd stacks-dao-toolkit
clarinet check
```

### Running Tests

```bash
npm install
npm test
```

### Interactive Console

```bash
clarinet console
```

## Architecture

```
stacks-dao-toolkit/
  contracts/
    dao-core.clar           - Core DAO framework
    treasury-manager.clar   - Treasury management
    token-voting.clar       - Token-weighted voting
    proposal-engine.clar    - Proposal lifecycle
    membership-nft.clar     - NFT memberships
  tests/
    dao-core.test.ts
    treasury-manager.test.ts
    token-voting.test.ts
    proposal-engine.test.ts
    membership-nft.test.ts
  Clarinet.toml
  settings/
    Devnet.toml
    Testnet.toml
    Mainnet.toml
```

## Configuration

All contracts use Clarity version 2 with epoch 2.5. Settings can be adjusted in `Clarinet.toml`.

Key DAO parameters (configurable at initialization):

| Parameter       | Default | Description                            |
|-----------------|---------|----------------------------------------|
| voting-period   | 144     | Blocks for voting (approx 24 hours)    |
| quorum          | 20      | Minimum participation percentage       |
| pass-threshold  | 51      | Percentage needed to pass              |

## Error Codes

Each contract uses a unique error code range:

- dao-core: u100 - u107
- treasury-manager: u200 - u207
- token-voting: u300 - u309
- proposal-engine: u400 - u408
- membership-nft: u500 - u505

## License

MIT

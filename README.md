# Warda - Ward Budget DAO

A decentralized autonomous organization for local ward budget management where registered residents vote on budget proposals and fund allocations.

## Overview

Warda enables democratic budget decision-making at the ward level through blockchain governance. Residents register to participate, create budget proposals, vote on allocations, and execute approved funding decisions transparently.

## Features

- **Resident Registration**: Residents register with a ward and pay a registration fee
- **Proposal Creation**: Registered residents can create budget proposals
- **Democratic Voting**: Time-limited voting periods for all proposals
- **Automatic Execution**: Approved proposals can be executed to transfer funds
- **Ward Budget Tracking**: Separate budget allocations per ward
- **Admin Controls**: Contract owner can manage fees, voting periods, and ward budgets

## Contract Functions

### Public Functions

#### `register-resident`
```clarity
(register-resident (ward (string-ascii 50)))
```
Register as a resident in a specific ward. Requires payment of registration fee.

#### `create-proposal`
```clarity
(create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (amount uint) (recipient principal))
```
Create a new budget proposal. Only registered active residents can create proposals.

#### `vote-on-proposal`
```clarity
(vote-on-proposal (proposal-id uint) (vote-yes bool))
```
Vote on an active proposal. Each resident can vote once per proposal.

#### `finalize-proposal`
```clarity
(finalize-proposal (proposal-id uint))
```
Finalize voting results after voting period ends. Sets approval status based on majority vote.

#### `execute-proposal`
```clarity
(execute-proposal (proposal-id uint))
```
Execute an approved proposal by transferring funds to the recipient.

#### `fund-contract`
```clarity
(fund-contract)
```
Add STX funds to the contract for budget allocations.

### Admin Functions

#### `deactivate-resident`
```clarity
(deactivate-resident (resident principal))
```
Deactivate a resident (owner only).

#### `set-registration-fee`
```clarity
(set-registration-fee (new-fee uint))
```
Update the registration fee (owner only).

#### `set-voting-period`
```clarity
(set-voting-period (new-period uint))
```
Update the voting period in blocks (owner only).

#### `allocate-ward-budget`
```clarity
(allocate-ward-budget (ward (string-ascii 50)) (amount uint))
```
Set budget allocation for a specific ward (owner only).

### Read-Only Functions

- `get-resident`: Get resident information
- `get-proposal`: Get proposal details
- `get-vote`: Check how someone voted
- `get-ward-budget`: Get ward budget allocation
- `get-total-residents`: Total registered residents
- `get-contract-balance`: Contract STX balance
- `is-proposal-active`: Check if proposal voting is active
- `get-proposal-results`: Get voting results for a proposal
- `can-vote`: Check if resident can vote on proposal

## Usage Example

### 1. Register as a Resident
```clarity
(contract-call? .Warda register-resident "Downtown")
```

### 2. Create a Budget Proposal
```clarity
(contract-call? .Warda create-proposal 
  "Park Renovation"
  "Renovate Central Park playground equipment and add new benches"
  u50000000  ;; 50 STX
  'SP1234567890ABCDEF)
```

### 3. Vote on a Proposal
```clarity
(contract-call? .Warda vote-on-proposal u1 true)  ;; Vote yes on proposal 1
```

### 4. Finalize and Execute
```clarity
(contract-call? .Warda finalize-proposal u1)
(contract-call? .Warda execute-proposal u1)
```

## Configuration

- **Default Registration Fee**: 1 STX (1,000,000 microSTX)
- **Default Voting Period**: 1,440 blocks (approximately 10 days)
- **Proposal Approval**: Simple majority (yes votes > no votes)

## Error Codes

- `u100`: Owner only function
- `u101`: Not registered
- `u102`: Already registered
- `u103`: Proposal not found
- `u104`: Voting period ended
- `u105`: Already voted
- `u106`: Insufficient contract funds
- `u107`: Proposal not approved
- `u108`: Proposal already executed
- `u109`: Voting still active

## Development

### Requirements
- Clarinet CLI
- Stacks blockchain access

### Testing
```bash
clarinet test
```

### Deployment
```bash
clarinet deploy
```

## Security Considerations

- Only registered active residents can vote
- Each resident can vote once per proposal
- Contract owner has administrative privileges
- Registration fees prevent spam
- Time-limited voting periods ensure timely decisions
- Funds are held in contract until proposals are executed

## License

MIT License

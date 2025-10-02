# 🏛️ Digital Power of Attorney Smart Contract

A Clarity smart contract that allows users to grant limited authority to another wallet address to act on their behalf within specific spending limits and time constraints.

## 🚀 Features

- **Grant Power of Attorney** 📝 - Authorize another wallet to act on your behalf
- **Spending Limits** 💰 - Set maximum spending amounts for attorneys
- **Time-based Expiry** ⏰ - Automatically expire attorney powers after specified blocks
- **Revocation** ❌ - Revoke attorney powers at any time
- **Action Tracking** 📊 - Track all actions performed by attorneys
- **Limit Updates** 🔄 - Update spending limits and extend expiry times

## 📋 Core Functions

### For Grantors (Principal Holders)

#### `grant-power-of-attorney`
```clarity
(grant-power-of-attorney attorney spending-limit duration-blocks)
```
Grant authority to another wallet with spending limit and duration.

#### `revoke-power-of-attorney`
```clarity
(revoke-power-of-attorney attorney)
```
Immediately revoke all powers from an attorney.

#### `update-spending-limit`
```clarity
(update-spending-limit attorney new-limit)
```
Update the spending limit for an active attorney.

#### `extend-expiry`
```clarity
(extend-expiry attorney additional-blocks)
```
Extend the expiry time for an attorney's powers.

### For Attorneys (Authorized Agents)

#### `attorney-transfer`
```clarity
(attorney-transfer grantor recipient amount)
```
Transfer STX from grantor's wallet to recipient within limits.

#### `attorney-contract-call`
```clarity
(attorney-contract-call grantor contract-address function-name amount)
```
Execute contract calls on behalf of the grantor.

### Read-Only Functions

#### `get-attorney-info`
```clarity
(get-attorney-info grantor attorney)
```
Get complete information about an attorney relationship.

#### `is-attorney-active`
```clarity
(is-attorney-active grantor attorney)
```
Check if an attorney currently has active powers.

#### `get-remaining-limit`
```clarity
(get-remaining-limit grantor attorney)
```
Get the remaining spending limit for an attorney.

#### `get-expiry-block`
```clarity
(get-expiry-block grantor attorney)
```
Get the block height when attorney powers expire.

#### `get-action-info`
```clarity
(get-action-info attorney action-id)
```
Get details about a specific action performed by an attorney.

## 🛠️ Usage Examples

### Grant Power of Attorney
```clarity
;; Grant 1000 STX spending limit for 1000 blocks
(contract-call? .digital-power-of-attorney grant-power-of-attorney 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7 u1000000000 u1000)
```

### Attorney Transfer
```clarity
;; Transfer 100 STX on behalf of grantor
(contract-call? .digital-power-of-attorney attorney-transfer 'SP1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7 u100000000)
```

### Check Attorney Status
```clarity
;; Check if attorney is active
(contract-call? .digital-power-of-attorney is-attorney-active 'SP1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

## 🔒 Security Features

- **Self-appointment prevention** - Cannot appoint yourself as attorney
- **Automatic expiry** - Powers automatically expire after specified blocks
- **Spending limits** - Attorneys cannot exceed granted spending limits
- **Action logging** - All attorney actions are permanently recorded
- **Grantor control** - Only grantors can modify or revoke attorney powers

## 🏗️ Development

### Prerequisites
- Clarinet CLI installed
- Stacks blockchain development environment

### Testing
```bash
clarinet test
```

### Deployment
```bash
clarinet deploy
```

## 📊 Error Codes

- `u401` - ERR_UNAUTHORIZED: Caller not authorized
- `u402` - ERR_INVALID_PRINCIPAL: Invalid principal address
- `u403` - ERR_INVALID_AMOUNT: Invalid amount specified
- `u404` - ERR_INVALID_EXPIRY: Invalid expiry time
- `u405` - ERR_ATTORNEY_NOT_FOUND: Attorney relationship not found
- `u406` - ERR_ATTORNEY_EXPIRED: Attorney powers have expired
- `u407` - ERR_INSUFFICIENT_LIMIT: Insufficient spending limit
- `u408` - ERR_ALREADY_EXISTS: Attorney relationship already exists
- `u409` - ERR_SELF_APPOINTMENT: Cannot appoint yourself as attorney

## 📄 License

This project is licensed under the MIT License.

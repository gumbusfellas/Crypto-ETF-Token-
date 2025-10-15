# 🏦 Crypto ETF Token

A decentralized basket token smart contract that allows users to mint and redeem tokens representing a diversified portfolio of crypto assets.

## 🌟 Features

- 🪙 **Basket Token Mechanics**: Create diversified crypto portfolios as a single token
- ⚖️ **Weighted Composition**: Configure custom weights for each underlying asset
- 🔄 **Mint & Redeem**: Seamlessly convert between underlying assets and ETF tokens
- 👑 **Admin Controls**: Manage basket composition and contract parameters
- 💰 **Management Fees**: Built-in fee collection mechanism
- 🔒 **Security**: Owner-only functions and comprehensive error handling

## 📋 Contract Overview

The Crypto ETF Token contract enables the creation of a basket token representing multiple underlying crypto assets. Users can mint ETF tokens by depositing underlying assets in the correct proportions, and redeem ETF tokens to receive the underlying assets back.

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Basic understanding of Clarity smart contracts

### Installation

1. Clone the repository
2. Navigate to the project directory
3. Run `clarinet console` to interact with the contract

## 🔧 Contract Functions

### 📖 Read-Only Functions

- `get-name()` - Returns the token name
- `get-symbol()` - Returns the token symbol (CETF)
- `get-decimals()` - Returns token decimals (6)
- `get-balance(principal)` - Get user's ETF token balance
- `get-total-supply()` - Get total ETF token supply
- `get-basket-token(uint)` - Get basket token information
- `get-basket-count()` - Get total number of basket tokens
- `get-total-weight()` - Get total weight of all basket tokens
- `get-user-deposit(principal, uint)` - Get user's deposit for specific token
- `get-management-fee()` - Get current management fee
- `get-min-mint-amount()` - Get minimum mint amount
- `is-contract-active()` - Check if contract is active

### ✏️ Public Functions

#### 👨‍💼 Admin Functions

- `add-basket-token(principal, uint)` - Add a new token to the basket
- `remove-basket-token(uint)` - Remove a token from the basket
- `set-management-fee(uint)` - Set management fee (max 1000 basis points)
- `set-min-mint-amount(uint)` - Set minimum mint amount
- `set-contract-active(bool)` - Enable/disable contract
- `collect-fees()` - Collect management fees

#### 🔄 User Functions

- `mint-etf(list)` - Mint ETF tokens by depositing underlying assets
- `redeem-etf(uint)` - Redeem ETF tokens for underlying assets
- `transfer(uint, principal, principal, memo)` - Transfer ETF tokens

## 💡 Usage Examples

### Adding Tokens to Basket

```clarity
;; Add STX token with weight 5000 (50%)
(contract-call? .crypto-etf-token add-basket-token 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.stx-token u5000)

;; Add another token with weight 3000 (30%)
(contract-call? .crypto-etf-token add-basket-token 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.btc-token u3000)
```

### Minting ETF Tokens

```clarity
;; Mint ETF tokens by depositing amounts for each basket token
(contract-call? .crypto-etf-token mint-etf (list u1000000 u500000 u0 u0 u0 u0 u0 u0 u0 u0))
```

### Redeeming ETF Tokens

```clarity
;; Redeem 1,000,000 micro-ETF tokens
(contract-call? .crypto-etf-token redeem-etf u1000000)
```

### Transferring ETF Tokens

```clarity
;; Transfer 500,000 micro-ETF tokens to another address
(contract-call? .crypto-etf-token transfer u500000 tx-sender 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM none)
```

## 🎯 Key Concepts

### Basket Composition
- Each basket token has a **weight** that determines its proportion in the ETF
- Weights are additive (e.g., weights of 5000 and 3000 = 80% and 20% respectively)
- Only **active** tokens participate in minting/redemption

### Minting Process
1. User specifies amounts for each basket token
2. Contract calculates corresponding ETF token amount
3. User deposits are recorded in the contract
4. ETF tokens are minted to the user

### Redemption Process
1. User specifies ETF token amount to redeem
2. Contract burns the ETF tokens
3. User receives proportional amounts of underlying assets
4. Deposits are reduced accordingly

## 🛡️ Security Features

- **Owner-only functions**: Critical functions restricted to contract owner
- **Input validation**: All inputs validated for correctness
- **Balance checks**: Ensures sufficient balances before operations
- **Error handling**: Comprehensive error codes and messages
- **Active state control**: Contract can be paused if needed

## 🔢 Constants & Error Codes

### Error Codes
- `u100` - Owner only
- `u101` - Not token owner
- `u102` - Insufficient balance
- `u103` - Invalid amount
- `u104` - Mint failed
- `u105` - Burn failed
- `u106` - Transfer failed
- `u107` - Invalid token
- `u108` - Basket empty
- `u109` - Invalid ratio
- `u110` - Calculation overflow

## 🧪 Testing

Run the test suite with:
```bash
clarinet test
```

## 📊 Management

### Fee Structure
- Management fees are collected as additional ETF tokens minted to the owner
- Fees are calculated as basis points (1/10000) of total supply
- Default fee: 50 basis points (0.5%)

### Minimum Amounts
- Minimum mint amount prevents dust attacks
- Default: 1,000,000 micro-tokens

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests for new functionality
5. Submit a pull request

## 📜 License

This project is licensed under the MIT License.

## ⚠️ Disclaimer

This contract is for educational purposes. Always conduct thorough testing and auditing before deploying to mainnet.

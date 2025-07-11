# Autonft

# 🚗 AutoNFT - Vehicle Ownership NFT Contract

A Clarity smart contract for managing vehicle ownership through NFTs on the Stacks blockchain. This contract enables secure vehicle registration, ownership transfer, and marketplace functionality.

## 🌟 Features

- 🔐 **Secure Vehicle Registration**: Register vehicles with VIN, make, model, year, color, and mileage
- 🔄 **Ownership Transfer**: Transfer vehicle ownership between parties
- 🏪 **Marketplace**: List vehicles for sale and purchase them directly
- 📋 **Ownership History**: Track complete ownership history for each vehicle
- ✅ **Ownership Verification**: Verify current vehicle ownership
- 🏢 **Authorized Dealers**: Manage authorized dealer network
- 📊 **Mileage Updates**: Update vehicle mileage by current owner

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

```bash
clarinet new my-autonft-project
cd my-autonft-project
```

Replace the contents of `contracts/Autonft.clar` with the provided contract code.

## 📖 Usage

### Register a Vehicle

```clarity
(contract-call? .Autonft register-vehicle 
  "1HGBH41JXMN109186" 
  "Honda" 
  "Civic" 
  u2020 
  "Blue" 
  u25000)
```

### Transfer Vehicle Ownership

```clarity
(contract-call? .Autonft transfer-vehicle u1 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
```

### List Vehicle for Sale

```clarity
(contract-call? .Autonft list-vehicle-for-sale u1 u1000000)
```

### Buy a Vehicle

```clarity
(contract-call? .Autonft buy-vehicle u1)
```

### Update Vehicle Mileage

```clarity
(contract-call? .Autonft update-mileage u1 u30000)
```

## 🔍 Read-Only Functions

### Get Vehicle Data

```clarity
(contract-call? .Autonft get-vehicle-data u1)
```

### Verify Ownership

```clarity
(contract-call? .Autonft verify-ownership u1 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
```

### Get Vehicle by VIN

```clarity
(contract-call? .Autonft get-vehicle-by-vin "1HGBH41JXMN109186")
```

### Get Ownership History

```clarity
(contract-call? .Autonft get-vehicle-history u1)
```

## 🧪 Testing

Run the test suite:

```bash
clarinet test
```

Deploy to local testnet:

```bash
clarinet integrate
```

## 🏗️ Contract Architecture

- **NFT Standard**: Implements the SIP-009 NFT trait
- **Vehicle Data**: Stores comprehensive vehicle information
- **History Tracking**: Maintains ownership transfer history
- **Marketplace**: Built-in buying/selling functionality
- **Access Control**: Owner-only functions and authorized dealers

## 🔒 Security Features

- VIN uniqueness validation
- Owner-only operations
- Price validation for listings
- Balance checks for purchases
- Authorized dealer management

## 📝 Error Codes

- `u100`: Owner only operation
- `u101`: Not token owner
- `u102`: Listing not found
- `u103`: Insufficient funds
- `u104`: Vehicle not found
- `u105`: Vehicle already registered
- `u106`: Invalid price

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Add tests
5. Submit a pull request



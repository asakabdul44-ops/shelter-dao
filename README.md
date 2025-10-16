
## Overview

ShelterDAO is a blockchain-based system for distributing tokenized food and shelter assistance to homeless individuals. The system provides a transparent, efficient, and secure way to manage aid distribution while preventing fraud and ensuring resources reach those who need them most.

## System Architecture

### Core Components

1. **Shelter Tokens Contract** - Manages the tokenization of aid resources
2. **Aid Distribution Contract** - Handles the distribution logic and beneficiary management

### Key Features

- **Tokenized Aid Resources**: Food and shelter assistance are represented as fungible tokens
- **Beneficiary Registration**: Secure registration system for aid recipients
- **Distribution Management**: Automated distribution with daily/weekly limits
- **Transparency**: All transactions are recorded on the blockchain
- **Anti-Fraud**: Built-in mechanisms to prevent double-claiming and abuse

## Smart Contracts

### 1. Shelter Tokens (`shelter-tokens.clar`)

This contract manages the creation and transfer of aid tokens representing food and shelter resources.

**Key Functions:**
- `mint-tokens`: Create new aid tokens (admin only)
- `transfer-tokens`: Transfer tokens between addresses
- `get-balance`: Check token balance for an address
- `burn-tokens`: Remove tokens from circulation

### 2. Aid Distribution (`aid-distribution.clar`)

This contract handles the distribution of aid tokens to registered beneficiaries.

**Key Functions:**
- `register-beneficiary`: Register a new aid recipient
- `distribute-aid`: Distribute tokens to beneficiaries
- `claim-aid`: Allow beneficiaries to claim their allocated aid
- `set-distribution-limits`: Configure daily/weekly distribution limits
- `get-beneficiary-info`: Retrieve beneficiary information

## Token Economics

### Token Types
- **FOOD_TOKEN**: Represents meals or food assistance
- **SHELTER_TOKEN**: Represents shelter nights or accommodation

### Distribution Limits
- Daily limit per beneficiary: 3 FOOD_TOKEN, 1 SHELTER_TOKEN
- Weekly limit per beneficiary: 21 FOOD_TOKEN, 7 SHELTER_TOKEN

## Usage Workflow

1. **Admin Setup**: Deploy contracts and mint initial token supply
2. **Beneficiary Registration**: Homeless individuals register with the system
3. **Aid Distribution**: Authorized distributors allocate tokens to beneficiaries
4. **Token Redemption**: Beneficiaries redeem tokens for actual food/shelter
5. **Reporting**: Track distribution statistics and impact metrics

## Security Features

- **Role-based Access Control**: Different permissions for admins, distributors, and beneficiaries
- **Rate Limiting**: Prevents abuse through daily/weekly claim limits
- **Audit Trail**: Complete transaction history for accountability
- **Emergency Controls**: Ability to pause distributions in case of issues

## Installation & Setup

1. Clone this repository
2. Install Clarinet: https://docs.hiro.so/clarinet
3. Run `clarinet check` to validate contracts
4. Run `clarinet test` to execute test suites

## Testing

The project includes comprehensive test suites for both contracts covering:
- Token minting and transfers
- Beneficiary registration and verification
- Distribution logic and limits
- Error handling and edge cases

## Contributing

This project aims to provide transparent and efficient aid distribution. Contributions are welcome to improve the system's effectiveness and reach.

## License

Open source - designed for humanitarian use.

## Contact

For questions about implementation or partnership opportunities, please open an issue in this repository.

---

*Built with Clarity on Stacks blockchain for maximum transparency and security.*
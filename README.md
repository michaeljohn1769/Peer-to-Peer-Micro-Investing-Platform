# 🚀 Peer-to-Peer Micro-Investing Platform

A decentralized micro-investing platform built on Stacks blockchain that enables individuals to invest small amounts into other users' businesses or ideas. Smart contracts handle milestones, repayments, and dividend distributions automatically.

## 🌟 Features

- 💰 **Campaign Creation**: Entrepreneurs can create funding campaigns with target amounts and dividend rates
- 🤝 **Micro-Investing**: Users can invest small amounts (micro-investments) into campaigns
- 🎯 **Milestone System**: Campaign creators can set milestones that require investor approval
- 📊 **Dividend Distribution**: Automatic dividend payments based on investment amounts and rates
- 🔄 **Refund Mechanism**: Automatic refunds if campaigns don't reach their targets
- 🗳️ **Voting System**: Investors vote on milestone completion
- 📈 **Investment Tracking**: Complete transparency of all investments and returns

## 🛠️ Contract Functions

### Public Functions

#### Campaign Management
- `create-campaign` - Create a new investment campaign
- `invest` - Invest STX tokens into a campaign
- `withdraw-funds` - Campaign creator withdraws raised funds (after target reached)
- `refund-investment` - Get refund if campaign fails to reach target

#### Milestone System
- `create-milestone` - Create milestones for campaign progress
- `vote-milestone` - Investors vote on milestone completion

#### Dividend System
- `claim-dividend` - Claim dividend payments based on investment

### Read-Only Functions
- `get-campaign` - Get campaign details
- `get-investment` - Get specific investment details
- `get-milestone` - Get milestone information
- `get-campaign-investors` - List all investors in a campaign
- `get-user-investments` - Get all investments by a user
- `calculate-potential-dividend` - Calculate claimable dividends

## 🚀 Usage Examples

### Creating a Campaign
```clarity
(contract-call? .peer-to-peer-micro-investing create-campaign 
  "Tech Startup" 
  "Revolutionary AI platform" 
  u1000000 
  u1000 
  u50 
  u5000)
```

### Making an Investment
```clarity
(contract-call? .peer-to-peer-micro-investing invest u1 u10000)
```

### Creating a Milestone
```clarity
(contract-call? .peer-to-peer-micro-investing create-milestone 
  u1 
  "MVP Development Complete" 
  u25)
```

### Claiming Dividends
```clarity
(contract-call? .peer-to-peer-micro-investing claim-dividend u1)
```

## 📋 Error Codes


EscroCard is a Clarity smart contract that implements an escrow‑backed “credit card.” Users pre‑fund an escrow held by the contract, then merchants place authorization holds and later capture funds against those holds. This design helps prevent fraud and overspending because funds must be locked before capture, and daily spend limits can be enforced on‑chain.

Key properties:
- No cross‑contract calls or trait usage
- Single .clar contract
- Uses only native STX transfers (stx-transfer?)
- Clean, minimal implementation focused on core flows

## Concepts

- Account: Owned by a principal. Tracks available and locked STX, a credit limit, and daily spend controls.
- Merchant: A principal approved by the admin. Only approved merchants can place holds and capture funds.
- Hold: A pending authorization that locks a specific amount from an account’s available balance until it’s captured or released.

## Roles

- Admin: Deploying principal; can approve/revoke merchants and pause/unpause the contract.
- Account Owner: Creates an account, deposits STX, configures limits and optional merchant restrictions, and can withdraw unlocked STX.
- Merchant: Approved principal that can place holds for a given owner, then capture or release those holds.

## Core Flows

1) Account setup
- create-account: Initializes an account with a credit limit and default daily limit.
- deposit: User deposits STX into the contract escrow to increase available funds.

2) Spending control
- place-hold: An approved merchant locks funds on an owner’s account (does not transfer STX yet).
- capture-hold: Merchant transfers part or all of the held amount to itself, releasing any remainder.
- release-hold: Merchant or owner cancels a hold; locked funds return to available.

3) Limits and safety
- Daily spend limits: Captures enforce daily limits by tracking spent amounts per day (approximate day derived from block height).
- Credit limit: place-hold ensures requested amount fits within the account credit limit and available funds.
- Pausing: Admin can pause sensitive functions in emergencies.

## Public Functions (selected)
- create-account (credit-limit)
- deactivate-account
- deposit (amount)
- withdraw (amount)
- set-daily-limit (limit)
- set-restrict-merchants (flag)
- set-allowed-merchant (merchant, allowed)
- place-hold (owner, amount)
- capture-hold (hold-id, amount)
- release-hold (hold-id)

## Read‑Only Views (selected)
- get-account (owner)
- get-available (owner)
- get-locked (owner)
- get-hold (id)
- is-merchant-approved (merchant)

## Development

Prereqs: Clarinet.

Commands:
- Create project: echo "y" | clarinet new escrocard
- Create contract: clarinet contract new escro-card
- Check contracts: clarinet check

## Testing and Safety Notes
This reference implements simple on‑chain controls for holds and captures. It is not audited and should be reviewed and tested thoroughly before mainnet deployment. Use at your own risk.

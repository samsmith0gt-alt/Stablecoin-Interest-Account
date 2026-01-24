🛡️ Bitcoin-Backed STX Escrow MVP
Unlocking secure, trustless trades on Stacks! 🚀

This MVP implements a non-custodial Smart Escrow contract using Clarity. It secures STX tokens until delivery is confirmed or a specific time limit expires, ensuring safety for both buyers and sellers. An arbiter can step in if things get messy! ⚖️

✨ Features
🔒 Secure Deposits: Buyer deposit STX into the contract safely.
✅ Conditional Release: Funds are only released when the Buyer confirms receipt.
⏳ Auto-Timeout: If the Buyer ghosts 👻, the Seller can claim funds after the timeout.
⚖️ Dispute Resolution: A 2-of-3 multisig-style voting system (Buyer, Seller, Arbiter) resolves conflicts.
📝 Transparent State: Full visibility into escrow status, participants, and remaining time.
🛠️ Usage Flow
Create Escrow: Buyer calls create-escrow with Seller, Arbiter, Amount, and Timeout.
Deposit: (Happens atomically during creation).
Happy Path: Buyer calls confirm-delivery -> 💸 Seller gets paid.
Timeout Path: Time passes > Timeout Height -> Seller calls claim-timeout -> 💸 Seller gets paid.
Dispute Path:
Buyer calls request-refund.
Status flips to DISPUTED.
Buyer, Seller, and Arbiter vote via vote-on-dispute.
First outcome with 2 votes wins! (Refund ↩️ or Release 💸).

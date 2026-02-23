# InfluenceRep

Influencer authenticity oracle with follower verification and on-chain engagement transparency metrics, built on the Stacks blockchain in Clarity.

---

## Description

InfluenceRep provides a decentralized reputation layer for social media influencers. Trusted oracle nodes submit off-chain engagement snapshots on-chain, where a weighted algorithm computes an immutable authenticity score. Followers can attest their organic relationship directly on-chain, and any participant may dispute a report by posting a stake — creating economic incentives for data accuracy.

---

## Features

- **Oracle registry** — Oracles stake STX to participate; misbehaving oracles can be slashed.
- **Influencer profiles** — Stores follower counts, bot ratios, engagement metrics, and authenticity scores per principal.
- **Weighted authenticity scoring** — Score (0–1000) derived from authentic-follower ratio (40%), engagement rate (30%), bot-ratio penalty (20%), and oracle accuracy bonus (10%).
- **Tiered reputation** — Scores map to UNRANKED / BRONZE / SILVER / GOLD / PLATINUM tiers.
- **Engagement reports** — Oracles submit full metric snapshots; a cooldown of ~144 blocks (~1 day) prevents spam updates.
- **On-chain follower verification** — Any principal except the influencer themselves can attest as an organic follower.
- **Dispute system** — Anyone may challenge a report by staking 0.5 STX; the contract owner adjudicates and either penalises the oracle or dismisses the challenge.
- **Verification badges** — Contract owner can grant or revoke a verified badge and flag suspicious accounts.
- **Treasury** — Report rewards and forfeited dispute stakes accumulate in a treasury withdrawable by the owner.

---

## Supported Platforms

| Constant            | ID | Name      |
|---------------------|----|-----------|
| PLATFORM-TWITTER    | 1  | Twitter   |
| PLATFORM-INSTAGRAM  | 2  | Instagram |
| PLATFORM-TIKTOK     | 3  | TikTok    |
| PLATFORM-YOUTUBE    | 4  | YouTube   |
| PLATFORM-TWITCH     | 5  | Twitch    |

---

## Economic Parameters

| Parameter            | Value         | Description                        |
|----------------------|---------------|------------------------------------|
| MIN-ORACLE-STAKE     | 1,000,000 uSTX | Minimum stake to register as oracle |
| DISPUTE-STAKE        | 500,000 uSTX  | Stake required to open a dispute   |
| ORACLE-REPORT-REWARD | 100,000 uSTX  | Reward paid per accepted report    |
| UPDATE-COOLDOWN      | 144 blocks    | Minimum blocks between report updates |

---

## Contract Functions

### Admin

#### `set-paused`
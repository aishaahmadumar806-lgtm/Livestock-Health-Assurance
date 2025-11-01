# Pull request details

## Summary
This PR introduces two self-contained Clarity contracts for a minimal livestock health assurance prototype. It includes a registry for biometric anomaly windows and a parametric trigger that records payouts when thresholds are met, all without cross-contract calls or traits.

## What’s included
- biometric-oracle: reporter management, window submissions, and queries.
- threshold-trigger: configurable threshold/window, observation proposals, payout ledger, and query helpers.
- Documentation: README and PR details.
- Project scaffolding via Clarinet with package.json and Clarinet.toml.

## Rationale
- Transparent, deterministic logic for parametric triggers.
- Separation of concerns: data reporting vs. trigger logic.
- Simplicity for audit and iteration; no external dependencies or traits.

## How to test
- clarinet check
- (Optional) Extend tests in tests/*.test.ts for custom scenarios.

## Risks and limitations
- No asset transfers; payouts are recorded as events and storage entries.
- Observations and windows rely on off-chain pipelines to compute counts.
- Owner-guarded configuration; ensure bootstrap is executed once.

## Checklist
- [x] Two .clar contracts with clean syntax
- [x] No cross-contract calls or trait usage
- [x] Contracts pass clarinet check
- [x] README and PR details added

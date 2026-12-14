# Before public release

- [ ] Review the complete official software agreement and approve its use for the interface. PDF supplied for this change contains only a visible scroll excerpt.
- [ ] Decide whether research-use eligibility is limited to .org/.gov/.edu organizations and how eligibility is checked. Current code records research affirmation; it does not enforce email domains.
- [ ] Run SQL migration on test database; verify transaction engines, permissions, complete new account initialization and profile records.
- [ ] Run preflight and R tests in the actual R/Fam3PRO environment.
- [ ] Test email code delivery, expiry, resend limits and existing account recovery. Configure cross-session/server rate limits.
- [ ] Compare fixed local/server risk outputs under matching package/database versions.
- [ ] Agree on noncarrier reference vs SEER population comparison. Current dashed curve is explicitly a matched noncarrier model calculation.
- [ ] Finalize whether/how to choose default cancers (increased risk, absolute threshold, horizon). Current default retains all applicable finite estimates.
- [ ] Confirm WNH display label against the database dictionary.
- [ ] Review handling of prior cancer in source code and user wording. Current UI does not equate NA with zero or claim to predict recurrence.
- [ ] Resolve package surgery issue separately before enabling surgery-adjusted estimates; none are included in this release.
- [ ] Complete ASK2ME comparison before claiming equivalence.
- [ ] Approve public announcement/link from ASK2ME. No deployment or announcement has been performed.

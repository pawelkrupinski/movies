# Answer snapshot stage 4b step 11: a take's parts in rounds of their own (dropped)

Tried 2026-12-04 on branch `snapshot-4b11` (kept as the tag `experiment/snapshot-4b-step11`, 0d4b41b2c7). The step
decided a take's synopsis, broadcast and catalogue parts over held answers, each part in rounds of its own. It added
`HeldAnswers.apart` and an immutable `Holding` threaded through parts, plus `holdTogether` and `AgreementTakes.Once`.

**Dropped under the owner's 2026-12-04 rules** ("purity only if things are made simpler"; "simplicity first"):

- Production lines went +306 / -220, a net +86. The step added four new concepts and a second round loop beside
  `HeldAnswers.rounds`.
- A DE quiet agreement tick went from 24.7 to 27.3 MB (+10%, `AgreementSearchFilingCost`).
- The gain was the removal of `AgreementEvidence.knownNodesOf` and `UnknownNoting` (18 lines). That gain returns in the
  plan's one-round-engine step as a key read by the single round API, with no per-part rounds.

See `docs/design/resolver-answer-snapshot.md`, section 7.

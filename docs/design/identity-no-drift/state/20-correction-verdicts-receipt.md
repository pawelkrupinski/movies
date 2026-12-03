# 20. Correction verdicts' receipt

- **Where:** `AgreementCorrections`
- **Verdict:** **(b) fixed**

The receipt held family reads and asked ids, but not the TMDB records or candidates it reads. Every TMDB and venue read now goes into `StoredVerdict.reads` through the one seam (`Noting`, `receipting`; since 2026-12-03 the keys a correction reads in rounds, `HeldLookups`), and a filing of one decides the correction again. Spec: `AgreementCorrectionSpec` "be decided again when a TMDB record it read is filed again".

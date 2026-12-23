# 0019. A multi's assembled feature metadata keeps only the columns its samples agree on

- **Status:** Accepted
- **Date:** 2026-12-22
- **Supersedes:** —
- **Superseded by:** —

## Context

A `giottoMulti` with no stored feature metadata assembles it from its samples on
read. adr/0010 kept the earlier rule for that: columns are unioned with `NA`, and
for a feature several samples share, the first sample's row wins.

Readers write only `feat_ID`, so any other column a sample carries is one of two
things. An annotation (a biotype, a gene category) describes the feature and reads
the same in every sample. A per-sample result (a sample's own `hvf`, `nr_cells`,
`mean_expr`) describes that sample's expression space, and differs between samples.
Under first-sample-wins the second kind came through unmarked: two samples with
different HVF selections gave a multi whose `hvf` column was exactly sample 1's, and
`runPCA(mg)`, which defaults to `feats_to_use = "hvf"`, would select on it.

Annotations can also be added on the multi itself, as joint feature metadata, so
dropping a sample column does not leave a user without a way to annotate.

## Decision

Assembly carries a sample column only when every contributing sample has it and
the samples agree on its value for every feature they share. Anything else is left
out. A feature only one sample has, under an outer join, takes that sample's value.

## Consequences

- A per-sample result no longer reaches the joint space; a verb that needs one on
  the multi (`runPCA(mg)` with `"hvf"`) errors until it is computed on the multi.
- Reads stay silent, as adr/0010 requires: a dropped column is absent, not
  reported.
- Two identical copies of one sample agree on everything, results included, and
  carry them. That is true of them, so it is left alone.
- Agreement is exact equality per feature. A numeric annotation computed slightly
  differently per sample is dropped; it can be added on the multi instead.
- Stored joint feature metadata is unaffected: it shadows assembly as before.

## Alternatives considered

- **Keep first-sample-wins, documented** — the failure is silent and lands in the
  default `runPCA()` path.
- **Carry no sample columns at all** — also drops annotations that are true
  everywhere.
- **Carry every column with a per-sample suffix (`hvf_a`, `hvf_b`)** — keeps the
  values but invites the same misuse under another name, and multiplies columns with
  the sample count.
- **Tag result columns at write time and drop tagged ones** — needs every verb that
  writes feature metadata to cooperate; agreement tells the two kinds apart from the
  data alone.

## References

- `R/gmulti.R`: `.gm_agreed_feat_columns()`, `.gm_assemble_feat_metadata()`.
- adr/0010, *Consequences*: "Conflicting per-feature annotations across samples
  still resolve first child wins".
- `tests/testthat/test-gmulti.R`: "feature metadata carries only the columns its
  samples agree on".

# 0013. The analysis verbs' object-level methods take `key =`; slot-specific copies of a verb retire

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

The analysis verbs reach a `giotto` in two ways. `clusterData()` and
`createNetwork()` have object-level methods; processing goes through
`processExpression()`, a separate exported function that fetches an `exprObj`,
calls `processData()` and sets the result, while GiottoClass already defines
`processData(<giotto>, spatialSmoothParam)`. Giotto's `processData()` docs call
itself the matrix-level generic and point to `processExpression()` for the
object; GiottoClass's generic says no methods are exported from it, which is no
longer true.

Each object-level method picks its input with its own arguments, and accepts and
ignores the ones that do not apply to the chosen input:

| method | selector |
|---|---|
| `clusterData(<gAny>, BlusterParam)` | `what =` plus `expression_values`, `dim_reduction_*`, `spat_enr_name` |
| `clusterData(<gAny>, NNClusParam)` | `nn_network_to_use`, `network_name` |
| `createNetwork(<giotto>, NNNetworkParam)` | `space = c("expression", "spatial")` plus `dim_reduction_*`, `spat_loc_name` |
| `processExpression()` | `expression_values` |

`createNetwork()`'s `space` picks a kind of input, while every reader uses
`space` for a coordinate frame (adr/0006).

## Decision

- Each verb's object-level method takes one selector, `key =`, naming its
  **primary input**: the subobject it transforms, clusters or builds from. It is
  the same argument, and takes the same `gkey`, as `getGiotto()` (adr/0012), and
  defaults to `NULL`, resolved in the body to the method's current default input,
  so no call changes what it reads: for example expression `raw` for
  normalization, normalized expression for `clusterData(<gAny>, BlusterParam)`,
  `sNN.pca` for graph clustering, `pca` for a kNN.
- A verb that also reads other subobjects keeps a named argument for each
  (`network =`, `groups =`), and each accepts a key.
- The existing selector arguments are the key's name params (adr/0012:
  `expression_values`, `dim_reduction_name`, `network_name`, ...) and stay.
  Given beside `key`, they refine it field by field: a key may be stale, and is
  a template the call refines, as with `getGiotto()`. One naming another slot
  than the key's replaces the key with that slot's default before refining
  it. `createNetwork()`'s `space` names a kind of input rather than a field,
  and is deprecated, which leaves `space` meaning a frame everywhere.
- `processData(<gAny>, processParam)` takes over from `processExpression()`,
  which is deprecated. Named workflow wrappers (`normalizeGiotto()`,
  `doLeidenCluster()`) stay, as thin layers over the verbs.
- `view`, `space` and `samples` stay read-time settings beside `key` where a verb
  reads; nothing that writes an artifact takes them (adr/0006).

## Consequences

- A key built for one call can be passed to any other verb or to `getGiotto()`.
- Every object-level verb method gains the same signature shape: `key`
  beside the name params it already had, which keep their meaning.
- `processData()` is documented as working on both matrices and objects, and
  GiottoClass's generic docs drop the "no methods are exported" line.
- Verbs adopt `key =` one at a time; each change carries its deprecations.

## Alternatives considered

- **`from =`** — reads well for an input, but a second name for what
  `getGiotto(key = )` already names.
- **An exported function per slot for each verb** (`processExpression()` style)
  — duplicates the verb for every slot it can read.
- **Keep each method's own selectors** — they keep diverging, and arguments that
  do not apply are accepted and ignored. Kept instead as key params, defined
  once on `gkey`.
- **Deprecate the selectors in favour of `key`** — adopted and reversed during
  implementation: they are the name params `svkey` and `spatValues()` already
  use, which enumerate the slots without the caller knowing slot names, and
  deprecating them across the verbs is a larger change than this needs.

## References

- Giotto `R/normalize.R` (`processExpression()`, the `processData()` methods),
  `R/clustering.R` (`clusterData(<gAny>, ...)`); GiottoClass `R/NN_network.R`
  (`createNetwork(<giotto>, ...)`), `R/process-spatialSmooth.R`, `R/generics.R`.
  Code pointers to this record go at each object-level method's `key` handling.
- `vignettes/articles/design_introspection.Rmd`: the verbs' selector.
- adr/0006, adr/0012.

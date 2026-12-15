# 0016. One history recorder, `recordGiottoStep()`, finds the call it records

- **Status:** Proposed
- **Date:** 2026-12-15
- **Supersedes:** —
- **Superseded by:** —

## Context

The object history had two writers that produced the same structured step
(`fn`, `params`, timestamp, seed, status):

- `update_giotto_params()` recorded the running call. It found that call by
  counting stack frames (`toplevel`) back from itself.
- `recordGiottoStep()` recorded explicit `fn` and `params`. It was used for
  failed calls, unattributed changes and the multi's per-sample writes.

The frame count was the weak part. Of 48 `update_giotto_params()` calls in the
suite (11 in GiottoClass, 37 in Giotto), 22 used a non-default `toplevel`,
each tuned to the call path that reached it. Several things followed from
that:

- `subsetGiotto()` threaded a `toplevel_params` argument through five
  functions.
- The grid builder checked its parent's name to choose a count.
- Giotto's `clusterData()` methods take a hidden `.n` argument that wrappers
  bump.
- On dev, `createSpatialNetwork()`, `createSpatialKNNnetwork()` and
  `createNearestNetwork()` recorded `update_giotto_params` itself as the step's
  function, because their `toplevel = 1` counted one frame short.
- Object-level S4 verbs recorded nothing. An S4 method whose formals differ
  from its generic's runs inside an extra `.local` frame, which breaks the
  count. Their wrappers recorded instead, so a verb called directly left no
  trace (adr/0015).
- A multi build wrote one step per sample, since each per-sample write records
  itself.

## Decision

- `recordGiottoStep()` is the one recording function, and it works in two
  modes:
  - **Call mode.** Called with only the object, it records the running call:
    the nearest calling frame that a user or a package calls by name, with its
    arguments as written. It passes over internal helpers (`.name`), `.local`
    frames, apply-style closures and base dispatch frames. Nothing is counted.
  - **Value mode.** Given `fn` and `params`, it records those values. An S4
    verb records the settings it ran with this way (`.ghistory_param_record()`
    turns a param into its class plus its values).
- The mode is inferred from the arguments. There is no flag that could
  contradict them.
- One operation records one step. A wrapper records its own call, and runs what
  it calls with recording off (`giotto.update_param = FALSE`, via
  `.no_history()`). A verb or setter called directly records itself. Steps
  with status `"error"` or `"unattributed"` are recorded even when recording
  is off.
- `update_giotto_params()` becomes a shim over the same recorder. It keeps its
  `toplevel` count so existing callers record what they did before. The one
  exception is `toplevel = 1`, which named the logging function itself and is
  now read as the caller.
- `toplevel_params` on `subsetGiotto()`, `subsetGiottoLocs()` and
  `createSpatialFeaturesKNNnetwork()` is deprecated. The internal functions
  lose it.

## Consequences

- A step's function is what the user called: `subset()` records
  `subsetGiotto`, a wrapper records itself rather than the verb it runs, and a
  user function wrapping a wrapper records the wrapper.
- A verb called directly records its param's settings rather than the call as
  typed. A param passed as a variable would otherwise record only the
  variable's name.
- A multi spatial network build, or a multi centroid write, is one step rather
  than one per sample.
- Giotto's 37 calls keep working through the shim. Moving them to
  `recordGiottoStep()` and dropping the `.n` arguments is Giotto's change.
  `update_giotto_params()` can be soft-deprecated after that.
- A new recording site needs no frame count. A function that wraps another
  recording function wraps it in `.no_history()`, or it records two steps.

## Alternatives considered

- **Keep both functions and use `recordGiottoStep()` in S4 methods only.**
  This leaves two ways to record and the frame counts in place.
- **A `literal =` flag choosing the mode.** The arguments already say which
  mode is meant, so a flag could only contradict them. "Literal" is also
  ambiguous between the literal call and the literal values.
- **Record the outermost suite call on the stack.** Nested recording sites
  inside one user call would then each write a step for the same call, unless
  something deduplicated them. Recording the nearest named caller, with record
  once by the caller, keeps each step tied to the code that writes it.

## References

- adr/0015 (object-level verbs write).
- `R/function_logging.R`: `recordGiottoStep()`, `.ghistory_caller()`,
  `.ghistory_record()`, `.no_history()`.
- `tests/testthat/test-history.R`.

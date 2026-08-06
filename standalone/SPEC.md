# Spec for the standalone/ functions

Every file in `standalone/` is a de-pipelined extraction of one script in `R/`.
The originals are ~90% pipeline plumbing and ~10% actual machinery. These keep
only the machinery.

## Contract

One file, one exported function (plus internal helpers if genuinely needed).
File name matches the function name. The function:

1. Takes a **data frame as its first argument**, named `df`, containing only the
   columns it actually needs.
2. Returns **that same data frame with the new output columns appended**. Row
   order and row count are unchanged. Nothing else is returned, printed as a
   side effect, or written to disk.
3. Names every input column via an argument with a default matching the
   Blocklab pipeline name, e.g. `depth = "Depth.m."`, so a user with different
   column names passes their own. Access as `df[[depth]]`, never `df$Depth.m.`.
4. Exposes every magic number as an argument with the original value as its
   default (thresholds, window sizes, cutoffs).

## What to strip

- `machine =` / `loadloc` / `saveloc` path arguments, `setwd()`
- `readRDS()` / `saveRDS()` / `list.files()` / any file I/O
- the `loadlistcompare` incremental savelist/difflist merge block, and the
  `AllDailies` / `savetarget` data.table update-by-reference dance that goes
  with it. That is database bookkeeping, not science.
- `library()` / `require()` calls, `sessionInfo()` package detaching, `beepr`,
  `options(error = ...)`, `gc()`, `rm(list = ls())`
- parallel scaffolding (`detectCores`, `makeCluster`, `pbapply`, `doMC`) unless
  the computation is genuinely expensive, in which case take a `cores = 1L`
  argument and default to serial
- `<<-` superassignment, `stop("Success: ...")`, progress `print()` calls
  (use `message()` sparingly, or a `verbose = FALSE` argument)
- commented-out dead code, exploratory chunks, and per-fish `for` loops that
  exist only to walk a folder of files. A loop over `unique(df[[fishID]])` is
  fine and often necessary.

## What to keep

The maths. Preserve the original's numerical behaviour, including its quirks
(NA handling, `which()`-based assignment that turns NA into FALSE, sign
inversions, unit conversions).

If you find a genuine bug, **fix it, and make the fix the default**. Keep the
original behaviour reachable behind an argument named `legacy*`, defaulting to
`FALSE`, so previously published runs can still be reproduced exactly. Document
both in `@details` under a "Corrected behaviour" heading: what the original did,
why it was wrong, and which argument restores it. Never change results silently
— a fix must be visible in the roxygen and in the manifest `notes`.

## Style

- Roxygen2 header on the exported function with, in this order: title, one
  paragraph saying which original script it came from and that the scaffolding
  was stripped, `@param` for every argument, `@return` describing every output
  column, `@section Required input columns:`, `@section Produced columns:`,
  `@section External data required:` (only if it needs a raster / lookup table /
  external product), `@details` (upstream dependencies, algorithm notes,
  performance notes), `@references` where the original cites literature,
  `@examples` in `\dontrun{}`, `@seealso` pointing at the original script path
  and at related standalone functions, `@export`.
- Namespaced calls only: `dplyr::filter()`, `data.table::setDT()`. No
  `library()`.
- Native pipe `|>` if a pipe is wanted. Never `%>%` or `%<>%`.
- British English in prose. Oxford comma.
- Start the body with:
  ```r
  fnName <- "yourFunctionName"
  checkCols(df, c(depth = depth, date = date), fnName)
  needPkgs(c("data.table"), fnName)
  warnOverwrite(df, outCols, fnName)
  ```
  using the helpers in `standalone/utils.R`.
- Comments explain constraints and provenance of constants, not what the next
  line does.

## Exemplars

Read these before writing yours:

- `standalone/addBathymetry.R` — external raster lookup, vectorised rewrite of a
  slow per-row apply, two output columns.
- `standalone/addTransitMetrics.R` — per-animal loop, six output columns,
  optional inputs, literature-sourced constants as arguments.
- `standalone/addDeepDive.R` — the minimal case.

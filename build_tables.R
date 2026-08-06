# Build the script x input-column matrix and the dependency / processing-order
# tables for the standalone diveplot functions.
#
# Reads:  standalone/manifest.yml   (one entry per standalone function)
# Writes: docs/diveplot_script_matrix.xlsx
#         docs/dependency_table.md
#
# Simon Dedman's diveplot repo. Run from the repo root:
#   Rscript build_tables.R

library(yaml)
library(openxlsx)

repoRoot <- getwd()
manifest <- yaml::read_yaml(file.path(repoRoot, "standalone", "manifest.yml"))
fns <- manifest$functions
dir.create(file.path(repoRoot, "docs"), showWarnings = FALSE)

chr <- function(x) if (is.null(x)) character(0) else as.character(unlist(x))
str1 <- function(x, default = "") if (is.null(x) || !length(x)) default else as.character(x)[1]

fnNames <- vapply(fns, function(f) f$name, character(1))
names(fns) <- fnNames


# Column categories --------------------------------------------------------
# Raw columns come off the tag or the geolocation model; everything else is
# produced by one of the functions. Category drives column order in the matrix.
rawCats <- list(
  Identity   = c("fishID", "Index", "Stock"),
  Time       = c("DateTimeUTCmin5", "Date", "Month", "HourFloor"),
  Location   = c("lat", "lon"),
  `Tag sensor` = c("Depth.m.", "IntTemp.C.", "ExtTemp.C.", "Lt"),
  Biology    = c("age", "FishLengthCm")
)
catOf <- function(col) {
  for (nm in names(rawCats)) if (col %in% rawCats[[nm]]) return(nm)
  producer <- fnNames[vapply(fns, function(f) col %in% chr(f$outputs), logical(1))]
  if (length(producer)) "Derived" else "External / upstream"
}


# Dependency graph ---------------------------------------------------------
# B depends on A if any column B requires is produced by A.
producedBy <- list()
for (f in fns) for (o in chr(f$outputs)) producedBy[[o]] <- c(producedBy[[o]], f$name)

# `after` carries ordering constraints that are not column dependencies, chiefly
# granularity: addTransitMetrics needs a daily frame to exist, whatever columns
# it names.
edges <- function(f, includeOptional) {
  needed <- if (includeOptional) c(chr(f$inputs), chr(f$optional_inputs)) else chr(f$inputs)
  d <- c(unlist(producedBy[needed[needed %in% names(producedBy)]]), chr(f$after))
  setdiff(unique(d), f$name)
}
hardDeps <- lapply(fns, edges, includeOptional = FALSE)   # what is strictly necessary
deps     <- lapply(fns, edges, includeOptional = TRUE)    # what the full pipeline needs
names(hardDeps) <- names(deps) <- fnNames

# Tier = longest dependency chain to this node. Functions in the same tier have
# no dependency on each other and can be run concurrently.
tiersOf <- function(dep) {
  t <- setNames(rep(NA_integer_, length(fnNames)), fnNames)
  for (pass in seq_along(fnNames)) {
    for (nm in fnNames) {
      d <- dep[[nm]]
      if (!length(d)) { t[nm] <- 1L; next }
      if (all(!is.na(t[d]))) t[nm] <- max(t[d]) + 1L
    }
    if (!anyNA(t)) break
  }
  if (anyNA(t)) {
    warning("dependency cycle involving: ", paste(names(t)[is.na(t)], collapse = ", "))
    t[is.na(t)] <- max(t, na.rm = TRUE) + 1L
  }
  t
}
tier     <- tiersOf(hardDeps)
tierFull <- tiersOf(deps)

stageNum <- suppressWarnings(vapply(fns, function(f) as.numeric(gsub("[^0-9.]", "", str1(f$stage, "99"))), numeric(1)))
stageNum[is.na(stageNum)] <- 99
ord <- order(tierFull, tier, stageNum, fnNames)
fns <- fns[ord]
fnNames <- fnNames[ord]


# Sheet 1: input matrix ----------------------------------------------------
allInputs <- unique(unlist(lapply(fns, function(f) c(chr(f$inputs), chr(f$optional_inputs)))))
inputCats <- vapply(allInputs, catOf, character(1))
catOrder <- c("Identity", "Time", "Location", "Tag sensor", "Biology",
              "External / upstream", "Derived")
allInputs <- allInputs[order(match(inputCats, catOrder), allInputs)]

inputMat <- data.frame(Function = fnNames,
                       `Original script` = vapply(fns, function(f) str1(f$original), character(1)),
                       check.names = FALSE, stringsAsFactors = FALSE)
for (col in allInputs) {
  inputMat[[col]] <- vapply(fns, function(f) {
    if (col %in% chr(f$inputs)) "TRUE"
    else if (col %in% chr(f$optional_inputs)) "optional"
    else NA_character_
  }, character(1))
}

# category banner row above the column names
catRow <- c("", "", vapply(allInputs, catOf, character(1)))


# Sheet 2: output matrix ---------------------------------------------------
allOutputs <- unique(unlist(lapply(fns, function(f) chr(f$outputs))))
outputMat <- data.frame(Function = fnNames, check.names = FALSE, stringsAsFactors = FALSE)
for (col in allOutputs) {
  outputMat[[col]] <- vapply(fns, function(f) if (col %in% chr(f$outputs)) "TRUE" else NA_character_,
                             character(1))
}


# Sheet 3: dependency table ------------------------------------------------
depTbl <- data.frame(
  Order            = seq_along(fns),
  `Tier (required)`     = as.integer(tier[fnNames]),
  `Tier (full pipeline)`= as.integer(tierFull[fnNames]),
  Function         = fnNames,
  File             = vapply(fns, function(f) file.path("standalone", str1(f$file)), character(1)),
  `Original script`= vapply(fns, function(f) str1(f$original), character(1)),
  `Pipeline step`  = vapply(fns, function(f) str1(f$stage), character(1)),
  `Reads (as shipped)`  = vapply(fns, function(f) str1(f$chain_in, "-"), character(1)),
  `Writes (as shipped)` = vapply(fns, function(f) str1(f$chain_out, "-"), character(1)),
  Granularity      = vapply(fns, function(f) str1(f$granularity), character(1)),
  Returns          = vapply(fns, function(f) str1(f$returns, "same rows, columns added"), character(1)),
  `Requires columns`      = vapply(fns, function(f) paste(chr(f$inputs), collapse = ", "), character(1)),
  `Optional columns`      = vapply(fns, function(f) paste(chr(f$optional_inputs), collapse = ", "), character(1)),
  `Produces columns`      = vapply(fns, function(f) paste(chr(f$outputs), collapse = ", "), character(1)),
  `Must run after`        = vapply(fnNames, function(nm) paste(sort(hardDeps[[nm]]), collapse = ", "), character(1)),
  `Should run after (optional inputs)` =
    vapply(fnNames, function(nm) paste(sort(setdiff(deps[[nm]], hardDeps[[nm]])), collapse = ", "), character(1)),
  `External data`  = vapply(fns, function(f) str1(f$external_data, "none"), character(1)),
  Packages         = vapply(fns, function(f) paste(chr(f$packages), collapse = ", "), character(1)),
  Notes            = vapply(fns, function(f) str1(f$notes), character(1)),
  check.names = FALSE, stringsAsFactors = FALSE
)


# Sheet 4: execution order by tier ----------------------------------------
tierTbl <- do.call(rbind, lapply(sort(unique(tierFull[fnNames])), function(t) {
  nms <- fnNames[tierFull[fnNames] == t]
  data.frame(Tier = t,
             `Run concurrently` = paste(nms, collapse = ", "),
             `Also possible earlier` = paste(nms[tier[nms] < t], collapse = ", "),
             `Why this tier` = if (t == 1L) "needs only raw tag / track columns"
             else paste0("needs columns produced in tier ", t - 1L, " or earlier"),
             check.names = FALSE, stringsAsFactors = FALSE)
}))


# Sheet 5: legend ----------------------------------------------------------
legend <- data.frame(
  Item = c("TRUE", "optional", "Tier (required)", "Tier (full pipeline)", "Order",
           "Granularity", "Returns", "Must run after", "Should run after"),
  Meaning = c(
    "That column is a required input; the function errors without it.",
    "That column enables extra behaviour but the function runs without it.",
    paste("Dependency depth counting REQUIRED inputs only: the minimum order that must be respected.",
          "Everything in a tier can be run concurrently; tier N needs tier N-1 finished."),
    paste("Dependency depth counting required AND optional inputs: the order to use when you want",
          "every column and every plot layer populated. This is the practical pipeline order."),
    "A valid serial execution order (full-pipeline tier, then required tier, then pipeline step number).",
    "'high-frequency record' = one row per tag sample (~2 min); 'daily summary' = one row per fish-day.",
    "Almost all functions return the input data frame with columns appended. Exceptions are noted.",
    "Functions producing this function's required input columns.",
    "Functions producing this function's optional input columns."),
  stringsAsFactors = FALSE)


# Write the workbook -------------------------------------------------------
wb <- createWorkbook()
hdr <- createStyle(textDecoration = "bold", halign = "left", valign = "bottom",
                   border = "bottom", borderStyle = "medium", wrapText = TRUE)
catStyle <- createStyle(textDecoration = "italic", fontColour = "#666666", fontSize = 9)
trueStyle <- createStyle(fontColour = "#006100", fgFill = "#C6EFCE", halign = "center")
optStyle  <- createStyle(fontColour = "#9C5700", fgFill = "#FFEB9C", halign = "center")

addFormattedSheet <- function(wb, sheet, df, freezeCols = 1, catBanner = NULL,
                              markTrue = FALSE, widths = NULL) {
  addWorksheet(wb, sheet)
  startRow <- 1
  if (!is.null(catBanner)) {
    writeData(wb, sheet, x = as.data.frame(t(catBanner)), colNames = FALSE, startRow = 1)
    addStyle(wb, sheet, catStyle, rows = 1, cols = seq_along(catBanner), gridExpand = TRUE)
    startRow <- 2
  }
  writeData(wb, sheet, df, startRow = startRow, headerStyle = hdr)
  hdrRow <- startRow
  freezePane(wb, sheet, firstActiveRow = hdrRow + 1, firstActiveCol = freezeCols + 1)
  addFilter(wb, sheet, rows = hdrRow, cols = seq_len(ncol(df)))
  if (markTrue) {
    for (j in seq_len(ncol(df))) {
      v <- df[[j]]
      if (!is.character(v)) next
      tr <- which(v == "TRUE")
      op <- which(v == "optional")
      if (length(tr)) addStyle(wb, sheet, trueStyle, rows = hdrRow + tr, cols = j, gridExpand = TRUE, stack = TRUE)
      if (length(op)) addStyle(wb, sheet, optStyle,  rows = hdrRow + op, cols = j, gridExpand = TRUE, stack = TRUE)
    }
  }
  if (is.null(widths)) {
    setColWidths(wb, sheet, cols = seq_len(ncol(df)), widths = "auto")
    if (ncol(df) > freezeCols + 1)
      setColWidths(wb, sheet, cols = (freezeCols + 1):ncol(df), widths = 15)
  } else {
    setColWidths(wb, sheet, cols = seq_along(widths), widths = widths)
  }
}

addFormattedSheet(wb, "Input matrix", inputMat, freezeCols = 2,
                  catBanner = catRow, markTrue = TRUE)
addFormattedSheet(wb, "Output matrix", outputMat, freezeCols = 1, markTrue = TRUE)
addFormattedSheet(wb, "Dependencies", depTbl, freezeCols = 4,
                  widths = c(6, 9, 9, 22, 34, 30, 12, 30, 30, 20, 28, 40, 34, 44, 30, 30, 30, 28, 60))
addFormattedSheet(wb, "Execution order", tierTbl, freezeCols = 1, widths = c(6, 70, 40, 46))
addFormattedSheet(wb, "Legend", legend, freezeCols = 1, widths = c(20, 100))

saveWorkbook(wb, file.path(repoRoot, "docs", "diveplot_script_matrix.xlsx"), overwrite = TRUE)


# Markdown dependency table ------------------------------------------------
mdEsc <- function(x) gsub("|", "\\|", x, fixed = TRUE)
mdTable <- function(df) {
  paste0(
    "| ", paste(names(df), collapse = " | "), " |\n",
    "|", paste(rep("---", ncol(df)), collapse = "|"), "|\n",
    paste(apply(df, 1, function(r) paste0("| ", paste(mdEsc(ifelse(is.na(r), "", r)), collapse = " | "), " |")),
          collapse = "\n"), "\n")
}

md <- c(
  "# diveplot: processing order and dependencies",
  "",
  "Generated by `build_tables.R` from `standalone/manifest.yml`. Do not edit by hand.",
  "",
  "## Execution order",
  "",
  "Tier N depends on columns produced in tier N-1 or earlier. Everything within a",
  "tier is independent and can be run concurrently.",
  "",
  mdTable(tierTbl),
  "",
  "## Dependency table",
  "",
  mdTable(depTbl[, c("Order", "Tier (required)", "Tier (full pipeline)", "Function",
                     "Original script", "Granularity", "Requires columns",
                     "Produces columns", "Must run after")]),
  "",
  "## Full detail",
  "",
  mdTable(depTbl),
  ""
)
writeLines(md, file.path(repoRoot, "docs", "dependency_table.md"))

cat("Wrote docs/diveplot_script_matrix.xlsx and docs/dependency_table.md\n")
cat(length(fns), "functions,", length(allInputs), "distinct input columns,",
    length(allOutputs), "distinct output columns,", max(tierFull), "tiers\n")

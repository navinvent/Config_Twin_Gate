# =============================================================================
# check_coverage.R
#
# Finds every file in a project that READS your config, and reports which of
# them reach the gate. A gate only guards the routes that go through it; this
# answers "which routes are there", which is the question you cannot answer
# by reading the loader.
#
# WHY NOT GREP
#   Two ways a text search gets this wrong, both of which happened:
#
#   1. It counts PROSE as code. The refusal message in require_config.R
#      contains the string source('.../config_gate.R'). A grep for files that
#      source the gate therefore reported every file carrying that message as
#      already wired -- ten of them, none of which sourced anything.
#   2. It counts COMMENTS as reads. A comment explaining that a notebook uses
#      SETTINGS$x matches a search for SETTINGS$. One such comment moved a
#      reader count by one with no code changing at all.
#
#   So this walks the parse tree and counts SYMBOL / SYMBOL_FUNCTION_CALL
#   tokens, which exist only for real code. In an .Rmd or .qmd it extracts
#   chunk bodies first: a line between fences is markdown, and a config
#   source() line sitting outside every fence is dead text that knitr never
#   runs. In one real codebase a grep said 43 notebooks loaded the config
#   that way; the parse tree said zero.
#
# USAGE
#   Rscript check_coverage.R <project-root> <object> [<object> ...]
#
#   e.g.  Rscript check_coverage.R . SETTINGS THRESHOLDS
#
#   Exit 0 = every reader is gated. 1 = at least one is not. 2 = the check
#   could not run, or examined nothing, which is NOT a pass.
#
# WHAT COUNTS AS GATED
#   A file is gated if it does any of:
#     - sources a file whose base name is one of the config copies
#     - sources config_gate.R or require_config.R
#   Pass extra loader names after the objects if your project has its own.
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) {
  cat("usage: Rscript check_coverage.R <project-root> <object> [<object> ...]\n")
  quit(status = 2L, save = "no")
}
root <- normalizePath(args[1], winslash = "/", mustWork = FALSE)
objects <- args[-1]

if (!dir.exists(root)) {
  cat("BROKEN: not a directory: ", root, "\n", sep = "")
  quit(status = 2L, save = "no")
}

GATE_FILES <- c("config_gate.R", "require_config.R")

chunk_bodies <- function(lines) {
  open_i <- grep("^\\s*```+\\s*\\{\\s*[rR][ ,}]", lines)
  fence_i <- grep("^\\s*```+\\s*$", lines)
  out <- list()
  for (o in open_i) {
    cl <- fence_i[fence_i > o]
    if (!length(cl)) next
    e <- cl[1] - 1L
    if (e >= o + 1L) out[[length(out) + 1L]] <- lines[(o + 1L):e]
  }
  out
}

# Tokens of real code only. getParseData gives a type per token, so a comment
# and a string literal are distinguishable from a symbol by construction
# rather than by a regex that tries to strip them.
code_tokens <- function(text) {
  p <- tryCatch(parse(text = text, keep.source = TRUE), error = function(e) NULL)
  if (is.null(p)) return(NULL)
  pd <- utils::getParseData(p)
  if (is.null(pd) || !nrow(pd)) {
    return(list(symbols = character(0), calls = character(0), strings = character(0)))
  }
  list(
    symbols = pd$text[pd$token == "SYMBOL"],
    calls = pd$text[pd$token == "SYMBOL_FUNCTION_CALL"],
    strings = pd$text[pd$token == "STR_CONST"]
  )
}

files <- list.files(root,
  pattern = "\\.(R|r|Rmd|rmd|qmd)$", recursive = TRUE, full.names = TRUE
)
# The gate's own files are not "readers" of the config.
files <- files[!basename(files) %in% c(GATE_FILES, "verify_config_copies.R",
                                       "check_coverage.R")]
if (!length(files)) {
  cat("BROKEN: found no R/Rmd/qmd files under ", root, "\n", sep = "")
  quit(status = 2L, save = "no")
}

readers <- character(0)
gated <- character(0)
unparseable <- character(0)
n_units <- 0L

for (f in files) {
  lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) NULL)
  if (is.null(lines)) {
    unparseable <- c(unparseable, f)
    next
  }
  units <- if (grepl("\\.[Rr]$", f)) list(lines) else chunk_bodies(lines)
  if (!length(units)) next

  is_reader <- FALSE
  is_gated <- FALSE
  parsed_any <- FALSE
  for (u in units) {
    tk <- code_tokens(u)
    if (is.null(tk)) next
    parsed_any <- TRUE
    n_units <- n_units + 1L
    if (any(objects %in% tk$symbols)) is_reader <- TRUE
    if (any(c("source", "sys.source") %in% tk$calls)) {
      # A source() whose path names a gate file or a config copy.
      paths <- gsub('^["\']|["\']$', "", tk$strings)
      bn <- basename(paths)
      if (any(bn %in% GATE_FILES) ||
          any(grepl("config", bn, ignore.case = TRUE)) ||
          any(grepl("settings", bn, ignore.case = TRUE))) {
        is_gated <- TRUE
      }
    }
  }
  if (!parsed_any) {
    unparseable <- c(unparseable, f)
    next
  }
  if (is_reader) {
    readers <- c(readers, f)
    if (is_gated) gated <- c(gated, f)
  }
}

rel <- function(x) sub(paste0("^", root, "/?"), "", x)

cat("project root : ", root, "\n", sep = "")
cat("objects      : ", paste(objects, collapse = ", "), "\n", sep = "")
cat(sprintf("scanned      : %d files, %d parsed code units\n",
            length(files), n_units))

if (n_units == 0L) {
  cat("\nBROKEN: parsed no code at all. Nothing was checked, so this is\n",
      "not a pass -- check the path and that the files contain R chunks.\n",
      sep = "")
  quit(status = 2L, save = "no")
}

ungated <- setdiff(readers, gated)
cat(sprintf("readers      : %d  (gated %d, ungated %d)\n",
            length(readers), length(gated), length(ungated)))

if (length(unparseable)) {
  cat("\nDID NOT PARSE (not counted either way -- this is not a pass for them):\n")
  for (f in unparseable) cat("  ", rel(f), "\n", sep = "")
}

if (length(ungated)) {
  cat("\nUNGATED READERS -- these use ",
      paste(objects, collapse = "/"),
      " and reach no gate:\n", sep = "")
  for (f in ungated) cat("  ", rel(f), "\n", sep = "")
  cat("\nWire each one with the require_config.R block, or have it source a\n",
      "config copy. See the README.\n", sep = "")
}

if (length(ungated) || length(unparseable)) {
  quit(status = 1L, save = "no")
}
cat("\nPASS: all ", length(readers), " config readers reach the gate.\n", sep = "")
quit(status = 0L, save = "no")

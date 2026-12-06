# =============================================================================
# settings.R -- the copy that RUNS.
#
# Its twin, settings.Rmd, is the copy a person opens and edits. In a real
# project the .R is a styler-reformatted export of the .Rmd's chunks, so the
# two differ textually on nearly every line while meaning the same thing.
#
# Change a value here and the pair disagrees, and the gate below stops the
# next run that loads either copy. That is the whole point: change BOTH.
# =============================================================================

# --- config twin-copy gate: BEGIN ------------------------------------------
# Runs before anything below is defined, because the config is the one place
# every route in has to pass through. Putting this in a loader instead would
# miss everything that sources the config directly.
#
# Keep this block IDENTICAL in settings.R and settings.Rmd. The verifier
# compares the pair statement by statement, so a block present in one copy
# and not the other is itself reported as drift.
local({
  here <- NA_character_
  # base::source() keeps the file it is reading in `ofile`; walk the frames
  # outward to find it. Works for an .Rprofile, a loader, and a notebook
  # chunk that source()s this file.
  for (i in rev(seq_len(sys.nframe()))) {
    of <- get0("ofile", envir = sys.frame(i), inherits = FALSE)
    if (is.character(of) && length(of) == 1L && !is.na(of) && nzchar(of)) {
      here <- dirname(normalizePath(of, mustWork = FALSE))
      break
    }
  }
  # Knitting the .Rmd copy runs its chunks directly, so there is no ofile.
  if (is.na(here)) here <- getwd()

  # Published so that a file which READS this config without loading it can
  # find the directory, source require_config.R, and re-run the gate at its
  # own start. Set even when the gate cannot run below, so a missing gate
  # file does not read to such a file as "no config was loaded".
  assign("CONFIG_HOME", here, envir = globalenv())

  gate <- file.path(here, "config_gate.R")
  if (!file.exists(gate)) {
    # Cannot check: say so loudly on stdout, where knitr cannot swallow it,
    # and carry on. Not being able to run the gate is not the same as passing.
    cat("\n[settings] ", strrep("=", 54), "\n",
        "[settings] CONFIG COPIES UNVERIFIED -- the gate did not run:\n",
        "[settings]   ", gate, "\n",
        "[settings] This is NOT a pass.\n",
        "[settings] ", strrep("=", 54), "\n\n", sep = "")
    warning("[settings] config twin-copy gate NOT RUN, so the two copies ",
            "are UNVERIFIED for this run.", call. = FALSE)
  } else {
    e <- new.env(parent = globalenv())
    e$CONFIG_GATE_DIR <- here
    e$CONFIG_GATE_LABEL <- "settings"
    sys.source(gate, envir = e)
  }
})
# --- config twin-copy gate: END --------------------------------------------


# --- the config itself -----------------------------------------------------

SETTINGS <- list(
  project_name = "example",
  reference = "reference_a",
  min_count = 10L
)

THRESHOLDS <- list(
  weak = 0.10,
  moderate = 0.18,
  strong = 0.24
)

# A function counts too: the verifier compares its body after deparsing, so
# an edit to one copy's body is a finding even though the name is in both.
classify <- function(x) {
  if (x >= THRESHOLDS$strong) {
    "strong"
  } else if (x >= THRESHOLDS$moderate) {
    "moderate"
  } else {
    "weak"
  }
}

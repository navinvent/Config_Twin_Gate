# =============================================================================
# config_gate.R
#
# Enforces the twin-copy check at config LOAD time. One copy of this logic,
# sourced by everything that loads a config.
#
# WHY A SEPARATE FILE
#   verify_config_copies.R REPORTS; this file DECIDES what a report means for
#   a running pipeline. Keeping them apart means the command-line check and
#   the in-pipeline gate cannot drift into disagreeing about a verdict.
#
#   It also has no .Rmd twin, deliberately. The gate's own code must not be
#   one of the things that can disagree with itself -- and the caller's end
#   reduces to an eight-line block, small enough to carry in both copies of
#   the config without it becoming a maintenance problem.
#
# WHERE TO CALL IT FROM
#   From inside the config itself -- BOTH copies, the .R and the .Rmd, as the
#   first thing either does. That is the only unbypassable point: anything
#   that loads the config at all runs the gate, whatever route it took to get
#   there, including an .Rprofile auto-source and any file that sources the
#   config directly without going through your loader.
#
#   Putting it in the loader instead is the obvious mistake and it does not
#   work: a loader is only one of the routes in. Put the gate in the thing
#   being LOADED, not in the thing that loads it.
#
# WHAT THE CALLER MUST SET, in the environment it sources this into:
#   CONFIG_GATE_DIR       the config directory to check (required)
#   CONFIG_GATE_LABEL     short tag for the messages, e.g. "settings"
#   CONFIG_GATE_VERIFIER  optional: path to verify_config_copies.R. Defaults
#                         to that name inside CONFIG_GATE_DIR, which is where
#                         it sits if you copied the three gate files in next
#                         to your config.
#
# VERDICTS ARE NOT TREATED ALIKE
#   drift  -> stop(). A statement about the config this run is about to use;
#             the run's parameters are not knowable until the pair agrees.
#   broken -> banner + warning(). A statement about the CHECK, not the config.
#             A bug in the checker must not halt the pipeline -- and must
#             never read as a pass, so it says UNVERIFIED.
#
#   Set SKIP_CONFIG_COPY_CHECK <- TRUE in the global environment to continue
#   through a known disagreement. It still prints the findings and still
#   warns, so leaving it set stays visible.
#
# OUTPUT
#   Anything that must be SEEN goes to stdout with cat(). Every notebook's
#   setup chunk sets warning = FALSE and message = FALSE, so knitr swallows
#   both -- a gate whose only output is a warning says nothing in a knitted
#   stage, which is the failure mode this whole mechanism exists to fix. The
#   warning() is raised as well, for the interactive console.
# =============================================================================

(function() {
  label <- if (exists("CONFIG_GATE_LABEL", inherits = TRUE)) {
    as.character(CONFIG_GATE_LABEL)[1L]
  } else {
    "config gate"
  }
  tag <- paste0("[", label, "] ")

  banner <- function(...) {
    bar <- paste0(tag, strrep("=", 54), "\n")
    cat("\n", bar, ..., bar, "\n", sep = "")
  }

  if (!exists("CONFIG_GATE_DIR", inherits = TRUE) ||
      !is.character(CONFIG_GATE_DIR) ||
      length(CONFIG_GATE_DIR) != 1L ||
      is.na(CONFIG_GATE_DIR)) {
    banner(tag, "CONFIG COPIES UNVERIFIED -- the gate was called without a\n",
           tag, "directory to check. This is NOT a pass.\n")
    warning(tag, "config twin-copy gate got no CONFIG_GATE_DIR, so the ",
            "copies are UNVERIFIED for this run.", call. = FALSE)
    return(invisible(NULL))
  }
  dir <- CONFIG_GATE_DIR

  verify_r <- if (exists("CONFIG_GATE_VERIFIER", inherits = TRUE) &&
                  is.character(CONFIG_GATE_VERIFIER) &&
                  length(CONFIG_GATE_VERIFIER) == 1L &&
                  !is.na(CONFIG_GATE_VERIFIER)) {
    CONFIG_GATE_VERIFIER
  } else {
    file.path(dir, "verify_config_copies.R")
  }
  if (!file.exists(verify_r)) {
    banner(tag, "CONFIG COPIES UNVERIFIED -- the checker does not exist:\n",
           tag, "  ", verify_r, "\n",
           tag, "This is NOT a pass. Nothing compared the twin copies.\n")
    warning(tag, "config twin-copy check NOT RUN: ", verify_r,
            " does not exist. The two copies of every config in ", dir,
            " are UNVERIFIED for this run.", call. = FALSE)
    return(invisible(NULL))
  }

  # Sourced into its own environment: the checker defines generic names
  # (canon, main, read_copy) that would otherwise land in the caller's global
  # environment and collide with the stage's own code.
  env <- new.env(parent = globalenv())
  res <- tryCatch({
    sys.source(verify_r, envir = env, keep.source = FALSE)
    env$verify_config_copies(dir, verbose = FALSE)
  }, error = function(e) {
    list(status = "broken",
         lines = paste0("the check itself errored: ", conditionMessage(e)))
  })
  if (!is.list(res) || !is.character(res$status)) {
    res <- list(status = "broken",
                lines = "the check returned something unreadable")
  }
  report <- paste(res$lines, collapse = "\n")

  if (identical(res$status, "pass")) {
    tally <- grep("pair\\(s\\):", res$lines, value = TRUE)
    message(tag, "config copies verified: ",
            if (length(tally) == 1L) sub(".*\\] ", "", tally) else report)
    return(invisible(NULL))
  }

  if (identical(res$status, "broken")) {
    banner(tag, "CONFIG COPIES UNVERIFIED -- the twin-copy check is BROKEN.\n",
           tag, "This is NOT a pass. The two copies of every config in\n",
           tag, "  ", dir, "\n",
           tag, "may or may not agree; nothing checked them.\n",
           report, "\n")
    warning(tag, "config twin-copy check is BROKEN, so the copies are ",
            "UNVERIFIED for this run -- this is not a pass.", call. = FALSE)
    return(invisible(NULL))
  }

  # status "drift", or anything above did not recognise.
  skip <- exists("SKIP_CONFIG_COPY_CHECK", envir = globalenv()) &&
    isTRUE(get("SKIP_CONFIG_COPY_CHECK", envir = globalenv()))
  if (skip) {
    banner(tag, "CONFIG COPIES DISAGREE. SKIP_CONFIG_COPY_CHECK is set, so\n",
           tag, "this run continues on the .R values.\n",
           report, "\n")
    warning(tag, "CONFIG COPIES DISAGREE and the check was skipped; this ",
            "run used the .R values.", call. = FALSE)
    return(invisible(NULL))
  }

  # The findings and the instructions go to stdout, NOT into the stop()
  # message. R truncates a condition message at options("warning.length"),
  # 1000 characters by default, and the report is easily longer than that: it
  # used to take the "Run anyway:" line with it, so the one instruction a
  # reader needs was the first thing cut. Found by the ambient suite, which
  # asserted on text that was no longer being printed.
  banner(tag, "CONFIG COPIES DISAGREE -- this run is stopping.\n",
         tag, "What this run would use is not what the .Rmd says it uses.\n",
         report, "\n",
         tag, "Re-check:   Rscript ", verify_r, "\n",
         tag, "Run anyway: SKIP_CONFIG_COPY_CHECK <- TRUE in the global\n",
         tag, "            environment, before the config is loaded\n")
  stop(tag, "the two copies of a config in ", dir, " disagree; the findings ",
       "and what to do about them are printed above. Fix the pair before ",
       "running the stage.", call. = FALSE)
})()

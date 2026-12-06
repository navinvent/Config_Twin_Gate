# =============================================================================
# run_tests.R -- the suite for the GATE and the REFUSAL.
#
# verify_config_copies.R carries its own 18 self-tests of the COMPARER: given
# two bits of code, does it report the drift. Those run every time it runs.
# This file tests the layer above: given a verdict, does the gate do the
# right thing to a running session, and does require_config.R refuse what it
# claims to refuse.
#
# Every scenario runs in a CHILD R process, because the behaviour under test
# is stop() / warning() / exit status, none of which can be observed honestly
# from inside the same session.
#
# Run as:  Rscript tests/run_tests.R
# Exit 0 = all passed. 1 = a test failed. 2 = the suite could not run, which
# is NOT a pass -- a suite that set nothing up asserts nothing.
# =============================================================================

suite_dir <- local({
  args <- commandArgs(trailingOnly = FALSE)
  fa <- grep("^--file=", args, value = TRUE)
  if (length(fa) == 1L) {
    dirname(normalizePath(sub("^--file=", "", fa), mustWork = FALSE))
  } else {
    getwd()
  }
})
REPO <- normalizePath(file.path(suite_dir, ".."), winslash = "/", mustWork = TRUE)
GATE <- file.path(REPO, "gate")
EXAMPLE <- file.path(REPO, "example")
RSCRIPT <- file.path(R.home("bin"), "Rscript")

results <- list()
record <- function(name, verdict, detail = "") {
  results[[length(results) + 1L]] <<- list(
    name = name, verdict = verdict, detail = detail
  )
}
# Three verdicts, never a bare boolean: a test whose setup broke must not be
# indistinguishable from one that passed. `if (ok)` on NA is an error, which
# is the bug this shape exists to make impossible.
pass <- function(n, d = "") record(n, "PASS", d)
fail <- function(n, d = "") record(n, "FAIL", d)
broke <- function(n, d = "") record(n, "BROKEN", d)

# --- helpers ---------------------------------------------------------------

# A throwaway copy of the example config, so a test can mutate it freely.
fresh_config <- function() {
  tmp <- file.path(tempdir(), paste0("cfg_", as.integer(runif(1, 1e6, 9e6))))
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  src <- file.path(EXAMPLE, "config")
  for (f in list.files(src, full.names = TRUE)) {
    file.copy(f, file.path(tmp, basename(f)), overwrite = TRUE)
  }
  tmp
}

run_r <- function(code) {
  f <- tempfile(fileext = ".R")
  writeLines(code, f)
  out <- suppressWarnings(system2(
    RSCRIPT, shQuote(f), stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status")
  list(
    out = paste(out, collapse = "\n"),
    status = if (is.null(status)) 0L else as.integer(status)
  )
}

load_config_code <- function(dir, extra = "") {
  paste0(
    extra, "\n",
    "source(\"", gsub("\\\\", "/", file.path(dir, "settings.R")), "\")\n",
    "cat(\"LOADED:\", SETTINGS$reference, \"\\n\")\n"
  )
}

# Mutate a file and ASSERT the mutation landed. A fixture that silently
# matched nothing is the single most common way a negative test goes green.
edit_file <- function(path, from, to, test_name) {
  txt <- readLines(path, warn = FALSE)
  hits <- grep(from, txt, fixed = TRUE)
  if (length(hits) != 1L) {
    broke(test_name, sprintf(
      "fixture matched %d lines for %s (expected exactly 1)", length(hits), from
    ))
    return(FALSE)
  }
  txt[hits] <- sub(from, to, txt[hits], fixed = TRUE)
  writeLines(txt, path)
  after <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (!grepl(to, after, fixed = TRUE)) {
    broke(test_name, "fixture wrote the file but the new text is not in it")
    return(FALSE)
  }
  TRUE
}

# --- 0. the suite can run at all -------------------------------------------

if (!dir.exists(GATE) || !dir.exists(EXAMPLE)) {
  cat("BROKEN: gate/ or example/ not found relative to", REPO, "\n")
  quit(status = 2L, save = "no")
}
probe <- run_r("cat(\"child ok\\n\")")
if (!grepl("child ok", probe$out)) {
  cat("BROKEN: cannot run a child R process; every test below would be\n",
      "vacuous. Rscript tried:", RSCRIPT, "\n", probe$out, "\n")
  quit(status = 2L, save = "no")
}

# --- 1. the shipped copies have not drifted from gate/ ---------------------
# This repository ships the three gate files twice: once in gate/ and once in
# example/config/, because the example has to show the recommended layout.
# Two copies of a file is the exact problem this repository exists to catch,
# so it checks its own.
local({
  nm <- "example/config copies are identical to gate/"
  files <- c("config_gate.R", "require_config.R", "verify_config_copies.R",
             "check_coverage.R")
  bad <- character(0)
  for (f in files) {
    a <- file.path(GATE, f)
    b <- file.path(EXAMPLE, "config", f)
    if (!file.exists(a) || !file.exists(b)) {
      broke(nm, paste("missing:", f))
      return(invisible(NULL))
    }
    if (!identical(readBin(a, "raw", file.size(a)),
                   readBin(b, "raw", file.size(b)))) {
      bad <- c(bad, f)
    }
  }
  if (length(bad)) {
    fail(nm, paste("differ:", paste(bad, collapse = ", ")))
  } else {
    pass(nm, sprintf("%d files byte-identical", length(files)))
  }
})

# --- 2. a clean pair loads, and says so ------------------------------------
local({
  nm <- "clean pair: config loads, gate reports verified"
  d <- fresh_config()
  r <- run_r(load_config_code(d))
  if (r$status != 0L) {
    fail(nm, sprintf("exit %d\n%s", r$status, r$out))
  } else if (!grepl("LOADED: reference_a", r$out)) {
    fail(nm, paste("config did not load:", r$out))
  } else {
    pass(nm, "exit 0, config loaded")
  }
})

# --- 3. a value drift STOPS the load ---------------------------------------
local({
  nm <- "value drift: gate stops the run"
  d <- fresh_config()
  if (!edit_file(file.path(d, "settings.Rmd"),
                 "THRESHOLDS <- list(weak = 0.10, moderate = 0.18, strong = 0.24)",
                 "THRESHOLDS <- list(weak = 0.10, moderate = 0.18, strong = 0.99)",
                 nm)) return(invisible(NULL))
  r <- run_r(load_config_code(d))
  if (r$status == 0L) {
    fail(nm, paste("the run was NOT stopped:", r$out))
  } else if (!grepl("CONFIG COPIES DISAGREE", r$out)) {
    fail(nm, paste("stopped, but not with the drift banner:", r$out))
  } else if (grepl("LOADED:", r$out)) {
    fail(nm, "stopped, but the config loaded first")
  } else {
    pass(nm, "non-zero exit, drift banner, config never loaded")
  }
})

# --- 4. a name in one copy only is drift -----------------------------------
local({
  nm <- "name present in one copy only: reported"
  d <- fresh_config()
  cat("\nEXTRA_SETTING <- 1\n", file = file.path(d, "settings.R"), append = TRUE)
  r <- run_r(load_config_code(d))
  if (r$status == 0L) {
    fail(nm, paste("not reported:", r$out))
  } else if (!grepl("EXTRA_SETTING", r$out)) {
    fail(nm, paste("stopped but did not name the object:", r$out))
  } else {
    pass(nm, "non-zero exit, names the object")
  }
})

# --- 5. reformatting alone is NOT drift ------------------------------------
# The false-positive side. A check that flags formatting is a check people
# turn off, and a check people turn off is the state this all started from.
local({
  nm <- "reformatting only: NOT reported"
  d <- fresh_config()
  if (!edit_file(file.path(d, "settings.R"),
                 "THRESHOLDS <- list(",
                 "THRESHOLDS   <-   list(   ",
                 nm)) return(invisible(NULL))
  r <- run_r(load_config_code(d))
  if (r$status != 0L) {
    fail(nm, sprintf("formatting was reported as drift (exit %d)\n%s",
                     r$status, r$out))
  } else {
    pass(nm, "exit 0: whitespace did not produce a finding")
  }
})

# --- 6. a missing verifier is UNVERIFIED, not a pass -----------------------
local({
  nm <- "missing verifier: UNVERIFIED, run continues, warns"
  d <- fresh_config()
  file.remove(file.path(d, "verify_config_copies.R"))
  r <- run_r(load_config_code(d))
  if (!grepl("UNVERIFIED", r$out)) {
    fail(nm, paste("did not say UNVERIFIED:", r$out))
  } else if (!grepl("NOT a pass", r$out)) {
    fail(nm, "said UNVERIFIED but not that it is not a pass")
  } else if (!grepl("LOADED:", r$out)) {
    fail(nm, "a broken CHECKER halted the run; it should only warn")
  } else {
    pass(nm, "UNVERIFIED banner, 'NOT a pass', run continued")
  }
})

# --- 7. an unparseable copy is BROKEN, not clean ---------------------------
local({
  nm <- "unparseable copy: BROKEN, never a clean pass"
  d <- fresh_config()
  # The break must go INSIDE a chunk. Appended after the last fence it would
  # be prose, which the verifier is right to ignore -- and the test would
  # then be asserting that valid input is broken.
  if (!edit_file(file.path(d, "settings.Rmd"),
                 "THRESHOLDS <- list(weak = 0.10, moderate = 0.18, strong = 0.24)",
                 "THRESHOLDS <- list(weak = 0.10, moderate = ",
                 nm)) return(invisible(NULL))
  # Run it as a SCRIPT. Sourced, its main() guard deliberately defines the
  # functions and runs nothing, so a sourced call would produce no output
  # and the absence of "BROKEN" would mean nothing at all.
  out <- suppressWarnings(system2(
    RSCRIPT, shQuote(file.path(d, "verify_config_copies.R")),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status")
  status <- if (is.null(status)) 0L else as.integer(status)
  txt <- paste(out, collapse = "\n")
  if (!nzchar(txt)) {
    broke(nm, "the verifier produced no output; nothing was asserted")
  } else if (grepl("PASS: every twin pair agrees", txt)) {
    fail(nm, "an unparseable copy was reported as a pass")
  } else if (status != 2L) {
    fail(nm, sprintf("expected exit 2 (check could not run), got %d\n%s",
                     status, txt))
  } else {
    pass(nm, "exit 2, and never a pass")
  }
})

# --- 8. SKIP lets a known drift through, and still warns -------------------
local({
  nm <- "SKIP_CONFIG_COPY_CHECK: continues but stays visible"
  d <- fresh_config()
  if (!edit_file(file.path(d, "settings.Rmd"),
                 "THRESHOLDS <- list(weak = 0.10, moderate = 0.18, strong = 0.24)",
                 "THRESHOLDS <- list(weak = 0.10, moderate = 0.18, strong = 0.99)",
                 nm)) return(invisible(NULL))
  r <- run_r(load_config_code(d, "SKIP_CONFIG_COPY_CHECK <- TRUE"))
  if (!grepl("LOADED:", r$out)) {
    fail(nm, paste("SKIP did not let the run continue:", r$out))
  } else if (!grepl("DISAGREE", r$out)) {
    fail(nm, "SKIP silenced the finding; it must stay visible")
  } else {
    pass(nm, "run continued and the disagreement was still printed")
  }
})

# --- 9. an ambient reader with no config loaded is REFUSED -----------------
local({
  nm <- "ambient reader, no config: refused with instructions"
  r <- run_r(paste0(
    "source(\"",
    gsub("\\\\", "/", file.path(EXAMPLE, "readers", "ambient_reader.R")),
    "\")\n"
  ))
  if (r$status == 0L) {
    fail(nm, paste("it ran without a config:", r$out))
  } else if (!grepl("no config is loaded", r$out)) {
    fail(nm, paste("failed, but not with the refusal:", r$out))
  } else {
    pass(nm, "refused, and the message says what to source")
  }
})

# --- 10. an ambient reader WITH a config loaded proceeds -------------------
local({
  nm <- "ambient reader, config loaded: proceeds and re-checks"
  d <- fresh_config()
  r <- run_r(paste0(
    "source(\"", gsub("\\\\", "/", file.path(d, "settings.R")), "\")\n",
    "source(\"",
    gsub("\\\\", "/", file.path(EXAMPLE, "readers", "ambient_reader.R")),
    "\")\n"
  ))
  if (r$status != 0L) {
    fail(nm, sprintf("exit %d\n%s", r$status, r$out))
  } else if (!grepl("classify\\(0.3\\): strong", r$out)) {
    fail(nm, paste("did not run to the end:", r$out))
  } else {
    pass(nm, "ran, having re-run the gate at its own start")
  }
})

# --- 11. the re-check is a RE-check: drift introduced after the load -------
# The reason require_config.R re-runs the gate rather than trusting the
# verdict that let the config load. Edit a copy mid-session and the next
# reader must notice.
local({
  nm <- "drift introduced AFTER the load is caught by the reader"
  d <- fresh_config()
  rmd <- gsub("\\\\", "/", file.path(d, "settings.Rmd"))
  r <- run_r(paste0(
    "source(\"", gsub("\\\\", "/", file.path(d, "settings.R")), "\")\n",
    "txt <- readLines(\"", rmd, "\", warn = FALSE)\n",
    "i <- grep(\"strong = 0.24\", txt, fixed = TRUE)\n",
    "if (length(i) != 1L) { cat('FIXTURE BROKEN: matched', length(i), '\\n'); quit(status = 9L) }\n",
    "txt[i] <- sub(\"strong = 0.24\", \"strong = 0.77\", txt[i], fixed = TRUE)\n",
    "writeLines(txt, \"", rmd, "\")\n",
    "source(\"",
    gsub("\\\\", "/", file.path(EXAMPLE, "readers", "ambient_reader.R")),
    "\")\n"
  ))
  if (r$status == 9L) {
    broke(nm, "the in-child fixture matched the wrong number of lines")
  } else if (r$status == 0L) {
    fail(nm, paste("the reader did not notice the new drift:", r$out))
  } else if (!grepl("DISAGREE", r$out)) {
    fail(nm, paste("stopped, but not on the drift:", r$out))
  } else {
    pass(nm, "the reader re-checked and stopped")
  }
})

# --- 12. require_config with no object list asserts nothing, and says so ---
local({
  nm <- "require_config without REQUIRE_CONFIG_OBJECTS: not a pass"
  d <- fresh_config()
  r <- run_r(paste0(
    "source(\"", gsub("\\\\", "/", file.path(d, "settings.R")), "\")\n",
    "local({\n",
    "  e <- new.env(parent = globalenv())\n",
    "  e$REQUIRE_CONFIG_LABEL <- 'nameless'\n",
    "  sys.source(file.path(CONFIG_HOME, 'require_config.R'), envir = e)\n",
    "})\n"
  ))
  if (!grepl("CONFIG NOT ASSERTED", r$out)) {
    fail(nm, paste("it did not announce that it checked nothing:", r$out))
  } else if (!grepl("NOT a pass", r$out)) {
    fail(nm, "announced it, but did not say it is not a pass")
  } else {
    pass(nm, "refused to read as a pass")
  }
})

# --- 13. check_coverage finds an ungated reader, and only a real one ------
# Both directions. A coverage check that flags nothing is the failure mode
# worth fearing here, because its output reads identically to success.
local({
  nm <- "check_coverage: clean example passes, planted reader is caught"
  cov <- file.path(GATE, "check_coverage.R")
  run_cov <- function(dir) {
    out <- suppressWarnings(system2(
      RSCRIPT, c(shQuote(cov), shQuote(dir), "SETTINGS", "THRESHOLDS"),
      stdout = TRUE, stderr = TRUE
    ))
    st <- attr(out, "status")
    list(out = paste(out, collapse = "\n"),
         status = if (is.null(st)) 0L else as.integer(st))
  }

  # A throwaway copy of the whole example, so the probe never touches the
  # shipped tree.
  tmp <- file.path(tempdir(), paste0("cov_", as.integer(runif(1, 1e6, 9e6))))
  dir.create(file.path(tmp, "config"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp, "readers"), recursive = TRUE, showWarnings = FALSE)
  for (f in list.files(file.path(EXAMPLE, "config"), full.names = TRUE)) {
    file.copy(f, file.path(tmp, "config", basename(f)))
  }
  for (f in list.files(file.path(EXAMPLE, "readers"), full.names = TRUE)) {
    file.copy(f, file.path(tmp, "readers", basename(f)))
  }

  before <- run_cov(tmp)
  if (before$status != 0L) {
    broke(nm, paste("the clean copy did not pass, so the planted-reader\n",
                    "half would prove nothing:\n", before$out))
    return(invisible(NULL))
  }

  probe <- file.path(tmp, "readers", "probe_ungated.R")
  writeLines(c("x <- SETTINGS$reference", "cat(x, \"\\n\")"), probe)
  after <- run_cov(tmp)

  if (after$status == 0L) {
    fail(nm, paste("an ungated reader was not reported:", after$out))
  } else if (!grepl("probe_ungated.R", after$out, fixed = TRUE)) {
    fail(nm, paste("reported something, but not the planted file:", after$out))
  } else {
    pass(nm, "clean passed, planted reader named")
  }
})

# --- report ----------------------------------------------------------------

cat("\n", strrep("=", 70), "\n", sep = "")
n_pass <- n_fail <- n_broke <- 0L
for (r in results) {
  cat(sprintf("  %-7s %s\n", r$verdict, r$name))
  if (nzchar(r$detail)) {
    cat(sprintf("          %s\n", gsub("\n", "\n          ", r$detail)))
  }
  if (r$verdict == "PASS") n_pass <- n_pass + 1L
  if (r$verdict == "FAIL") n_fail <- n_fail + 1L
  if (r$verdict == "BROKEN") n_broke <- n_broke + 1L
}
cat(strrep("=", 70), "\n", sep = "")
cat(sprintf("  %d passed, %d failed, %d broken, %d total\n",
            n_pass, n_fail, n_broke, length(results)))

# A run that asserted nothing is not a pass. Guard the count explicitly: if a
# future edit drops the tests, this is what notices.
EXPECTED <- 13L
if (length(results) != EXPECTED) {
  cat(sprintf("\nBROKEN: expected %d tests, ran %d. The suite did not run\n",
              EXPECTED, length(results)),
      "in full, so its verdict means nothing.\n", sep = "")
  quit(status = 2L, save = "no")
}
if (n_broke > 0L) {
  cat("\nBROKEN: a test could not be set up. This is not a pass.\n")
  quit(status = 2L, save = "no")
}
if (n_fail > 0L) {
  cat("\nFAILED\n")
  quit(status = 1L, save = "no")
}
cat("\nAll", n_pass, "tests passed.\n")
quit(status = 0L, save = "no")

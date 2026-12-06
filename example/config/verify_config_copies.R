# =============================================================================
# verify_config_copies.R
#
# Fails if the two copies of a config file disagree.
#
# WHY THIS EXISTS
#   A config kept as a twin pair -- a .R that RUNS and a .Rmd that people
#   OPEN AND EDIT, the .R being a reformatted export of the .Rmd's chunks --
#   has nothing keeping the two in step. In the project this came from, the
#   pair had silently drifted: the .Rmd named one reference dataset and a
#   threshold of 0.5, while the .R -- the file that actually loads -- named a
#   different dataset and 0.6.
#
#   No output moved, because at that moment nothing read either parameter.
#   What had drifted was the methods statement. Which of the two numbers you
#   would have written up depended on which file you happened to open. That
#   is the failure this catches, and it is quiet by construction: a config
#   value nothing currently reads is exactly the one that drifts unnoticed.
#
#   A comment in the .Rmd claimed a script like this already enforced the
#   pair. It did not exist. This is that script.
#
# WHAT "DISAGREE" MEANS HERE
#   NOT a text diff. The .R being a reformatted export means the two copies
#   differ textually on nearly every line -- line wrapping, spacing around
#   `=`, arguments split differently -- so a text diff reports hundreds of
#   non-findings and is therefore never run, which is how the pair drifted in
#   the first place.
#
#   An earlier attempt compared VALUES found anywhere in the two files and
#   reported 0 of 41 real drifts, because both files contained both values
#   somewhere. Matching on values cannot work. Match on NAMES.
#
#   This script compares the two files as PARSED R, keyed BY NAME:
#     - every top-level assignment is keyed on its target (PARAMS$foo,
#       PATHS, ROOT_DIR, a function name) and its value is compared after
#       deparse + whitespace collapse, so formatting cannot cause a finding
#       and cannot hide one either
#     - a name assigned in one copy and not the other is a finding, which is
#       the case a value comparison structurally cannot see
#     - a name assigned a different number of times is a finding, because in
#       a config that is sourced top to bottom the last assignment wins
#     - top-level statements that are not assignments (library(), source(),
#       an if/stop() block) are compared as a multiset
#
# USAGE
#   Rscript verify_config_copies.R            # every pair in its own directory
#   Rscript verify_config_copies.R settings   # one pair, by base name
#   Rscript verify_config_copies.R --quiet    # findings only
#
#   Exit status 0 = every pair agrees. 1 = at least one pair disagrees.
#   2 = the check itself could not run (a file would not parse, a pair is
#   missing a side, the self-test failed). 2 is not a pass.
#
# SELF-TEST
#   The self-test runs EVERY time, before any real pair is read, on temporary
#   files this script writes itself. It seeds each class of drift the script
#   claims to catch and asserts the comparison reports it, and seeds a
#   reformatted-but-identical pair and asserts it does not. If the self-test
#   fails the script exits 2 without reporting on the real pairs: a matcher
#   that has not demonstrated it can see a planted drift has not earned the
#   right to call a pair clean.
#
# DEPENDENCIES
#   base R only. No packages, so this runs anywhere the pipeline does, and
#   runs when Z: is unmounted (it reads the two files, it does not source
#   them -- sourcing the config stops() if it cannot find the project
#   root).
# =============================================================================

# The path this script was invoked as, if it was invoked rather than sourced.
INVOKED_AS <- local({
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 1L) {
    normalizePath(sub("^--file=", "", file_arg), mustWork = FALSE)
  } else {
    NA_character_
  }
})

# Running this file as a script checks the directory the file lives in --
# which is your config directory, if you copied the three gate files in next
# to the config they guard.
#
# Sourcing it from somewhere else gives you the functions and runs nothing
# (see the main() guard at the foot of the file). CONFIG_DIR then falls back
# to the working directory, so set CONFIG_DIR yourself before sourcing if the
# config lives elsewhere. There is deliberately no guess at a conventional
# directory name: a wrong guess finds no pairs and reports BROKEN, which is
# noisy but honest, whereas guessing a directory that happens to exist and
# holds nothing would report a clean pass over zero files.
CONFIG_DIR <- local({
  if (!is.na(INVOKED_AS) &&
      identical(basename(INVOKED_AS), "verify_config_copies.R")) {
    dirname(INVOKED_AS)
  } else if (exists("CONFIG_DIR", inherits = TRUE) &&
             is.character(CONFIG_DIR) && length(CONFIG_DIR) == 1L) {
    CONFIG_DIR
  } else {
    getwd()
  }
})

# ---------------------------------------------------------------------------
# Normalisation
# ---------------------------------------------------------------------------

# One line of canonical text for a parsed expression. Both sides of every
# comparison are deparsed by the same deparse(), so deparse's own rewriting
# (re-wrapping long calls, respacing operators) is applied symmetrically and
# cannot produce a finding. The whitespace collapse exists because deparse
# wraps at a width that depends on expression length, so the SAME expression
# can come back as one line from one file and three from the other.
canon <- function(expr) {
  txt <- paste(
    deparse(strip_redundant_braces(expr), width.cutoff = 500L),
    collapse = " "
  )
  txt <- gsub("[[:space:]]+", " ", txt)
  trimws(txt)
}

# `{ x }` and `x` are the same expression, and the two copies disagree about
# which to write: the reformatter that produces the .R puts braces round
# single-statement if arms and anonymous function bodies that the .Rmd leaves
# bare. Both findings on the first run of this script were this and nothing
# else -- the `error = function(e)` arm of a tryCatch in the config, and
# visual_config's ecology_gradient (an `if (is.null(pal))` arm). deparse
# keeps the brace, so it has to come off the tree before deparse sees it.
#
# Only a brace wrapping EXACTLY ONE statement is dropped. `{ a; b }` stays:
# dropping that one would change what the expression does.
strip_redundant_braces <- function(e) {
  if (!is.call(e)) return(e)
  if (identical(e[[1L]], as.name("{")) && length(e) == 2L) {
    return(strip_redundant_braces(e[[2L]]))
  }
  for (i in seq_along(e)) {
    arg <- e[[i]]
    # The slot can already hold NULL: a literal `error = function(e) NULL`,
    # or a function's srcref slot. Nothing to walk into.
    if (is.null(arg)) next
    # An omitted argument (x[, 1]) and a formal with no default are both the
    # empty symbol; recursing into one and assigning it back errors.
    if (is.symbol(arg) && !nzchar(as.character(arg))) next
    # `e[i] <- list(res)`, never `e[[i]] <- res`. Stripping `{ NULL }` yields
    # NULL, and `e[[i]] <- NULL` DELETES the element and shifts the rest down,
    # so the loop walks off the end of a call it has silently shortened. That
    # is a real bug this file had: "subscript out of bounds", three frames
    # deep, raised by the self-test case written to catch brace drift --
    # because `error = function(e) { NULL }` appears in both configs.
    e[i] <- list(strip_redundant_braces(arg))
  }
  e
}

# PARAMS[["x"]] and PARAMS$x are the same slot. Treat them as one key, so a
# copy that spells it one way and a copy that spells it the other are not
# reported as two one-sided assignments.
canon_key <- function(txt) {
  out <- txt
  repeat {
    new <- sub('\\[\\[\\"([A-Za-z._][A-Za-z0-9._]*)\\"\\]\\]', "$\\1", out)
    if (identical(new, out)) break
    out <- new
  }
  out
}

ASSIGN_OPS <- c("<-", "=", "<<-")

is_assignment <- function(expr) {
  is.call(expr) &&
    length(expr) == 3L &&
    is.name(expr[[1L]]) &&
    as.character(expr[[1L]]) %in% ASSIGN_OPS
}

# ---------------------------------------------------------------------------
# Reading a copy
# ---------------------------------------------------------------------------

# Pull the R chunks out of an .Rmd. Everything between a ```{r ...} fence and
# the next ``` fence; prose and non-r chunks are dropped. Blank lines are
# kept so parse() error messages carry usable line numbers.
rmd_r_code <- function(lines) {
  open_r <- grepl("^[[:space:]]*```+[[:space:]]*\\{[rR][,}[:space:]]", lines)
  open_any <- grepl("^[[:space:]]*```+[[:space:]]*\\{", lines)
  close_any <- grepl("^[[:space:]]*```+[[:space:]]*$", lines)

  keep <- rep(FALSE, length(lines))
  inside <- FALSE
  for (i in seq_along(lines)) {
    if (!inside && open_any[i]) {
      inside <- open_r[i]
      next
    }
    if (inside && close_any[i]) {
      inside <- FALSE
      next
    }
    if (inside) keep[i] <- TRUE
  }
  out <- rep("", length(lines))
  out[keep] <- lines[keep]
  out
}

read_copy <- function(path) {
  if (!file.exists(path)) {
    return(list(ok = FALSE, error = paste0("file does not exist: ", path)))
  }
  lines <- readLines(path, warn = FALSE)
  code <- if (grepl("\\.Rmd$", path, ignore.case = TRUE)) {
    rmd_r_code(lines)
  } else {
    lines
  }
  exprs <- tryCatch(
    parse(text = paste(code, collapse = "\n"), keep.source = FALSE),
    error = function(e) e
  )
  if (inherits(exprs, "error")) {
    return(list(ok = FALSE, error = paste0(
      "does not parse: ", conditionMessage(exprs)
    )))
  }

  assigns <- list() # key -> character vector of canonical values, in order
  others <- character(0)
  for (e in as.list(exprs)) {
    if (is_assignment(e)) {
      key <- canon_key(canon(e[[2L]]))
      val <- canon(e[[3L]])
      assigns[[key]] <- c(assigns[[key]], val)
    } else {
      others <- c(others, canon(e))
    }
  }
  list(
    ok = TRUE,
    n_expr = length(exprs),
    assigns = assigns,
    others = others
  )
}

# ---------------------------------------------------------------------------
# Comparing two copies
# ---------------------------------------------------------------------------

# Returns a character vector of findings; length 0 means the pair agrees.
compare_copies <- function(a, b, name_a = ".R", name_b = ".Rmd") {
  findings <- character(0)

  keys <- union(names(a$assigns), names(b$assigns))
  # Stable, readable order: as they appear in the .R, then anything only in
  # the .Rmd.
  keys <- c(
    intersect(names(a$assigns), keys),
    setdiff(keys, names(a$assigns))
  )

  for (k in keys) {
    va <- a$assigns[[k]]
    vb <- b$assigns[[k]]
    if (is.null(va)) {
      findings <- c(findings, sprintf(
        "ONLY IN %s  %s <- %s", name_b, k, truncate_val(vb[length(vb)])
      ))
      next
    }
    if (is.null(vb)) {
      findings <- c(findings, sprintf(
        "ONLY IN %s  %s <- %s", name_a, k, truncate_val(va[length(va)])
      ))
      next
    }
    if (length(va) != length(vb)) {
      findings <- c(findings, sprintf(
        paste0("ASSIGNED %d TIME(S) IN %s BUT %d IN %s  %s",
               "  (sourced top to bottom, so the last one wins)"),
        length(va), name_a, length(vb), name_b, k
      ))
      # Still compare the effective value below.
    }
    if (!identical(va[length(va)], vb[length(vb)])) {
      findings <- c(findings, sprintf(
        "DIFFERENT VALUE  %s\n      %-5s %s\n      %-5s %s",
        k,
        name_a, diff_window(va[length(va)], vb[length(vb)])[1L],
        name_b, diff_window(va[length(va)], vb[length(vb)])[2L]
      ))
    }
  }

  # Non-assignment statements, as a multiset.
  ta <- table(a$others)
  tb <- table(b$others)
  only_a <- character(0)
  only_b <- character(0)
  for (s in union(names(ta), names(tb))) {
    na <- if (is.na(ta[s])) 0L else as.integer(ta[s])
    nb <- if (is.na(tb[s])) 0L else as.integer(tb[s])
    if (na == nb) next
    if (nb == 0L) {
      only_a <- c(only_a, s)
    } else if (na == 0L) {
      only_b <- c(only_b, s)
    } else {
      findings <- c(findings, sprintf(
        "STATEMENT %d TIME(S) IN %s BUT %d IN %s  %s",
        na, name_a, nb, name_b, truncate_val(s)
      ))
    }
  }

  # EDITING one non-assignment statement in one copy only -- the gate block at
  # the top of the config, say -- shows up as one statement missing on
  # each side, not as a changed value. Reported separately, those two lines
  # are the same 160 leading characters twice and the reader cannot see what
  # differs. Pair them up by how much they share and show the window instead.
  shared <- function(x, y) {
    wx <- strsplit(x, " ", fixed = TRUE)[[1L]]
    wy <- strsplit(y, " ", fixed = TRUE)[[1L]]
    n <- min(length(wx), length(wy))
    if (n == 0L) return(0L)
    same <- which(wx[seq_len(n)] != wy[seq_len(n)])
    if (length(same)) same[1L] - 1L else n
  }
  taken <- rep(FALSE, length(only_b))
  for (s in only_a) {
    score <- vapply(only_b, function(t) shared(s, t), 0L, USE.NAMES = FALSE)
    score[taken] <- -1L
    j <- if (length(score)) which.max(score) else integer(0)
    # Four shared leading words is the threshold: enough that these are two
    # versions of one statement rather than two unrelated ones.
    if (length(j) == 1L && score[j] >= 4L) {
      taken[j] <- TRUE
      w <- diff_window(s, only_b[j])
      findings <- c(findings, sprintf(
        "STATEMENT EDITED IN ONE COPY ONLY\n      %-5s %s\n      %-5s %s",
        name_a, w[1L], name_b, w[2L]
      ))
    } else {
      findings <- c(findings, sprintf(
        "STATEMENT ONLY IN %s  %s", name_a, truncate_val(s)
      ))
    }
  }
  for (j in which(!taken)) {
    findings <- c(findings, sprintf(
      "STATEMENT ONLY IN %s  %s", name_b, truncate_val(only_b[j])
    ))
  }

  findings
}

# Show where two canonical values part company, not their first 160
# characters. A one-token difference 400 characters into a function body IS
# the finding, and truncating from the left hides exactly it: the first
# version of this script printed two drifts whose two displayed lines were
# character-for-character identical.
diff_window <- function(x, y, context = 55L) {
  wx <- strsplit(x, " ", fixed = TRUE)[[1L]]
  wy <- strsplit(y, " ", fixed = TRUE)[[1L]]
  n <- min(length(wx), length(wy))
  d <- if (n > 0L) which(wx[seq_len(n)] != wy[seq_len(n)]) else integer(0)
  at <- if (length(d) > 0L) d[1L] else n + 1L
  # Character offset of the first differing word, measured in the shared
  # prefix, so the same window is cut from both strings.
  pre <- if (at > 1L) {
    nchar(paste(wx[seq_len(at - 1L)], collapse = " "))
  } else {
    0L
  }
  cut_window <- function(s) {
    from <- max(1L, pre - context + 1L)
    to <- min(nchar(s), pre + context)
    paste0(
      if (from > 1L) "..." else "",
      substr(s, from, to),
      if (to < nchar(s)) "..." else ""
    )
  }
  c(cut_window(x), cut_window(y))
}

truncate_val <- function(x) {
  if (length(x) == 0L) return("<none>")
  if (nchar(x) <= 160L) return(x)
  paste0(substr(x, 1L, 157L), "...")
}

# ---------------------------------------------------------------------------
# Self-test -- runs before any real pair is read
# ---------------------------------------------------------------------------

self_test <- function(verbose = TRUE) {
  dir <- file.path(tempdir(), paste0("vcc_selftest_", Sys.getpid()))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  write_r <- function(body) {
    p <- file.path(dir, "t.R")
    writeLines(body, p)
    p
  }
  write_rmd <- function(body) {
    p <- file.path(dir, "t.Rmd")
    writeLines(c(
      "---", "title: t", "---", "",
      "Prose that mentions PARAMS$trap <- 999 and must be ignored.",
      "",
      "```{r chunk_1}",
      body,
      "```",
      "",
      "```{python not_r}",
      "PARAMS_fake = 1",
      "```"
    ), p)
    p
  }

  # Each case: a description, the .R body, the .Rmd body, and the number of
  # findings expected (NA = "at least one").
  cases <- list(
    list(
      desc = "identical but reformatted -> clean",
      r = c(
        "PARAMS <- list()",
        "PARAMS$azimuth_reference <- \"humancortex\"",
        "PARAMS$azimuth_purity_threshold <- 0.6",
        "PATHS <- list(",
        "  root = \"a\",",
        "  input = file.path(",
        "    \"a\",",
        "    \"01_Input\"",
        "  )",
        ")",
        "f <- function(x, y = 2) {",
        "  x + y",
        "}",
        "library(stats)"
      ),
      rmd = c(
        "PARAMS <- list()",
        "PARAMS$azimuth_reference    <- \"humancortex\"",
        "PARAMS$azimuth_purity_threshold<-0.6",
        "PATHS <- list(root = \"a\", input = file.path(\"a\", \"01_Input\"))",
        "f <- function(x, y=2) { x+y }",
        "library(stats)"
      ),
      expect = 0L
    ),
    list(
      desc = "the real 2026-12-05 drift -> two findings",
      r = c(
        "PARAMS$azimuth_reference <- \"humancortex\"",
        "PARAMS$azimuth_purity_threshold <- 0.6"
      ),
      rmd = c(
        "PARAMS$azimuth_reference <- \"humanbrain\"",
        "PARAMS$azimuth_purity_threshold <- 0.5"
      ),
      expect = 2L
    ),
    list(
      desc = "assigned only in the .R -> one finding",
      r = c(
        "PARAMS$a <- 1",
        "PARAMS$only_in_r <- TRUE"
      ),
      rmd = "PARAMS$a <- 1",
      expect = 1L
    ),
    list(
      desc = "assigned only in the .Rmd -> one finding",
      r = "PARAMS$a <- 1",
      rmd = c(
        "PARAMS$a <- 1",
        "PARAMS$only_in_rmd <- TRUE"
      ),
      expect = 1L
    ),
    list(
      desc = "assigned twice, last wins, values agree -> count finding",
      r = c(
        "PARAMS$a <- 1",
        "PARAMS$a <- 2"
      ),
      rmd = "PARAMS$a <- 2",
      expect = 1L
    ),
    list(
      desc = "PARAMS[[\"a\"]] and PARAMS$a are one key -> clean",
      r = "PARAMS[[\"a\"]] <- 1",
      rmd = "PARAMS$a <- 1",
      expect = 0L
    ),
    list(
      desc = "a differing function body -> one finding",
      r = "f <- function(x) x + 1",
      rmd = "f <- function(x) x + 2",
      expect = 1L
    ),
    list(
      desc = "a missing source()/library() -> one finding",
      r = c("library(stats)", "source(\"helper.R\")"),
      rmd = "library(stats)",
      expect = 1L
    ),
    list(
      desc = "drift inside a nested list value -> one finding",
      r = "PARAMS$refs <- c(humancortex = \"/ref/a\", hubmap = NA_character_)",
      rmd = "PARAMS$refs <- c(humancortex = \"/ref/b\", hubmap = NA_character_)",
      expect = 1L
    ),
    list(
      desc = "value in prose only, not in a chunk -> not read",
      r = "PARAMS$a <- 1",
      rmd = "PARAMS$a <- 1",
      expect = 0L
    ),
    list(
      desc = "comment-only difference -> clean",
      r = c("# the .R explains itself at length", "PARAMS$a <- 1"),
      rmd = "PARAMS$a <- 1",
      expect = 0L
    ),
    list(
      desc = "a brace round one statement is formatting -> clean",
      r = c(
        "f <- function(metric) {",
        "  pal <- COLS[[metric]]",
        "  if (is.null(pal)) {",
        "    stop(\"Unknown metric: \", metric)",
        "  }",
        "  g <- tryCatch(h(), error = function(e) {",
        "    NULL",
        "  })",
        "  pal",
        "}"
      ),
      rmd = c(
        "f <- function(metric) {",
        "  pal <- COLS[[metric]]",
        "  if (is.null(pal)) stop(\"Unknown metric: \", metric)",
        "  g <- tryCatch(h(), error = function(e) NULL)",
        "  pal",
        "}"
      ),
      expect = 0L
    ),
    list(
      desc = "a brace round TWO statements is not formatting -> finding",
      r = c(
        "f <- function(x) {",
        "  log_it(x)",
        "  x + 1",
        "}"
      ),
      rmd = "f <- function(x) x + 1",
      expect = 1L
    ),
    list(
      desc = "a non-assignment statement edited in one copy -> ONE finding",
      r = "local({ gate <- find_gate() ; run_gate(gate, strict = TRUE) })",
      rmd = "local({ gate <- find_gate() ; run_gate(gate, strict = FALSE) })",
      expect = 1L
    )
  )

  failures <- character(0)
  n_assert <- 0L
  for (cs in cases) {
    n_assert <- n_assert + 1L
    pa <- write_r(cs$r)
    pb <- write_rmd(cs$rmd)
    a <- read_copy(pa)
    b <- read_copy(pb)
    if (!a$ok || !b$ok) {
      failures <- c(failures, sprintf(
        "  SELF-TEST BROKEN  %s: fixture did not read (%s)",
        cs$desc, paste(c(a$error, b$error), collapse = "; ")
      ))
      next
    }
    got <- compare_copies(a, b)
    ok <- if (is.na(cs$expect)) length(got) > 0L else length(got) == cs$expect
    if (!ok) {
      failures <- c(failures, sprintf(
        "  SELF-TEST FAILED  %s: expected %s finding(s), got %d%s",
        cs$desc,
        if (is.na(cs$expect)) ">=1" else as.character(cs$expect),
        length(got),
        if (length(got)) paste0("\n      ", paste(got, collapse = "\n      "))
        else ""
      ))
    } else if (verbose) {
      cat(sprintf("  self-test ok  %s\n", cs$desc))
    }
  }

  # A fixture that cannot parse must be BROKEN, never clean. An unparseable
  # copy produces no assignments, and "no assignments on either side" would
  # otherwise satisfy every comparison and report a clean pair.
  pa <- write_r("PARAMS$a <- ")
  got <- read_copy(pa)
  if (isTRUE(got$ok)) {
    failures <- c(failures, paste0(
      "  SELF-TEST FAILED  an unparseable copy was read as ok, so a broken ",
      "file would be reported as a clean pair"
    ))
  } else if (verbose) {
    cat("  self-test ok  an unparseable copy is BROKEN, not clean\n")
  }

  # Ground truth for the brace case above: it must pass because the
  # normalisation works, not because nothing was being compared. Assert that
  # the naive comparison -- deparse with the braces left on, which is what
  # this script did on its first run -- really does call the two the same
  # expression different.
  braced <- parse(text = "function(x) { if (x) { f(x) } }")[[1L]]
  bare <- parse(text = "function(x) if (x) f(x)")[[1L]]
  naive <- function(e) {
    trimws(gsub("[[:space:]]+", " ",
                paste(deparse(e, width.cutoff = 500L), collapse = " ")))
  }
  if (identical(naive(braced), naive(bare))) {
    failures <- c(failures, paste0(
      "  SELF-TEST BROKEN  deparse already ignores redundant braces, so the ",
      "brace case above proves nothing; re-derive what the real findings were"
    ))
  } else if (!identical(canon(braced), canon(bare))) {
    failures <- c(failures, sprintf(paste0(
      "  SELF-TEST FAILED  strip_redundant_braces did not normalise:\n",
      "      %s\n      %s"), canon(braced), canon(bare)))
  } else if (verbose) {
    cat("  self-test ok  braces are normalised, and deparse alone would not",
        "have been\n")
  }

  # diff_window must point AT the difference. A window that always starts at
  # character 1 would make every long finding unreadable and identical.
  long <- paste(rep("same", 80L), collapse = " ")
  w <- diff_window(paste(long, "LEFT", long), paste(long, "RIGHT", long))
  if (!grepl("LEFT", w[1L], fixed = TRUE) ||
      !grepl("RIGHT", w[2L], fixed = TRUE)) {
    failures <- c(failures, paste0(
      "  SELF-TEST FAILED  diff_window did not show the differing token:\n",
      "      ", w[1L], "\n      ", w[2L]
    ))
  } else if (verbose) {
    cat("  self-test ok  diff_window shows the differing token\n")
  }

  # A statement edited in one copy only must be reported as ONE paired
  # finding that shows what differs -- not as two one-sided findings whose
  # printed lines are the same leading characters twice.
  pad <- paste(rep("same", 60L), collapse = " ")
  fa <- list(assigns = list(), others = paste("local({", pad, "strict = TRUE"),
             ok = TRUE, n_expr = 1L)
  fb <- list(assigns = list(), others = paste("local({", pad, "strict = FALSE"),
             ok = TRUE, n_expr = 1L)
  fnd <- compare_copies(fa, fb, ".R", ".Rmd")
  if (length(fnd) != 1L || !grepl("EDITED IN ONE COPY ONLY", fnd[1L])) {
    failures <- c(failures, paste0(
      "  SELF-TEST FAILED  a one-sided statement edit was not paired: ",
      length(fnd), " finding(s): ", paste(fnd, collapse = " / ")
    ))
  } else {
    shown <- strsplit(fnd[1L], "\n", fixed = TRUE)[[1L]][-1L]
    if (!any(grepl("TRUE", shown, fixed = TRUE)) ||
        !any(grepl("FALSE", shown, fixed = TRUE))) {
      failures <- c(failures, paste0(
        "  SELF-TEST FAILED  the paired finding does not show what differs:\n",
        paste(shown, collapse = "\n")
      ))
    } else if (verbose) {
      cat("  self-test ok  a one-sided statement edit is paired and the",
          "difference is shown\n")
    }
  }

  # The four blocks between the cases loop and here are assertions too.
  n_assert <- n_assert + 4L

  # The caller reports this number. A self-test that silently ran zero cases
  # would otherwise read as "self-test: ok".
  if (n_assert < 1L) {
    failures <- c(failures, "  SELF-TEST BROKEN  no assertions were run")
  }
  structure(failures, n = n_assert)
}

# ---------------------------------------------------------------------------
# Pair discovery
# ---------------------------------------------------------------------------

discover_pairs <- function(dir, only = character(0)) {
  r_files <- list.files(dir, pattern = "\\.R$", full.names = FALSE)
  rmd_files <- list.files(dir, pattern = "\\.Rmd$", full.names = FALSE)

  stems_r <- sub("\\.R$", "", r_files)
  stems_rmd <- sub("\\.Rmd$", "", rmd_files)

  # This script is not a config and has no twin; name it so its absence from
  # the report is not mistaken for a pair that was checked.
  self <- "verify_config_copies"

  paired <- sort(intersect(stems_r, stems_rmd))
  lonely_r <- sort(setdiff(setdiff(stems_r, stems_rmd), self))
  lonely_rmd <- sort(setdiff(stems_rmd, stems_r))

  if (length(only) > 0L) {
    only <- sub("\\.(R|Rmd)$", "", only)
    unknown <- setdiff(only, c(paired, lonely_r, lonely_rmd))
    if (length(unknown) > 0L) {
      stop("[verify_config_copies] no such config in ", dir, ": ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    paired <- intersect(paired, only)
    lonely_r <- intersect(lonely_r, only)
    lonely_rmd <- intersect(lonely_rmd, only)
  }

  list(paired = paired, lonely_r = lonely_r, lonely_rmd = lonely_rmd)
}

# ---------------------------------------------------------------------------
# The one entry point
#
# Both callers go through this: main() below, and config_gate.R, which
# every notebook sources. It returns a verdict and the lines to print; it
# prints nothing itself and never quits, so the notebook caller can decide
# what a verdict means for a running pipeline.
#
#   status "pass"   every pair agrees
#          "drift"  at least one pair disagrees  -- a finding about the config
#          "broken" the check could not be made  -- a finding about the check
#
# "broken" is NOT a pass and must never be reported as one.
# ---------------------------------------------------------------------------

verify_config_copies <- function(dir = CONFIG_DIR,
                                 only = character(0),
                                 run_self_test = TRUE,
                                 verbose = TRUE) {
  out <- function(status, lines) {
    list(status = status, lines = lines, dir = dir)
  }
  lines <- character(0)
  say <- function(...) lines <<- c(lines, paste0(...))

  say("[verify_config_copies] config dir: ", dir)

  if (!dir.exists(dir)) {
    return(out("broken", c(lines, "BROKEN: config dir does not exist")))
  }

  if (run_self_test) {
    st <- self_test(verbose = FALSE)
    if (length(st) > 0L) {
      return(out("broken", c(
        lines, st,
        paste0("BROKEN: the self-test failed, so no pair was checked. A ",
               "matcher that cannot see a planted drift has not earned a ",
               "pass.")
      )))
    }
    if (verbose) {
      say("[verify_config_copies] self-test: ok (", attr(st, "n"),
          " assertions)")
    }
  } else {
    # Only main() passes FALSE, and only after running the self-test itself
    # so it can print the case names. Any other caller that skips it is
    # comparing with an unverified matcher and the report says so.
    say("[verify_config_copies] self-test: not run by this call")
  }

  found <- tryCatch(discover_pairs(dir, only), error = function(e) e)
  if (inherits(found, "error")) {
    return(out("broken", c(lines, paste0("BROKEN: ",
                                         conditionMessage(found)))))
  }

  if (length(found$lonely_r) > 0L || length(found$lonely_rmd) > 0L) {
    say("NOT CHECKED (no twin -- nothing to compare against):")
    for (s in found$lonely_r) say("  ", s, ".R   (no .Rmd)")
    for (s in found$lonely_rmd) say("  ", s, ".Rmd (no .R)")
  }

  if (length(found$paired) == 0L) {
    return(out("broken", c(lines, "BROKEN: no twin pairs found to check.")))
  }

  n_clean <- 0L
  n_drift <- 0L
  n_broken <- 0L

  for (stem in found$paired) {
    a <- read_copy(file.path(dir, paste0(stem, ".R")))
    b <- read_copy(file.path(dir, paste0(stem, ".Rmd")))

    if (!a$ok || !b$ok) {
      n_broken <- n_broken + 1L
      say("BROKEN  ", stem)
      if (!a$ok) say("    ", stem, ".R   ", a$error)
      if (!b$ok) say("    ", stem, ".Rmd ", b$error)
      next
    }

    findings <- compare_copies(a, b)
    n_assign <- length(union(names(a$assigns), names(b$assigns)))

    if (length(findings) == 0L) {
      n_clean <- n_clean + 1L
      if (verbose) {
        say(sprintf("AGREE   %-22s %d name(s) compared, %d/%d statement(s)",
                    stem, n_assign, length(a$others), length(b$others)))
      }
      next
    }

    n_drift <- n_drift + 1L
    say(sprintf("DRIFT   %-22s %d finding(s) over %d name(s) compared",
                stem, length(findings), n_assign))
    for (f in findings) say("    ", f)
  }

  # Every verdict names the count it earned, so "clean" can never be the
  # reading of a run that compared nothing.
  say(sprintf(
    "[verify_config_copies] %d pair(s): %d agree, %d drifted, %d broken",
    length(found$paired), n_clean, n_drift, n_broken
  ))

  if (n_broken > 0L) {
    return(out("broken", c(lines, paste0(
      "BROKEN: a copy could not be read, so that pair was not compared. ",
      "This is not a pass."))))
  }
  if (n_drift > 0L) {
    return(out("drift", c(lines, paste0(
      "FAIL: the two copies of a config disagree. The .R is what runs; the ",
      ".Rmd is what people read. Make them agree -- and decide which value ",
      "is right rather than copying the .R over the .Rmd by reflex."))))
  }
  out("pass", c(lines, "PASS: every twin pair agrees."))
}

# ---------------------------------------------------------------------------
# Main (command line only)
# ---------------------------------------------------------------------------

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  quiet <- "--quiet" %in% args
  only <- setdiff(args, c("--quiet", "--self-test"))

  if ("--self-test" %in% args) {
    st <- self_test(verbose = !quiet)
    if (length(st) > 0L) {
      cat(paste(st, collapse = "\n"), "\n", sep = "")
      cat("BROKEN: self-test failed.\n")
      quit(status = 2L, save = "no")
    }
    cat("PASS: self-test only (", attr(st, "n"), " assertions).\n", sep = "")
    quit(status = 0L, save = "no")
  }

  if (!quiet) {
    # The named cases, so a reader can see what the matcher was shown.
    cat("[verify_config_copies] self-test\n")
    st <- self_test(verbose = TRUE)
    if (length(st) > 0L) {
      cat(paste(st, collapse = "\n"), "\n", sep = "")
      cat("BROKEN: the self-test failed, so no pair was checked.\n")
      quit(status = 2L, save = "no")
    }
    cat("\n")
  }

  res <- verify_config_copies(
    CONFIG_DIR, only,
    run_self_test = quiet, # already run, verbosely, in the branch above
    verbose = !quiet
  )
  cat(paste(res$lines, collapse = "\n"), "\n", sep = "")
  quit(
    status = switch(res$status, pass = 0L, drift = 1L, broken = 2L, 2L),
    save = "no"
  )
}

# Run only when this file IS the script being run. Sourced -- by a sibling
# check, or by hand to poke at read_copy() -- it defines its functions and
# runs nothing, because a main() that fires on source() would check whatever
# directory the sourcing script happened to be in and report BROKEN for it.
if (!interactive() &&
    !is.na(INVOKED_AS) &&
    identical(basename(INVOKED_AS), "verify_config_copies.R")) {
  main()
}

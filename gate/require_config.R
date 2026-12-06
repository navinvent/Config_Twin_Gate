# =============================================================================
# require_config.R
#
# For the files that READ a config's objects but load no config themselves.
#
# WHY THOSE FILES NEED ANYTHING
#   Such a file works only because it is run inside a session where something
#   else already loaded the config. Which is to say: it is gated by whoever
#   did that, and by nothing in the file itself. Two consequences, both real,
#   and both found in a live codebase:
#
#     1. Run it in a fresh session and it dies on "object 'X' not found",
#        several statements into the first chunk, with nothing saying which
#        config it wanted or where to get it.
#     2. The twin-copy check ran when the config was LOADED. Edit a copy
#        afterwards and nothing re-checks until something loads it again, so
#        a notebook can run for an hour against a pair that no longer agrees.
#
#   This file closes both at the point the reader starts: it refuses to
#   continue without a loaded config, and it re-runs the twin-copy gate NOW,
#   rather than trusting a verdict reached at some earlier point in the
#   session. It deliberately does NOT load the config -- doing that would
#   change what the reader depends on (libraries, other config files, the
#   order objects are defined in). It asserts and re-checks only.
#
# WHY IT IS A SEPARATE FILE
#   Same reason as config_gate.R: one copy of the logic, and no .Rmd twin, so
#   the enforcement itself is not one of the things that can disagree with
#   itself. The caller's end reduces to a short block carrying only a label.
#
# HOW A READER CALLS IT (first chunk, before its first read of a config object)
#   if (!exists("CONFIG_HOME") ||
#       !file.exists(file.path(CONFIG_HOME, "require_config.R"))) {
#     stop(...)                       # config was never loaded: see below
#   }
#   local({
#     e <- new.env(parent = globalenv())
#     e$REQUIRE_CONFIG_LABEL   <- "<stage or notebook name>"
#     e$REQUIRE_CONFIG_OBJECTS <- c("PATHS", "PARAMS")   # YOUR config objects
#     sys.source(file.path(CONFIG_HOME, "require_config.R"), envir = e)
#   })
#
#   CONFIG_HOME is published into the global environment by the gate block at
#   the top of BOTH config copies. It is how a reader finds the config
#   directory without hardcoding a path, and it is the right test for "was a
#   config loaded in this session at all" -- which is why the caller's
#   fallback above is a stop() with instructions and not a warning.
#
# WHAT THE CALLER MUST SET, in the environment it sources this into:
#   REQUIRE_CONFIG_OBJECTS  character vector of the object names your config
#                           defines and this reader needs, e.g.
#                           c("PATHS", "PARAMS") or just "SETTINGS".
#                           REQUIRED -- there is no sensible default, and
#                           guessing one would let this file assert nothing
#                           while still printing a pass.
#   REQUIRE_CONFIG_LABEL    short tag for the messages
#   REQUIRE_CONFIG_LOADERS  optional: file names a reader could source to get
#                           the config, named in the refusal message.
#                           Defaults to the two config copies the gate found.
#
# OUTPUT
#   Anything that must be SEEN goes to stdout with cat(): every notebook's
#   setup chunk sets warning = FALSE and message = FALSE, so knitr swallows
#   warnings and messages. warning() is raised as well, for the console.
# =============================================================================

(function() {
  label <- if (exists("REQUIRE_CONFIG_LABEL", inherits = TRUE)) {
    as.character(REQUIRE_CONFIG_LABEL)[1L]
  } else {
    "require_config"
  }
  tag <- paste0("[", label, "] ")

  banner <- function(...) {
    bar <- paste0(tag, strrep("=", 54), "\n")
    cat("\n", bar, ..., bar, "\n", sep = "")
  }

  g <- globalenv()
  loaded <- function(nm) {
    exists(nm, envir = g, inherits = FALSE) &&
      is.list(get(nm, envir = g)) &&
      length(get(nm, envir = g)) > 0L
  }

  home <- if (exists("CONFIG_HOME", envir = g, inherits = FALSE)) {
    get("CONFIG_HOME", envir = g)
  } else {
    NA_character_
  }
  where <- if (is.character(home) && length(home) == 1L && !is.na(home)) {
    home
  } else {
    "<config directory>"
  }

  # 0. What are we required to find? ------------------------------------------
  # No default. A default here would be this project's object names baked into
  # a tool meant for any project, and -- worse -- a reader that set nothing
  # would sail through a check that asserted nothing about it.
  want <- if (exists("REQUIRE_CONFIG_OBJECTS", inherits = TRUE)) {
    as.character(REQUIRE_CONFIG_OBJECTS)
  } else {
    character(0)
  }
  want <- want[!is.na(want) & nzchar(want)]
  if (!length(want)) {
    banner(tag, "CONFIG NOT ASSERTED -- require_config.R was called without\n",
           tag, "REQUIRE_CONFIG_OBJECTS, so it does not know which objects\n",
           tag, "this reader needs. This is NOT a pass; nothing was checked.\n",
           tag, "Set e$REQUIRE_CONFIG_OBJECTS <- c(\"...\") in the caller.\n")
    warning(tag, "require_config.R got no REQUIRE_CONFIG_OBJECTS, so no ",
            "config object was asserted for this run -- this is not a pass.",
            call. = FALSE)
    return(invisible(NULL))
  }

  # 1. Is a config actually loaded? -------------------------------------------
  # This reader uses these and defines none of them. Say so here, in one
  # place, instead of failing on whichever element it happens to touch first.
  absent <- want[!vapply(want, loaded, NA)]
  if (length(absent)) {
    loaders <- if (exists("REQUIRE_CONFIG_LOADERS", inherits = TRUE)) {
      as.character(REQUIRE_CONFIG_LOADERS)
    } else {
      # Whatever config copies are actually sitting there, rather than a
      # guessed file name that may not exist.
      found <- list.files(where, pattern = "[.]R$", ignore.case = FALSE)
      found <- setdiff(found, c(
        "config_gate.R", "require_config.R", "verify_config_copies.R"
      ))
      if (length(found)) found else "<your config>.R"
    }
    stop(tag, "no config is loaded in this session: ",
         paste(absent, collapse = " and "),
         if (length(absent) == 1L) " is" else " are", " missing.\n",
         "  This file READS ", paste(want, collapse = "/"),
         " and loads no config itself.\n",
         "  Run one of these first, in this session:\n",
         paste0("    source('", file.path(where, loaders), "')\n",
                collapse = ""),
         call. = FALSE)
  }

  # 2. Re-run the twin-copy gate, now. ---------------------------------------
  # The verdict that let the config load may be an hour old.
  if (!is.character(home) || length(home) != 1L || is.na(home)) {
    banner(tag, "CONFIG COPIES UNVERIFIED -- CONFIG_HOME is not set, so the\n",
           tag, "config directory to re-check could not be found.\n",
           tag, "This is NOT a pass.\n")
    warning(tag, "config twin-copy re-check NOT RUN: CONFIG_HOME is not set. ",
            "The copies are UNVERIFIED for this run.", call. = FALSE)
    return(invisible(NULL))
  }

  gate <- if (exists("CONFIG_GATE_FILE", inherits = TRUE) &&
              is.character(CONFIG_GATE_FILE) &&
              length(CONFIG_GATE_FILE) == 1L && !is.na(CONFIG_GATE_FILE)) {
    CONFIG_GATE_FILE
  } else {
    file.path(home, "config_gate.R")
  }
  if (!file.exists(gate)) {
    banner(tag, "CONFIG COPIES UNVERIFIED -- the gate does not exist:\n",
           tag, "  ", gate, "\n",
           tag, "This is NOT a pass. Nothing re-compared the twin copies.\n")
    warning(tag, "config twin-copy re-check NOT RUN: ", gate,
            " does not exist. The copies are UNVERIFIED for this run.",
            call. = FALSE)
    return(invisible(NULL))
  }

  # The gate owns what a verdict means -- drift stops the run, a broken
  # checker warns. Nothing about that differs for an ambient reader, so this
  # file does not re-decide any of it.
  e <- new.env(parent = globalenv())
  e$CONFIG_GATE_DIR <- home
  e$CONFIG_GATE_LABEL <- label
  sys.source(gate, envir = e)
  invisible(NULL)
})()

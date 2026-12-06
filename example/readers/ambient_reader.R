# =============================================================================
# ambient_reader.R
#
# A file that READS the config and loads none. In a real codebase these are
# the majority and they are invisible: they work, because whoever ran them
# had already loaded the config in that session. Nothing in the file itself
# says so, and nothing re-checks the twin pair after the load.
#
# The block below closes both holes. Put it in the first chunk, BEFORE the
# first read of any config object.
# =============================================================================

# --- require a loaded config: BEGIN ----------------------------------------
if (!exists("CONFIG_HOME") ||
    !file.exists(file.path(CONFIG_HOME, "require_config.R"))) {
  stop(
    "[ambient_reader] no config is loaded in this session.\n",
    "  This file reads SETTINGS/THRESHOLDS and loads no config itself.\n",
    "  Run this first, in this session:\n",
    "    source('<path to>/example/config/settings.R')\n",
    call. = FALSE
  )
}
local({
  e <- new.env(parent = globalenv())
  e$REQUIRE_CONFIG_LABEL <- "ambient_reader"
  e$REQUIRE_CONFIG_OBJECTS <- c("SETTINGS", "THRESHOLDS")
  sys.source(file.path(CONFIG_HOME, "require_config.R"), envir = e)
})
# --- require a loaded config: END ------------------------------------------


# Everything below may now assume a loaded config whose copies were compared
# a moment ago, not at some earlier point in the session.
cat("reference:", SETTINGS$reference, "\n")
cat("strong threshold:", THRESHOLDS$strong, "\n")
cat("classify(0.3):", classify(0.3), "\n")

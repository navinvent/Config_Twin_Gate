# Config_Twin_Gate

Keep a config's two copies — the `.R` that **runs** and the `.Rmd` that people
**edit** — from drifting apart, by refusing to run when they disagree.

Compares the pair as parsed R keyed by name, not as text, so reformatting
never produces a finding and a one-token change never hides in one. Refuses a
run whose config copies disagree, refuses to call a pair clean when the
checker could not run, and refuses to let a file read the config without a
gate. Finds the readers that reach no gate by parsing, because a grep counts
comments and error messages as code. Base R, no packages.

---

## The problem

You keep configuration in a literate file so it is readable and reviewable —
an `.Rmd` with the values in chunks and prose explaining them — and you also
keep a plain `.R` export, because that is what gets sourced. Now there are two
copies of every value and nothing keeping them in step.

They drift, and they drift *quietly*. In the project this came from, the
`.Rmd` named one reference dataset and a threshold of `0.5`; the `.R` — the
file that actually loads — named a different dataset and `0.6`. No output
moved, because nothing read either parameter at that moment. What had drifted
was the **methods statement**. Which of the two numbers you would have written
up depended on which file you happened to open.

That is the shape of it: the config value nothing currently reads is exactly
the one that drifts unnoticed, and you find out when you write up the method
or when a stage finally starts reading it.

## Why a text diff does not work

The `.R` is a reformatted export — different line wrapping, different spacing
around `=`, arguments split in different places. The example in this
repository is a pair that **agrees completely** and differs on **75 lines**
under `diff`. A check that noisy is a check nobody runs, which is how the pair
drifted in the first place.

An earlier attempt compared *values* found anywhere in the two files. It
reported **0 of 41** real drifts, because both files contained both values
somewhere. Matching on values cannot work.

This matches on **names**. Every top-level assignment is keyed on its target
(`PARAMS$foo`, `ROOT_DIR`, a function name) and the value compared after
deparse and whitespace collapse. So:

- formatting cannot cause a finding, and cannot hide one
- a name assigned in one copy and not the other is a finding — the case a
  value comparison structurally cannot see
- a name assigned a *different number of times* is a finding, because in a
  file sourced top to bottom the last assignment wins
- non-assignment statements (`library()`, `source()`, an `if`/`stop()` block)
  are compared as a multiset, and a one-sided edit is paired up and shown as a
  diff rather than as two walls of identical leading text
- prose outside a chunk fence is never read, because knitr never runs it

## What it refuses

| Situation | Verdict | What happens |
|---|---|---|
| Copies disagree | **drift** | `stop()`. Findings and instructions print to stdout first |
| Checker missing, or errored | **broken** | Banner + warning saying `UNVERIFIED — this is NOT a pass`. The run continues: a bug in the checker must not halt a pipeline, and must never read as a pass |
| Gate called with no directory | **broken** | Same. Not a pass |
| A copy does not parse | **broken** | Exit 2. Never reported as clean |
| A file reads the config, loads none | **refused** | `stop()` naming the missing objects and what to source |
| `require_config` called without object names | **not a pass** | Says so loudly rather than asserting nothing quietly |
| Formatting differs | **pass** | By design |

`SKIP_CONFIG_COPY_CHECK <- TRUE` continues through a known disagreement. It
still prints the findings and still warns, so leaving it set stays visible.

## Install

Copy the four files in `gate/` into the directory that holds your config:

```
your_config_dir/
  config_gate.R
  require_config.R
  verify_config_copies.R
  check_coverage.R
  settings.R            <- your config, the copy that runs
  settings.Rmd          <- your config, the copy people edit
```

Then paste the gate block from `example/config/settings.R` at the top of
**both** copies, changing `CONFIG_GATE_LABEL` to your config's name.

### Put the gate in the config, not in the loader

This is the one thing to get right. A loader feels like the choke point and is
not one: anything that sources the config directly goes straight past it. In
the project this came from, the gate was first put in the loader and **missed
16 of 72** readers — and it later turned out that *nothing* sourced the loader
at all; an `.Rprofile` auto-source had been doing the work the whole time.

Put the gate in the thing being **loaded**. Every route in has to pass through
it, whatever route that is.

## Use

Check a pair by hand, or in CI:

```sh
Rscript verify_config_copies.R            # every pair in this directory
Rscript verify_config_copies.R settings   # one pair, by base name
Rscript verify_config_copies.R --quiet    # findings only
```

Exit `0` agree, `1` disagree, `2` the check could not run. `2` is not a pass.

Find the files that read your config and reach no gate:

```sh
Rscript check_coverage.R /path/to/project SETTINGS THRESHOLDS
```

For a file that reads the config but loads none, put this in its first chunk,
before its first read:

```r
if (!exists("CONFIG_HOME") ||
    !file.exists(file.path(CONFIG_HOME, "require_config.R"))) {
  stop("no config is loaded in this session; source <your config>.R first")
}
local({
  e <- new.env(parent = globalenv())
  e$REQUIRE_CONFIG_LABEL   <- "name of this stage"
  e$REQUIRE_CONFIG_OBJECTS <- c("SETTINGS", "THRESHOLDS")
  sys.source(file.path(CONFIG_HOME, "require_config.R"), envir = e)
})
```

`CONFIG_HOME` is published into the global environment by the gate block, so
the reader finds the config directory without hardcoding a path. This block
**re-runs** the gate rather than trusting the verdict that let the config
load, which may be an hour old — edit a copy mid-session and the next reader
notices.

It does *not* load the config. Loading it would change what the reader depends
on: which libraries are attached, which other config files came with it, the
order objects were defined in. It asserts and re-checks only.

### If the check is in an R Markdown chunk

Two things will silently defeat it, both found the hard way:

- **A line outside a fence is not code.** In one codebase a grep said 43
  notebooks sourced the config; the parse tree said zero — every one of those
  lines sat between fences, as markdown. Position is part of the check.
- **`include=FALSE` suppresses `cat()`.** A gate in the setup chunk prints
  nothing, so `BROKEN` reads as a pass. Give the call its own shown chunk.

Everything the gate must have *seen* goes to stdout with `cat()`, not through
`message()` or `warning()`, because a notebook's setup chunk typically sets
`warning = FALSE, message = FALSE` and knitr swallows both.

## Example

`example/` is a working pair plus two readers. Load it and watch the gate run:

```sh
Rscript -e 'source("example/config/settings.R"); cat(SETTINGS$reference, "\n")'
```

Change `strong = 0.24` in `settings.Rmd` only, and the next load stops.

## Tests

```sh
Rscript tests/run_tests.R
```

13 tests, each in a child R process, because `stop()`, `warning()` and exit
status cannot be observed honestly from inside the session under test. They
cover every verdict in the table above, both directions of the coverage check,
and the false-positive case — reformatting one copy must **not** be reported.

Three deliberate properties, learned from checks that went green while
checking nothing:

- every test reports `PASS` / `FAIL` / `BROKEN`, never a bare boolean, so a
  test whose *setup* failed cannot be mistaken for one that passed
- every fixture that mutates a file asserts the mutation landed — a `sub()`
  that matched no line is how a negative test silently passes
- the suite declares how many tests it expects and exits `2` if it ran a
  different number

Separately, `verify_config_copies.R` carries **18 self-tests of its own
matcher** and runs them *before* reading any real pair, every single time. If
the self-test fails it exits 2 without reporting: a matcher that has not just
demonstrated it can see a planted drift has not earned the right to call your
pair clean.

This repository also ships the four gate files twice — in `gate/` and in
`example/config/` — which is precisely the problem it exists to catch. Test 1
asserts the copies are byte-identical.

## Licence

MIT — see [LICENSE](LICENSE). Base R only; nothing to install.

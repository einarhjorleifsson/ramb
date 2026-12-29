# ramb — contributor notes (for humans and AI assistants)

ramb is an R package of tools for vessel-track (AIS/VMS) data and the ICES
fishing-activity flow. Functions are typically drafted in fishycode
(`~/stasi/fishycode`) and promoted here once they are general enough.

## Naming

- **No verb is a row of the flow diagram** (fishycode plan 099, decision 468):
  `rb_clock()`, `rb_flag()`, `rb_port()`, `rb_voyage()`, `rb_record()`, `rb_gear()`,
  `rb_activity()`, `rb_effort()`. Pings in, the same
  pings out, columns added with a `_basis`; fixed column names, no choice of
  method; `save_to` writes the tables behind the row, and no function reads
  them back. What they share is in `R/row.R`. Every other name has a verb:
- Every other exported function is named verb first: `rb_<verb>_<stage>[_<detail>]`
  for a step of the fishing-activity flow, `rb_<verb>_<object>` for a tool
  that serves every step (`rb_calc_distance()`, `rb_encode_ices_rectangle()`).
- The verb says what comes back (fishycode plan 032, 2026-10-19, after
  tidyverse's `count()`/`add_count()`): `rb_create_*()` a table of its own,
  `rb_add_*()` the input with columns added, `rb_flag_*()` the input with a
  flag column, `rb_link_*()` a table of pairs. Not `find`, `cut`, `build`
  or `assign` (base R's `assign()` binds a variable). Other verbs name what
  a function does (`limit`, `share`, `calc`, `detect`, ...).
- Stage words: vessel, ping, trip, record, gear, fishing, effort, catch.
  Step 1 names its objects instead of the stage: `voyages`, `port_calls`
  (`rb_create_voyages()`, `rb_create_port_calls()`, `rb_add_voyages()`);
  the other steps keep the stage word (`rb_add_fishing()`,
  `rb_create_record_windows()`). The registry test checks both rules.
- A vessel's time in port is a **port call** (key `port_call_id`), not a
  "stay"; "port" is the place word, not "harbour" (`rb_pad_harbour()` is
  kept). Port calls and voyages are the two
  halves of a track and share their methods (`"dwell"`, `"runs"`,
  `"jepol"`, `"cnr"`, `"iapesca"`).
- One function per task: variants are a `method`, `part`, `list` or
  `from`/`to` argument, never a new name
  (`rb_flag_ping_impossible(method = "local")`,
  `rb_encode_ices_rectangle(method = "vmstools")`). A grouping is a `by`
  argument.
- Internal functions are dot-prefixed (`.rb_*`, `.whack_*`), are not
  exported, and carry no roxygen docs — explain them in plain comments.
- Source files are named after their stage or function, without the `rb_`
  prefix (`trip.R`, `track.R`, `gear.R`, `bin_midpoint.R`); one family per
  file, no grab-bags (the old `toolbox.R` was dissolved). Test files mirror
  them (`test-trip.R` tests `trip.R`).

## What belongs here — and what does not

- Generic track / spatial / time tools: yes.
- ICES-domain workflow steps (the WGSFD one-flow): yes.
- MFRI/Iceland-specific code (Oracle readers, Icelandic gear-id rules):
  kept, but only in a clearly-named file (`logbook_mfri.R`). A future split into a separate package should
  be mechanical — do not add MFRI-only functions to generic files.
- Multibeam/bathymetry rasters and rayshading: NO — that is the sibling
  package `omb` (`~/R/Pakkar/omb`, functions `om_*`), split out 2026-10-11
  with the terra/rayshader/scales dependencies.
- Movement-behaviour models (Gaussian mixtures, EMbC, HMM step/turn):
  NO — that is the sibling package `fishymodel`
  (`~/R/Pakkar/fishymodel`, functions `fm_*`), resurrected 2026-10-11.

Keep dependencies light: heavy or single-purpose packages go in Suggests
with an `.rb_need()` guard, never in Imports.

## Two rules for every function (the maintainer, 2026-10-27)

1. **Same construct out as in.** A function that takes a table returns the class it was given: a data.frame
   stays a data.frame, a tibble a tibble, sf sf, a data.table a data.table, a lazy DuckDB table lazy, with its
   rows in the order they came in. A method that needs time order sorts inside, by a row id, and puts the rows
   back. A function that by design returns a table of its own (port calls, voyages, links, a summary) returns it
   in the input's class. `.rb_as_given()` ([R/utils.R](R/utils.R)) does both.
2. **Leave the caller's session as it was found, on error too.** No `sf::sf_use_s2()`, `options()`, `setwd()`,
   `Sys.setenv()` or `library()` that an `on.exit()` does not undo; no random draw that moves the caller's
   stream (a table is named by number, `.rb_name()`, never by `sample()`; a method that needs random numbers uses
   `withr::with_seed()` or saves and restores `.Random.seed`); nothing assigned in the global environment; no
   file written outside a path the caller gave, except under `tempdir()`; and no table left on ramb's connection
   or the caller's by a call on data frames.

`tests/testthat/test-etiquette.R` checks both for every exported function that takes a table, with the helper in
`helper-etiquette.R`: data.frame, tibble and data.table input with its rows shuffled, and sf and lazy tables where
the function takes them. A new exported function that takes a table gets a case there.

## The DuckDB connection (the maintainer, 2026-10-27)

- ramb opens its own in-memory DuckDB for calls on data frames, `.rb_connection()` in
  [R/connection.R](R/connection.R): one per session, kept in the package (never in `options()`), opened with
  nothing installed. A lazy table brings its own connection (duckdbfs's, the caller's, ramb's), which
  `.rb_con_for()` uses; data frames in the same call are registered on it. Until 2026.10.27 ramb used
  duckdbfs's cached connection, which installs spatial and h3 as it opens (a user who cannot download failed at
  the first call), turns automatic installs on and sets `options(duckdbfs_conn)`. duckdbfs is in Suggests only.
- Memory: DuckDB gives every in-memory instance 80 % of RAM and every core, knowing nothing of the others in the
  session. ramb's takes a quarter of RAM, or `options(ramb.memory_limit)`. Big runs belong on lazy tables, on a
  connection the caller has sized.
- Extensions: load one with `.rb_extension(con, name)`, never with a bare `INSTALL`, and only where a function
  needs it (spatial, httpfs). It installs from `options(ramb.extension_repository)` with `INSTALL ... FROM` when set
  (no setting changed on a caller's connection), and its error names the offline routes: a file copied into the
  extension folder counts as installed, and downloads go through `HTTP_PROXY`. Where extensions live is duckdb's
  to resolve (`DUCKDB_R_HOME`, `options(duckdb.home)`, `~/.duckdb`, else a per-session temporary directory).
- Parquet is read with a query, `read_parquet([...])` (`rb_read_parquet()`, `rb_read_example()`), never through a
  view: lazy, only the columns and row groups a query needs.

## Compatibility policy

- No long-lived aliases. A renamed function's old name may survive one
  release as a warning alias, then it is removed (done wholesale on
  2026-10-11). fishycode is expected to migrate; NEWS.md carries the fix
  list.
- Bump `Version` (`YYYY.MM.DD`, `.N` for a second the same day) at every
  user-facing breaking change, and give NEWS.md's top section that number.
  A week of hard renames shipped as 2026.10.08.1, and old and new API could
  not be told apart until 2026.10.13.
- Data frames and lazy DuckDB tables should give the same result; the tests
  check that they do.
- Ping filters break ties in time by lon, lat: every engine sorts by
  `(vid, time, lon, lat)` and the fwdbwd SQL window orders the same way.
  Parquet reads come back in a different order from run to run, and
  same-second pings at two places otherwise changed flags (2026-10-13,
  d0fba61).
- One distance sphere: Haversine on R = 6,371,000 m is the canonical distance
  basis; `rb_calc_distance()` ([R/track.R](R/track.R)) is the reference of
  record and the same formula is hand-copied into `src/whack_forward.cpp`,
  `src/whack_sda.cpp` and the SQL of `.rb_whack_fwdbwd()` (each backend needs
  it in its own inner loop — do not "deduplicate" these). Keep all four in
  sync; the tests pin them to each other. `method = "geodesic"` is Karney via
  vendored GeographicLib C (`src/geodesic.c/h`, unchanged, MIT/X11 — plan
  013's recorded exception to the recode rule) behind
  `geod_karney()` (`src/geodesic_karney.cpp`; note it swaps ramb's
  (lon, lat) order to the C library's (lat, lon)). A lazy geodesic is
  possible — DuckDB spatial's `ST_Distance_Spheroid` (plan 013 measured
  0.12 s per million legs) — but is not built; the filters and every lazy
  path stay Haversine-only for now, with one exception: `rb_add_ping_speed()`
  derives its speed on the WGS84 ellipsoid's local radii, in SQL on both routes,
  within 0.1 % of Karney (the maintainer, 2026-11-04, fishycode plan 062 ask 1;
  `test-ping_speed.R` pins it to `rb_calc_distance(method = "geodesic")`).
- DuckDB's `LEAST()`/`GREATEST()` ignore NULLs: never use them as an
  `ASIN`-domain clamp in SQL — NULL coordinates would silently become the
  antipodal distance. Unclamped, NULL propagates correctly.
- `rb_calc_speed()` defaults to `"geodesic"`, not to the filters' sphere. A speed kept as a value sits
  beside recorded speed over ground, and against SOG the haversine speed
  errs by heading (35,501 STK legs; fishycode decision 080, 2026-10-13). Do
  not move a default without a measurement on real data.
- `rb_calc_distance()`'s named vector form needs all four coordinates:
  `lon1 = lon`, `lat1 = lat` are the data-frame form's column defaults, and
  evaluated in the vector form they picked up a global `lon`.

## Working on the package

- `devtools::test()`, `devtools::document()`, `devtools::check()`.
- Keep chatty builds quiet: `pkgdown::build_site()` and friends relay a
  subprocess stream that `capture.output()` does not catch. Sink both
  streams to a file (`sink(f); sink(f, type = "message")`) and report
  only the pass/fail lines, or run via `callr::r(..., show = FALSE)`.
- Do not stage or commit while articles are being drafted — the
  maintainer commits when an iteration is ready.
- Commit each finished piece before starting the next: roxygen and code
  edits pile up in the same files within a session and entangle fast —
  on 2026-10-12 separating four finished pieces took comment-vs-code
  hunk splitting and per-commit verification.
- Format with `air format .` (binary at `~/.local/bin/air`; settings are
  the committed `air.toml`, i.e. explicit defaults — keep diffs free of
  formatting noise). Note: the CRAN package called `air` is an unrelated
  OpenAI client.
- Re-running `devtools::test()` in the same R session can fail on leftover
  tables in ramb's connection; run `ramb:::.rb_disconnect()` first.
- To test what users get, install a clean `git archive HEAD` with
  `R CMD INSTALL --preclean` (to a scratch library if need be) and run
  `testthat::test_dir("tests/testthat", package = "ramb", load_package =
  "installed")`. `devtools::test()` leaves -O0 objects in `src/` that a later
  `R CMD INSTALL .` reuses (2.7x slower C++).
- One test file run alone (`test_dir(filter = )`) can error on lazy-table
  tests: duckdb's `dbWriteTable` S4 method is not registered until an
  earlier file has loaded duckdb. Judge by the full suite.
- Run `roxygen2::roxygenise()` in a UTF-8 locale; otherwise the ö in the
  maintainer's name is written as `<U+00F6>` in `man/ramb-package.Rd`.
- `devtools::check()` shows one known, harmless warning from R's own
  `Boolean.h` (`-Wfixed-enum-extension`, toolchain artifact) — not ours.
- `docs/` is gitignored; `pkgdown::build_site()` output is not committed.
- Every user-facing change gets a bullet in NEWS.md.
- Open work is tracked in fishycode `curate/plans/013-ramb-one-flow.md`,
  not in this repo's TODO.md.
- fishycode (`~/stasi/fishycode`) is read-only: read its plans, checks and
  shims freely, but deliver anything meant for it (decision records, plan
  annotations) in chat for the maintainer to place. The parquet store under
  `$FISHYDATA` (`~/stasi/fishydata`, set in fishycode's `.Renviron`) may be
  read — never written — for scale tests against real data.
- All of ramb's data are parquet, tracked with Git LFS (`.gitattributes`):
  datasets in `inst/extdata`, read with `rb_read_example()` (lazy), and test
  fixtures in `inst/testdata`, so tests of an installed ramb find them (the
  maintainer, 2026-10-16). No `data/*.rda`, no `.rds` fixtures. The scripts
  that make them are in `data-raw/`. What each dataset is, its columns, its
  sources and its licence live in one place, `inst/extdata/data-dict.yaml`
  (the data-dict spec, <https://data-dict.tidyverse.org/>, as fishycode's
  `_data-dict.yaml`), with the sources as BibTeX in `inst/REFERENCES.bib`,
  named on each table's `**Cite:**` line: cite the source of every dataset.
  From these, `data-raw/data_dict.R` stamps each file's parquet metadata
  (`ramb.*`), `rb_read_example()` builds its catalogue, and `R/datasets.R`
  writes each dataset's help page when the package is documented. A new or
  changed dataset: edit the dictionary and the .bib, run the data-raw script,
  then `data_dict.R`, then `document()`. A geometry is DuckDB's own GEOMETRY,
  which DuckDB writes as GeoParquet and reads with no extension; convert to
  sf only where a function needs it. Write with `COMPRESSION zstd,
  COMPRESSION_LEVEL 19`. A clone without `git lfs` holds pointer files, and
  `rb_read_example()` says so; GitHub's source archives hold pointers too
  unless the repository includes LFS objects in archives.
- Fixture tests pin pre-recode outputs (`inst/testdata/`). When a
  deliberate logic fix deviates from the pinned output, do not drop the
  fixture: pin the counted difference instead, with the count in the test
  comment and in NEWS.md (the `jepol` block in `test-trip.R` is the model —
  the port was verified against `pre_jepol` (`inst/testdata`), then the off-by-one fix
  moved 0/2/3 cuts at a `max_dur_s` of 72/48/24 hours, and the test pins exactly that).
- Articles are for package users: they must run against the public API,
  with no local paths, internal (`:::`) calls, or credentials. The six
  developer-note sketches that violated this moved to fishycode
  `curate/ramb-articles/` on 2026-10-11. Articles are Quarto (`.qmd`);
  pkgdown does not expand rmarkdown-style `[rb_x()]` shortcuts in `.qmd`,
  so link explicitly (`[rb_x()](../reference/rb_x.html)`). Building
  articles leaves a `vignettes/.quarto` freeze dir — git- and
  build-ignored, safe to delete.
- Known stale corners (do not "fix" blindly): `TOPSECRET.R` and
  `zgarbage/` sit in the repo root, build-ignored.
- Deliberate keeps from the 2026-10-12 review (do not re-flag):
  `.rb_get_ices_gears()`' key column is misnamed `target` (it holds gear
  codes); `rb_pad_harbour()` keeps its name per plan 013 — its
  arguments are `voyage_id` and `port_id` since 2026.10.15.1.

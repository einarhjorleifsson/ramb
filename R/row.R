# row.R — what the row functions share: rb_clock(), rb_flag(), rb_port(), rb_voyage() and those that follow.
#
# A row of the flow diagram is a function with no verb (fishycode plan 099, decision 468). Its contract:
# - pings in, the same pings out: the same rows in the same order, columns added, a `_basis` for each answer;
# - the columns have fixed names, those of the help pages, so that the functions fit each other with no arguments;
# - other data are arguments; `save_to` names a folder for the tables behind the row, and no function reads them back;
# - no choice of method. The method is in the function each row calls, which stays open to a user who needs more.
# - a flagged ping stays in the table and takes no part in the rows after (.rb_usable_sql()): its new columns are NA.

# The pings a row may use, as SQL on the columns `have`: with a vessel, a time and a place, and not flagged.
.rb_usable_sql <- function(have) {
  paste(
    c(
      sprintf(
        "%s IS NOT NULL",
        intersect(c("vid", "time", "lon", "lat"), have)
      ),
      if ("ping_flag" %in% have) "ping_flag IS NULL"
    ),
    collapse = " AND "
  )
}

# A row's folder: checked before any work is done, made if it is not there.
.rb_save_dir <- function(save_to, call = rlang::caller_env()) {
  if (is.null(save_to)) {
    return(invisible())
  }
  if (
    !is.character(save_to) ||
      length(save_to) != 1 ||
      is.na(save_to) ||
      !nzchar(save_to)
  ) {
    rlang::abort(
      "`save_to` must be the name of one folder, or NULL to save nothing.",
      call = call
    )
  }
  dir.create(save_to, showWarnings = FALSE, recursive = TRUE)
  if (!dir.exists(save_to)) {
    rlang::abort(
      sprintf("The folder `save_to` could not be made: %s.", save_to),
      call = call
    )
  }
  invisible(save_to)
}

# Write a table behind a row, a lazy one or a data frame, as <save_to>/<name>.parquet. DuckDB writes it, so that a time
# is a plain TIMESTAMP and nothing passes through R. A file of the name is replaced: it is the same row's, run before.
.rb_save <- function(x, save_to, name, con, order = NULL) {
  if (is.null(save_to)) {
    return(invisible())
  }
  f <- file.path(path.expand(save_to), paste0(name, ".parquet"))
  DBI::dbExecute(
    con,
    sprintf(
      "COPY (SELECT * FROM (%s)%s) TO %s (FORMAT parquet)",
      .rb_sql(.rb_as_lazy(x, con)),
      if (is.null(order)) {
        ""
      } else {
        paste(" ORDER BY", paste(order, collapse = ", "))
      },
      DBI::dbQuoteString(con, f)
    )
  )
  invisible(f)
}

# The pings as a row's SQL reads them: a data frame numbered (.rb_with_rid()) and registered, a lazy table as it is.
.rb_row_in <- function(pings, con) {
  if (inherits(pings, "tbl_lazy")) {
    return(dplyr::ungroup(pings))
  }
  dplyr::tbl(con, .rb_register(con, .rb_with_rid(pings)))
}

# A row's result, made by `sql` on what .rb_row_in() gave, as the pings came in.
.rb_row_out <- function(out, pings, con) {
  if (inherits(pings, "tbl_lazy")) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, pings, ".rb_rid")
}

# Evaluate `call` and take what it leaves on the connection as made by the function that asks. A step given a lazy table
# keeps the tables its lazy result reads for the rest of the session (.rb_hold()); a row that calls it is that result's
# only reader, so they are dropped with the row's own.
.rb_adopt <- function(con, call) {
  made <- function() {
    DBI::dbGetQuery(
      con,
      "SELECT table_name AS nm, TRUE AS tab FROM duckdb_tables() WHERE temporary AND starts_with(table_name, 'rb_')
       UNION ALL SELECT view_name, FALSE FROM duckdb_views() WHERE temporary AND starts_with(view_name, 'rb_')"
    )
  }
  before <- made()$nm
  out <- force(call)
  new <- made()
  new <- new[!new$nm %in% before, ]
  for (nm in new$nm[new$tab]) {
    assign(nm, con, envir = .rb_tmp)
  }
  for (nm in new$nm[!new$tab]) {
    assign(nm, con, envir = .rb_reg)
  }
  out
}

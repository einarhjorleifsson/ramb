# renamed.R — arguments renamed since 2026-12-14: the old name of an argument still works and warns once per session.
#
# The twelve old function names of fishycode plan 032 stood here until fishycode plan 099 (2026-12-29).

.rb_warned <- new.env(parent = emptyenv())

# A renamed argument of a function that keeps its name, warned once a session
.rb_renamed_arg <- function(fun, old, new, also = NULL) {
  key <- paste0(fun, "(", old, ")")
  if (!isTRUE(.rb_warned[[key]])) {
    assign(key, TRUE, envir = .rb_warned)
    warning(
      sprintf(
        "`%s(%s = )` is now `%s = `%s. The old name still works but will be removed in the next release.",
        fun,
        old,
        new,
        if (is.null(also)) "" else paste0(", ", also)
      ),
      call. = FALSE
    )
  }
  invisible(NULL)
}

# For tests: forget which old arguments have warned this session.
.rb_reset_renamed <- function() rm(list = ls(.rb_warned), envir = .rb_warned)

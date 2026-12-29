# Two character vectors, dates and times, as one POSIXct vector; an impossible leap day is NA.
.rb_timestamp <- function(
  date,
  time,
  tz = "GMT",
  format = "%d/%m/%Y %H:%M:%S"
) {
  # Input checks
  if (!is.character(date)) {
    stop("'date' must be a character vector.", call. = FALSE)
  }
  if (!is.character(time)) {
    stop("'time' must be a character vector.", call. = FALSE)
  }
  if (length(date) != length(time)) {
    stop("'date' and 'time' must be the same length.", call. = FALSE)
  }
  if (!is.character(tz) || length(tz) != 1) {
    stop("'tz' must be a single character string.", call. = FALSE)
  }
  if (!is.character(format) || length(format) != 1) {
    stop("'format' must be a single character string.", call. = FALSE)
  }

  x <- paste(date, time)
  ts <- as.POSIXct(x, tz = tz, format = format)

  # Leap day check (for format "%d/%m/%Y" or similar)
  leap_day_issues <- rep(FALSE, length(date))
  if (grepl("%d/%m/%Y", format, fixed = TRUE)) {
    day_month_year <- regmatches(
      date,
      regexec("^(\\d{2})/(\\d{2})/(\\d{4})$", date)
    )
    for (i in seq_along(day_month_year)) {
      dmy <- day_month_year[[i]]
      if (length(dmy) == 4) {
        dd <- as.integer(dmy[2])
        mm <- as.integer(dmy[3])
        yyyy <- as.integer(dmy[4])
        # Check for 29/02 in non-leap year
        if (dd == 29 && mm == 2) {
          is_leap <- (yyyy %% 4 == 0 & yyyy %% 100 != 0) | (yyyy %% 400 == 0)
          if (!is_leap) {
            leap_day_issues[i] <- TRUE
            ts[i] <- NA
          }
        }
      }
    }
    if (any(leap_day_issues)) {
      warning(
        "Some dates had 29/02 on non-leap years and were set to NA.",
        call. = FALSE
      )
    }
  }

  if (any(is.na(ts))) {
    warning(
      "Some date-time combinations could not be converted. Check your format: ",
      format,
      call. = FALSE
    )
  }
  ts
}
# For each pair of times, whether they lie in different calendar years.
.rb_crosses_year <- function(datetime1, datetime2) {
  # Check same class
  if (!inherits(datetime1, class(datetime2))) {
    stop("datetime1 and datetime2 must be of the same class.")
  }
  # For POSIXct, check timezones
  if (inherits(datetime1, "POSIXt")) {
    tz1 <- attr(datetime1, "tzone")
    tz2 <- attr(datetime2, "tzone")
    # If tzone not set, default to ""
    if (is.null(tz1)) {
      tz1 <- ""
    }
    if (is.null(tz2)) {
      tz2 <- ""
    }
    if (!identical(tz1, tz2)) {
      stop("datetime1 and datetime2 must have the same timezone.")
    }
  }
  # Check length
  if (length(datetime1) != length(datetime2)) {
    stop("datetime1 and datetime2 must be of the same length.")
  }
  # Extract years
  year1 <- as.integer(format(datetime1, "%Y"))
  year2 <- as.integer(format(datetime2, "%Y"))
  # Return logical vector
  return(year1 != year2)
}
#' Check for fishing trips that cross calendar years
#'
#' Warns if any trip in an eflalo table starts in one year and lands in
#' another: `vmstools::splitAmongPings()` does not handle such trips, so they
#' should be split first. Departure and landing timestamps are added where
#' missing, from the date and the time columns.
#'
#' @param eflalo A data frame with `FT_DDAT`, `FT_DTIME`, `FT_LDAT` and
#'   `FT_LTIME` (departure and landing date and time), or the combined
#'   `FT_DDATIM` and `FT_LDATIM`.
#'
#' @return `eflalo`, invisibly, with the timestamp columns added where they
#'   were missing.
#'
#' @examples
#' eflalo <- data.frame(
#'   FT_DDAT = c("31/12/2022", "01/01/2023"),
#'   FT_DTIME = c("23:50:00", "10:00:00"),
#'   FT_LDAT = c("01/01/2023", "01/01/2023"),
#'   FT_LTIME = c("00:30:00", "12:00:00")
#' )
#' rb_check_trip_crosses_year(eflalo)
#'
#' # Example with a trip crossing year
#' eflalo2 <- data.frame(
#'   FT_DDAT = "31/12/2024",
#'   FT_DTIME = "23:59:00",
#'   FT_LDAT = "01/01/2025",
#'   FT_LTIME = "00:30:00"
#' )
#' rb_check_trip_crosses_year(eflalo2)
#'
#' # Example using UTC and ISO format
#' eflalo3 <- data.frame(
#'   FT_DDAT = "2024-12-31",
#'   FT_DTIME = "23:59:59",
#'   FT_LDAT = "2025-01-01",
#'   FT_LTIME = "00:00:01"
#' )
#' rb_check_trip_crosses_year(eflalo3)
#'
#' @export
rb_check_trip_crosses_year <- function(eflalo) {
  # Input checks
  if (!is.data.frame(eflalo)) {
    stop("'eflalo' must be a data.frame.")
  }
  required_cols <- c("FT_DDAT", "FT_DTIME", "FT_LDAT", "FT_LTIME")
  missing_cols <- setdiff(required_cols, colnames(eflalo))
  if (length(missing_cols) > 0) {
    stop(sprintf(
      "Missing required columns: %s",
      paste(missing_cols, collapse = ", ")
    ))
  }

  # Add (if necessary) combined POSIXct columns
  if (!"FT_DDATIM" %in% colnames(eflalo)) {
    eflalo$FT_DDATIM <- .rb_timestamp(eflalo$FT_DDAT, eflalo$FT_DTIME)
  }
  if (!"FT_LDATIM" %in% colnames(eflalo)) {
    eflalo$FT_LDATIM <- .rb_timestamp(eflalo$FT_LDAT, eflalo$FT_LTIME)
  }

  # Check for trips that cross the year using .rb_crosses_year()
  crosses_year <- .rb_crosses_year(eflalo$FT_DDATIM, eflalo$FT_LDATIM)
  if (any(crosses_year, na.rm = TRUE)) {
    warning(
      "There are trips that cross the year. This is not accounted for in splitAmongPings. Consider splitting those trips into half"
    )
  }
  invisible(eflalo)
}

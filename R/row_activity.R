# row_activity.R — the activity row of the flow diagram: what was the vessel doing?

#' What was the vessel doing?
#'
#' A row of the fishing-activity flow. Every ping at sea gets a word for what the vessel does, the section of the voyage it
#' lies in, and whether it is fishing.
#'
#' **The words**, the same for every gear: `"steaming"`, `"waiting"`, `"setting"`, `"towing"`, `"hauling"` and `"jigging"`.
#' They say what the vessel does. What the gear does while the vessel is away, soaking, belongs to the set and not to a
#' ping. Searching has no word of its own: where a midwater trawler is read as searching, the word is `"steaming"`.
#'
#' **The section** is `"outbound"`, `"operation"`, `"between"` (two operations), `"homebound"`, or `"no operation"` for a
#' voyage in which none was found.
#'
#' **Fishing** is towing for a trawl or a dredge, hauling for a longline, nets and pots, and jigging. For a demersal seine
#' it is from the middle of the setting, when the net goes out, until the ropes are closed (`"towing"`), which is what the
#' logbook it was held against records; hauling the ropes in is not. Some logbooks count a seine's whole operation: for
#' those, take the words in `activity`. Otherwise setting is never fishing.
#'
#' **No speed is asked for.** Each vessel's fishing speed comes from its own speeds with that gear
#' ([rb_create_fishing_ranges()]). A vessel with too few pings to show one, whose own is far below that of the others
#' with the same gear, or whose usual speed of the work is above the middle vessel's upper limit (its steaming, taken for the
#' work), takes the middle one of the others. So give each gear its own code: a boat with a slow trawl and a
#' fast one then has a speed for each.
#'
#' **The log comes first.** Where [rb_record()] has put a ping in a logged tow, haul or jigging, the vessel is at that work if
#' its speed is its fishing speed, or if the voyage read whole says so. Otherwise the word is what the voyage or the speed
#' gave: a logged haul may hold some steaming. In a logged setting the vessel is setting. A demersal seine's logged tow is
#' fishing throughout. A record with a date alone, or one that covers several operations, decides nothing here. Outside the
#' logged times the pings are read as if there were no log, so a haul nobody logged is still found.
#'
#' `activity_basis` says what answered:
#'
#' * `"record"`: a logged time;
#' * `"voyage"`: the voyage read whole, for trawls, dredges, demersal seines, longlines and nets. The parts have an order,
#'   such as that a trawl is set, then towed, then hauled, and a part is seldom very short. For longlines and seines the
#'   shape of the track speaks too, and a net's setting is known by its place, where the vessel hauls hours or days later.
#'   So is its hauling: a vessel lying still within 300 m of ground it ran at speed 4 to 120 hours before, where it can have
#'   set its nets, is hauling, and one lying still elsewhere is waiting. With a trawl or a dredge an operation holds a tow:
#'   one with less than 25 minutes of towing, 5 for a dredge, is none, since most such are a vessel slowing down near a
#'   harbour. How far from port a ping is, as a share of the voyage's farthest, speaks too, since the vessel mostly works
#'   far out; where `voyage_basis` says that a voyage starts or ends in a silence, it does not. And a demersal seine's
#'   voyages are read twice, the second time with how much that vessel turned in each part of the first reading. The
#'   reading is made for a longline that lies on the bottom and is hauled slowly, not for a drifting one;
#' * `"speed"`: the vessel's fishing speed alone, for pots, jigs and other gear;
#' * `"none"`: undecided. The gear is not known, or is one that no method here can read (a purse seine), or the ping has no
#'   speed.
#'
#' A purse seine is fishing in its logged operation, though which part of it the ping is in is not told, and undecided
#' elsewhere.
#'
#' `fishing_basis` says the same, or `"in_port"`, or `"given"` where the pings came with an answer of the user's own.
#'
#' **The answers side by side.** `fishing` is the best answer there is, the log first. Two more stand beside it, for the pings
#' with an answer of the user's own too, so that you can choose, or see what the choice does to the hours:
#'
#' * `fishing_track`: as if there were no log at all, the voyage read whole or the speed;
#' * `fishing_speed`: the vessel's fishing speed alone, for every gear but a purse seine.
#'
#' `fishing` against `fishing_track` shows what the logged times do; `fishing_track` against `fishing_speed`, what reading the
#' voyage whole does. For pots, jigs and other gear those two are the same. Every row after this one takes the pings you give
#' it, so the effort of another answer is the sum of `hours` over it.
#'
#' **The hauls are numbered.** `haul_id` counts the unbroken stretches of `fishing` in each voyage, from 1. Where the pings have
#' the `record_id` of [rb_record()], a logged haul is one haul, even if the vessel was read as steaming in the middle of it, and
#' the next logged one is another. A dredger turns round between two tows and hardly slows, so outside the logged times a
#' dredger's stretch is split at each sharp turn: 90 degrees or more, and the sharpest within five minutes either side. The
#' hours are not touched by it. `haul_id` is empty where `fishing` is not `TRUE`, and for a purse seine, whose logged operations
#' have their `record_id`.
#'
#' @section How sure is the number of hauls:
#' Less than the hours are. Two hauls with little between them are easily read as one, and a pause in a haul splits it. Of 100
#' logged hauls of a national fleet, this many were found as one stretch that held no other haul: Norway lobster trawl 89,
#' midwater trawl 84, longline 83, bottom trawl 69, nets 43, shrimp trawl 41. For the dredge it was 58, and 11 without the split at
#' the turns; but 28 of 100 tows were still run together and 18 split in two or more. That is measured on one fleet. On 17 tows of
#' six small Portuguese dredgers, which turn within the tow, the split made many pieces of one tow: there, count the stretches
#' of `fishing` instead.
#' For pots, jigs and other gear a number is a stretch at the working speed, not a string of pots.
#'
#' @section How sure is it:
#' Not equally for every gear, and logged or measured times are better wherever there are any. What follows is of the pings
#' with no logged time. The function was held against a national fleet's logged times in four years, on the days on which
#' every haul has its times, and against Norway's skippers' reports of 2023, with a ping every ten minutes. *Wrong* is the
#' share of all hours at sea on those days that it called fishing and the log did not, or the other way round.
#'
#' * **bottom trawls**: 104 % of the logged hours, and 9 % of the hours at sea wrong (6 % for Norway lobster, 8 % for shrimp,
#'   10 % for fish). In Norway 96 to 110 %, and 14 to 15 % wrong;
#' * **longlines**: 104 %, and 10 % wrong (9 to 15 %, by the way the line is baited and stored). In Norway 98 %, and 16 %
#'   wrong;
#' * **midwater trawls**: 112 %, and 13 % wrong; in Norway 93 %, and 7 % wrong. Most of what is too much is searching at the
#'   speed of the tow, far from any logged haul;
#' * **dredges**: 126 %, and 19 % wrong. The boats go as fast between the hauls as in them, which no speed can part. Do not
#'   trust the hours alone;
#' * **demersal seines**: 107 %, and 21 % wrong. The sum is near, but which hours they are is often wrong. Norway's reports
#'   count the whole operation, of which this is 58 %;
#' * **nets**: 114 %, and 19 % wrong, but many of the logs enter the working day, steaming between the nets and all, and cannot
#'   judge them. On a gillnet survey that wrote down when each hauling began and where the net lay, 92 % of the hauling was
#'   found. On public tracks, a person's label on each ping, 16 % of the pings were wrong in Madagascar and 20 % in Denmark
#'   (38 % on the one boat with trammel nets);
#' * **pots**, by the speed alone: on six public sets with the hauling labelled 2, 4, 5, 7, 8 and 15 % of the pings were
#'   wrong. Mostly it is too much: a boat that creeps or waits at the speed it hauls at;
#' * **passive gear of a kind not given**: one public set, five boats in Italy, read here as nets. A person labelled each ping,
#'   and 11 % of the pings were wrong. It says nothing certain about nets or about pots.
#'
#' With a ping an hour or less often the short parts fall between the pings.
#'
#' @param pings The pings from [rb_gear()]: a data frame or a lazy DuckDB table with `vid`, `time`, `lon`, `lat`, `speed`
#'   (knots), `voyage_id` and `gear`. A voyage is taken to run from port to port, unless a column `voyage_basis`, from
#'   [rb_voyage()], says otherwise. If they have a column `fishing`, its answers are kept and only the empty ones filled.
#'   A column `phase`, from [rb_record()], holds the logged times. Flagged pings are left out, and get empty columns. Hand in all of a vessel's voyages together: its speeds are read from
#'   them all, and nets are hauled on a later voyage than they were set: a voyage alone does not show where they stand.
#' @param gears Which kind of gear each of your gears is: `gear` and `gear_class`, one of `"trawl"` (any bottom trawl),
#'   `"pelagic"` (midwater trawl), `"dredge"`, `"seine"` (demersal seine), `"line"` (longline), `"nets"` (set nets),
#'   `"pots"`, `"jig"`, `"purse"` (purse seine) or `"other"`. `NULL`, the default, where `gear` holds these words or ICES
#'   gear or metier codes, such as `OTB` or `OTB_DEF_>=120_0_0`.
#' @param window_s Half the speed window, in seconds: a ping's speed is read as the median of the vessel's speeds in the
#'   voyage within `window_s` either side. 300, five minutes, by default; 0 reads each ping's own. It matters for `"pots"`,
#'   `"jig"` and `"other"`, whose fishing is told by the speed alone: too long a window runs a short haul together with the
#'   steaming beside it, too short a one lets a single odd speed through. Where the pings are further apart than the
#'   window nothing is smoothed: with a ping every ten minutes, 600 did a little better than 300. For the other
#'   gears, read voyage by voyage, it only goes into the vessel's fishing speed, and seldom changes the answer.
#' @param save_to A folder. The table behind the row is written there as `fishing_range.parquet`: for each vessel and gear
#'   the fishing speed (`speed_min`, `speed_max`, and `range_basis`: `"own"`, `"others"` or `"none"`), and, where the
#'   voyage was read whole, the cruising speed and the speed of the work it was read at (`cruising_kn`, `work_kn`). The
#'   default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `activity`, `activity_basis`, `section`, `fishing` (`TRUE`,
#'   `FALSE`, or `NA` for undecided), `fishing_basis`, `fishing_track`, `fishing_speed` and `haul_id`.
#' @references
#' Joo, R., et al. (2013) Hidden Markov models: the best models for forager movements? PLoS ONE 8, e71246.
#' \doi{10.1371/journal.pone.0071246}
#' @family rows of the flow
#' @seealso [rb_effort()], the row after.
#' @export
#' @examples
#' # an invented voyage, a ping a minute: out, the trawl set, towed for two hours and hauled, and home
#' set.seed(1)
#' kn <- rep(c(9, 4.5, 3, 1.2, 9), c(60, 10, 120, 12, 60)) * exp(rnorm(262, 0, 0.08))
#' pings <- data.frame(
#'   vid = 1, voyage_id = 1, gear = "OTB", time = as.POSIXct("2024-06-01", tz = "UTC") + 60 * seq_along(kn),
#'   lon = -20 + cumsum(kn) / 60 / 26, lat = 64, speed = kn
#' )
#' out <- rb_activity(pings)
#' table(out$activity, out$section)
#' # the hours fished
#' sum(rb_effort(out)$hours[out$fishing])
rb_activity <- function(
  pings,
  gears = NULL,
  window_s = 300,
  save_to = NULL
) {
  if (
    !(is.numeric(window_s) &&
      length(window_s) == 1 &&
      is.finite(window_s) &&
      window_s >= 0)
  ) {
    rlang::abort(
      "`window_s` must be one number of seconds, 0 or more: how far either side of a ping its speed is read over."
    )
  }
  proto <- .rb_check_input(
    pings,
    "rb_activity",
    types = c(
      time = "time",
      lon = "numeric",
      lat = "numeric",
      speed = "numeric"
    )
  )
  have <- names(proto)
  again <- intersect(
    c(
      "activity",
      "activity_basis",
      "section",
      "fishing_basis",
      "fishing_track",
      "fishing_speed",
      "haul_id"
    ),
    have
  )
  if (length(again)) {
    rlang::abort(c(
      sprintf(
        "`pings` already has %s.",
        paste0("`", again, "`", collapse = ", ")
      ),
      i = "rb_activity() has probably been run on it already; drop those columns to run it again."
    ))
  }
  given <- "fishing" %in% have
  if (given && !is.logical(proto$fishing)) {
    rlang::abort("`fishing` must be TRUE, FALSE or NA.")
  }
  logged <- "phase" %in% have
  if (logged && !(is.character(proto$phase) || is.logical(proto$phase))) {
    rlang::abort("`phase` must be the words that `rb_record()` gives.")
  }
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings, gears)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  usable <- .rb_usable_sql(have)
  kinds <- .rb_gear_kinds(p, gears)
  kinds <- .rb_register(con, kinds)
  # the pings to read, one a vessel and time, in the order they are read in. `rb_g` numbers a vessel with one gear: a
  # trawler tows for Norway lobster at 2.5 knots and for fish at 3.7
  x <- .rb_temp_table(
    con,
    sprintf(
      "
WITH a AS (SELECT DISTINCT ON (p.vid, p.time) p.vid, p.time, p.voyage_id, CAST(p.lon AS DOUBLE) AS lon,
                  CAST(p.lat AS DOUBLE) AS lat, CAST(p.speed AS DOUBLE) AS speed, p.gear, k.rb_kind, %s AS told,
                  %s AS ported, %s AS record, %s AS given
           FROM (SELECT * FROM (%s) WHERE %s) p JOIN %s k ON k.gear = p.gear
           WHERE p.voyage_id IS NOT NULL AND p.speed IS NOT NULL AND isfinite(p.speed) AND k.rb_kind <> 'purse'
           ORDER BY p.vid, p.time),
b AS (SELECT *, %s AS smooth FROM a)
SELECT row_number() OVER (ORDER BY vid, gear, time) AS rb_k, dense_rank() OVER (ORDER BY vid, gear) AS rb_g, *,
       epoch(time) AS e
FROM b ORDER BY rb_k",
      # the word of the logged time a ping lies in, where it is a word of its gear
      if (logged) {
        sprintf(
          "CASE WHEN k.rb_kind IN (%s) THEN CASE WHEN CAST(p.phase AS VARCHAR) = 'tow' THEN 'towing' END
                WHEN k.rb_kind = 'jig' THEN CASE WHEN CAST(p.phase AS VARCHAR) = 'jig' THEN 'jigging' END
                WHEN k.rb_kind <> 'other' THEN CASE CAST(p.phase AS VARCHAR) WHEN 'haul' THEN 'hauling' WHEN 'set' THEN 'setting' END END",
          paste0("'", c(.rb_kinds_towed, "seine"), "'", collapse = ", ")
        )
      } else {
        "CAST(NULL AS VARCHAR)"
      },
      # a voyage known to start or end in a silence has no port there to measure from
      if ("voyage_basis" %in% have) {
        "coalesce(CAST(p.voyage_basis AS VARCHAR) = 'port_calls', FALSE)"
      } else {
        "TRUE"
      },
      if (logged && "record_id" %in% have) {
        "CAST(p.record_id AS VARCHAR)"
      } else {
        "CAST(NULL AS VARCHAR)"
      },
      if (given) "p.fishing" else "CAST(NULL AS BOOLEAN)",
      .rb_sql(p),
      usable,
      kinds,
      sub(
        "PARTITION BY vid",
        "PARTITION BY vid, gear, voyage_id",
        .rb_speed_smooth_sql("speed", window_s),
        fixed = TRUE
      )
    )
  )
  groups <- .rb_activity_ranges(con, x)
  read <- .rb_activity_read(con, x, groups)
  if (!is.null(save_to)) {
    own <- dplyr::left_join(read$kn, groups, by = "rb_g")
    .rb_save(
      dplyr::select(
        own,
        "vid",
        "gear",
        gear_class = "rb_kind",
        "speed_min",
        "speed_max",
        "range_basis",
        "cruising_kn",
        "work_kn"
      ),
      save_to,
      "fishing_range",
      con,
      order = c("vid", "gear")
    )
  }
  cols <- paste0(
    "p.",
    DBI::dbQuoteIdentifier(con, setdiff(colnames(p), "fishing")),
    collapse = ", "
  )
  # what the user has said stands
  own <- if (given) "p.rb_ok AND p.fishing IS NOT NULL" else "FALSE"
  # a purse seine is read by its log alone
  purse <- if (logged) {
    sprintf(
      "p.rb_vid IS NOT NULL AND CAST(p.phase AS VARCHAR) = 'operation' AND p.gear IN (SELECT gear FROM %s WHERE rb_kind = 'purse')",
      kinds
    )
  } else {
    "FALSE"
  }
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "
SELECT %s, r.activity, CASE WHEN p.rb_ok AND p.voyage_id IS NOT NULL THEN coalesce(r.basis, 'none') END AS activity_basis,
       r.section,
       CASE WHEN %s THEN %s WHEN p.rb_ok AND p.voyage_id IS NULL THEN FALSE WHEN %s THEN TRUE ELSE r.fishing END AS fishing,
       CASE WHEN %s THEN 'given' WHEN p.rb_ok AND p.voyage_id IS NULL THEN 'in_port' WHEN %s THEN 'record'
            WHEN p.rb_ok THEN coalesce(r.basis, 'none') END AS fishing_basis,
       CASE WHEN p.rb_ok AND p.voyage_id IS NULL THEN FALSE ELSE r.track END AS fishing_track,
       CASE WHEN p.rb_ok AND p.voyage_id IS NULL THEN FALSE ELSE r.by_speed END AS fishing_speed,
       r.haul_id
FROM (SELECT *, coalesce(%s, FALSE) AS rb_ok, CASE WHEN rb_ok AND voyage_id IS NOT NULL THEN vid END AS rb_vid
      FROM (%s)) p
LEFT JOIN %s r ON r.vid = p.rb_vid AND r.time = p.time",
      cols,
      own,
      if (given) "p.fishing" else "NULL",
      purse,
      own,
      purse,
      usable,
      .rb_sql(p),
      read$table
    ))
  )
  .rb_row_out(out, pings, con)
}

.rb_kinds <- c(
  "trawl",
  "pelagic",
  "dredge",
  "seine",
  "line",
  "nets",
  "pots",
  "jig",
  "purse",
  "other"
)
.rb_kinds_whole <- c("trawl", "pelagic", "dredge", "seine", "line", "nets")
.rb_kinds_towed <- c("trawl", "pelagic", "dredge")

# ICES gear codes, by the kind of gear
.rb_kind_codes <- c(
  OTB = "trawl",
  OTT = "trawl",
  PTB = "trawl",
  TBB = "trawl",
  TBN = "trawl",
  TBS = "trawl",
  OTG = "trawl",
  TB = "trawl",
  OTM = "pelagic",
  PTM = "pelagic",
  TM = "pelagic",
  DRB = "dredge",
  HMD = "dredge",
  DRH = "dredge",
  SDN = "seine",
  SSC = "seine",
  SPR = "seine",
  SX = "seine",
  LLS = "line",
  LLD = "line",
  LL = "line",
  GNS = "nets",
  GTR = "nets",
  GTN = "nets",
  GN = "nets",
  GEN = "nets",
  GND = "nets",
  FPO = "pots",
  LHP = "jig",
  LHM = "jig",
  PS = "purse",
  PS1 = "purse",
  PS2 = "purse",
  LA = "purse"
)

# Which kind each gear of the pings is: a data frame `gear`, `rb_kind`, the gears not known left out, with a warning that
# says what follows (`then`; NULL for none)
.rb_gear_kinds <- function(
  p,
  gears,
  call = rlang::caller_env(),
  then = "Their pings are left undecided."
) {
  g <- dplyr::pull(
    dplyr::collect(dplyr::distinct(dplyr::select(p, "gear"))),
    "gear"
  )
  g <- sort(g[!is.na(g)])
  if (is.null(gears)) {
    code <- toupper(sub("_.*", "", as.character(g)))
    kind <- ifelse(
      g %in% .rb_kinds,
      as.character(g),
      unname(.rb_kind_codes[code])
    )
  } else {
    if (!(is.data.frame(gears) || inherits(gears, "tbl_lazy"))) {
      rlang::abort(
        "`gears` must be a data frame or a lazy DuckDB table.",
        call = call
      )
    }
    miss <- setdiff(c("gear", "gear_class"), colnames(gears))
    if (length(miss)) {
      rlang::abort(
        sprintf(
          "`gears` must have %s.",
          paste0("`", miss, "`", collapse = " and ")
        ),
        call = call
      )
    }
    gears <- dplyr::collect(dplyr::distinct(dplyr::select(
      dplyr::ungroup(gears),
      "gear",
      "gear_class"
    )))
    gears <- gears[!is.na(gears$gear), ]
    if (anyDuplicated(gears$gear)) {
      rlang::abort("`gears` must have one row for each `gear`.", call = call)
    }
    odd <- setdiff(gears$gear_class, c(.rb_kinds, NA))
    if (length(odd)) {
      rlang::abort(
        c(
          sprintf(
            "`gear_class` must be one of %s.",
            paste0("\"", .rb_kinds, "\"", collapse = ", ")
          ),
          x = sprintf("It has %s.", paste0("\"", odd, "\"", collapse = ", "))
        ),
        call = call
      )
    }
    kind <- as.character(gears$gear_class[match(g, gears$gear)])
  }
  if (anyNA(kind) && !is.null(then)) {
    rlang::warn(c(
      sprintf(
        "The kind of gear is not known for: %s.",
        toString(utils::head(g[is.na(kind)], 10))
      ),
      i = paste(then, "`gears` can say what kind they are.")
    ))
  }
  data.frame(gear = g, rb_kind = as.character(kind))[!is.na(kind), ]
}

# Each vessel's fishing speed with each kind of gear, from its own speeds smoothed over `window_s`
.rb_activity_ranges <- function(con, x) {
  g <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT rb_g, vid, gear, rb_kind, count(*) AS n FROM %s GROUP BY ALL ORDER BY rb_g",
      x
    )
  )
  if (!nrow(g)) {
    return(cbind(
      g,
      speed_min = numeric(0),
      speed_max = numeric(0),
      mode = numeric(0),
      range_basis = character(0)
    ))
  }
  one <- function(towed) {
    rb_create_fishing_ranges(
      dplyr::tbl(
        con,
        dplyr::sql(sprintf(
          "SELECT rb_g AS vid, time, smooth AS speed, %s AS towed FROM %s WHERE %s (rb_kind IN (%s))",
          towed,
          x,
          if (towed) "" else "NOT",
          paste0("'", .rb_kinds_towed, "'", collapse = ", ")
        ))
      ),
      method = if (towed) "mode" else "valley",
      towed = towed
    ) |>
      dplyr::collect()
  }
  # what the ranges are made in goes with this row, not with the session
  r <- .rb_adopt(con, rbind(one(TRUE), one(FALSE)))
  i <- match(g$rb_g, r$vid)
  g$speed_min <- r$speed_min_kn[i]
  g$speed_max <- r$speed_max_kn[i]
  g$mode <- r$mode_kn[i]
  g$range_basis <- ifelse(is.na(g$speed_max), "none", "own")
  # too few pings to show a speed, one far below the others' (a boat that mostly lay still), or a usual speed of the work
  # above the middle boat's upper limit (its steaming, taken for the work): the middle of the others', those with the same
  # gear, or where none of them shows one, the same kind of gear
  for (by in c("gear", "rb_kind")) {
    for (k in unique(g[[by]])) {
      j <- which(g[[by]] == k & g$range_basis != "others")
      v <- log(g$speed_max[j])
      q <- stats::quantile(v, c(.25, .75), na.rm = TRUE, names = FALSE)
      low <- !is.na(v) & v < q[1] - 1.5 * (q[2] - q[1])
      fast <- (g$mode[j] > stats::median(g$speed_max[j], na.rm = TRUE)) %in%
        TRUE
      good <- j[!is.na(v) & !low & !fast]
      bad <- j[is.na(v) | ((low | fast) & by == "gear")]
      if (length(good) && length(bad)) {
        for (m in c("speed_min", "speed_max", "mode")) {
          g[[m]][bad] <- stats::median(g[[m]][good])
        }
        g$range_basis[bad] <- "others"
      }
    }
  }
  g
}

# A seine's net goes out half-way through the laying of the ropes: the second half, by time, of each setting
.rb_net_is_out <- function(voyage, e, setting) {
  run <- dplyr::consecutive_id(voyage, setting)
  half <- (stats::ave(e, run, FUN = min) + stats::ave(e, run, FUN = max)) / 2
  setting & e >= half
}

# Which haul each fishing ping is in: the unbroken stretches of them in a voyage. A logged haul is one, however its pings
# were read, and the next logged one is another. A dredger turns round between two tows and hardly slows, so outside the logged
# times its stretches are parted where it turns
.rb_number_hauls <- function(d, fishing, kind) {
  n <- length(fishing)
  fishing <- fishing %in% TRUE
  if (!any(fishing)) {
    return(rep(NA_integer_, n))
  }
  opens <- fishing &
    c(TRUE, !fishing[-n] | d$voyage_id[-1] != d$voyage_id[-n])
  record <- ifelse(is.na(d$told), NA, d$record)
  # the logged haul last seen in the stretch: another one opens a new haul
  k <- which(fishing & !is.na(record))
  m <- length(k)
  if (m > 1) {
    same <- cumsum(opens)[k]
    other <- record[k[-1]] != record[k[-m]]
    opens[k[-1][other & same[-1] == same[-m]]] <- TRUE
  }
  if (kind == "dredge") {
    opens <- opens | (fishing & is.na(d$told) & .rb_turns_round(d))
  }
  haul <- cumsum(opens)
  haul[!fishing] <- NA
  # the stretches of one logged haul are one haul
  if (m > 1) {
    key <- paste(d$voyage_id[k], record[k])
    first <- haul[k][match(key, key)]
    to <- seq_len(max(haul, na.rm = TRUE))
    to[haul[k]] <- pmin(to[haul[k]], first)
    haul <- to[haul]
  }
  haul
}

# Where a dredger turns round: its sharpest turn within five minutes, of `.rb_turn_round` degrees or more, by the way made good
# over the three minutes before and after
.rb_turn_round <- 90
.rb_turns_round <- function(d) {
  xy <- .rb_vp_to_metres(d)
  turn <- voyage_turn_cpp(d$e, xy[, 1], xy[, 2], d$voyage_id, 180, 40, 1200)
  turn[is.na(turn)] <- 0
  out <- logical(length(turn))
  # a voyage's pings lie apart from the next one's
  z <- d$e - min(d$e) + d$voyage_id * (diff(range(d$e)) + 601)
  for (i in which(turn >= .rb_turn_round)) {
    j <- (findInterval(z[i] - 300, z, left.open = TRUE) + 1):findInterval(
      z[i] + 300,
      z
    )
    out[i] <- i == j[which.max(turn[j])]
  }
  out
}

# Every vessel read, some at a time, the answers in a table of their own: vid, time, activity, section, fishing, basis
.rb_activity_read <- function(con, x, groups, batch = 5e5) {
  kn <- data.frame(
    rb_g = groups$rb_g,
    cruising_kn = rep(NA_real_, nrow(groups)),
    work_kn = rep(NA_real_, nrow(groups))
  )
  answers <- .rb_temp_table(
    con,
    "SELECT CAST(NULL AS BIGINT) AS rb_k, '' AS activity, '' AS section, FALSE AS fishing, '' AS basis, FALSE AS track,
            FALSE AS by_speed, CAST(NULL AS INTEGER) AS haul WHERE FALSE"
  )
  for (b in split(
    seq_len(nrow(groups)),
    floor(cumsum(as.numeric(groups$n)) / batch)
  )) {
    d <- DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT rb_k, rb_g, rb_kind, CAST(voyage_id AS VARCHAR) AS voyage_id, e, lon, lat, speed, smooth, told, ported, record, given
         FROM %s WHERE rb_g BETWEEN %.0f AND %.0f ORDER BY rb_k",
        x,
        groups$rb_g[b[1]],
        groups$rb_g[b[length(b)]]
      )
    )
    rows <- split(seq_len(nrow(d)), d$rb_g)
    a <- lapply(b, function(i) {
      g <- groups[i, ]
      one <- d[rows[[as.character(g$rb_g)]], ]
      one$voyage_id <- dplyr::consecutive_id(one$voyage_id)
      whole <- g$rb_kind %in% .rb_kinds_whole
      if (is.na(g$speed_max) && g$rb_kind != "seine") {
        # no speed to go by: the log alone, where there is one
        one$haul <- .rb_number_hauls(
          one,
          dplyr::coalesce(one$given, one$told != "setting", FALSE),
          g$rb_kind
        )
        one <- one[!is.na(one$told) | !is.na(one$haul), ]
        return(
          if (nrow(one)) {
            data.frame(
              rb_k = one$rb_k,
              activity = one$told,
              section = ifelse(is.na(one$told), NA, "operation"),
              fishing = one$told != "setting",
              basis = ifelse(is.na(one$told), NA, "record"),
              track = NA,
              by_speed = NA,
              haul = one$haul
            )
          }
        )
      }
      range <- c(g$speed_min, g$speed_max)
      r <- if (whole) {
        .rb_read_voyages(
          one,
          g$rb_kind,
          if (anyNA(range)) c(0, Inf) else range,
          g$mode
        )
      } else {
        .rb_read_by_speed(one, g$rb_kind, range)
      }
      kn[i, 2:3] <<- r$kn
      log <- !is.na(one$told)
      seine <- g$rb_kind == "seine"
      # which words are fishing; a seine fishes from when its net goes out until the ropes are closed
      fishes <- function(word) {
        word %in%
          c(
            "jigging",
            if (g$rb_kind %in% c(.rb_kinds_towed, "seine")) {
              "towing"
            } else {
              "hauling"
            }
          ) |
          (seine & .rb_net_is_out(one$voyage_id, one$e, word == "setting"))
      }
      in_range <- one$smooth >= range[1] & one$smooth <= range[2]
      track <- fishes(r$word)
      sure <- log &
        if (seine) {
          r$word != "setting"
        } else {
          one$told == "setting" | in_range
        }
      r$word[sure] <- one$told[sure]
      fishing <- fishes(r$word) | (seine & log)
      data.frame(
        rb_k = one$rb_k,
        activity = r$word,
        section = .rb_voyage_sections(
          one$voyage_id,
          one$e,
          r$operation | log
        ),
        fishing = fishing,
        basis = ifelse(log, "record", if (whole) "voyage" else "speed"),
        track = track,
        by_speed = in_range,
        haul = .rb_number_hauls(
          one,
          dplyr::coalesce(one$given, fishing),
          g$rb_kind
        )
      )
    })
    a <- do.call(rbind, a)
    if (!is.null(a)) {
      nm <- .rb_register(con, a)
      DBI::dbExecute(
        con,
        sprintf("INSERT INTO %s SELECT * FROM %s", answers, nm)
      )
    }
  }
  list(
    table = .rb_temp_table(
      con,
      sprintf(
        # the hauls numbered through the voyage, whatever gear each was made with
        "
WITH a AS (SELECT x.vid, x.time, x.voyage_id, x.rb_g, a.* EXCLUDE (rb_k) FROM %s x JOIN %s a USING (rb_k)),
h AS (SELECT vid, voyage_id, rb_g, haul, row_number() OVER (PARTITION BY vid, voyage_id ORDER BY min(time), rb_g) AS haul_id
      FROM a WHERE haul IS NOT NULL GROUP BY vid, voyage_id, rb_g, haul)
SELECT a.* EXCLUDE (voyage_id, rb_g, haul), CAST(h.haul_id AS INTEGER) AS haul_id
FROM a LEFT JOIN h ON h.vid = a.vid AND h.voyage_id = a.voyage_id AND h.rb_g = a.rb_g AND h.haul = a.haul",
        x,
        answers
      )
    ),
    kn = kn
  )
}

# voyage_parts.R — a voyage read whole, from port to port: which part of it is each ping in?
#
# The voyage model of the package fishymodel (2026.12.28.1, 745f93e; fishycode decisions 457 and 461), moved here
# 2026-12-29 (fishycode plan 099), internal: rb_activity() is its only caller. It is a hidden Markov model whose states
# have names beforehand, whose order is told rather than learned, and in which a part is seldom very short.
#
# Two things are read from the track itself. The first is the boat's two speeds, its cruising speed and the speed of its
# work, each the peak of its own speeds over all the voyages given; the speeds of the other parts are placed from those two
# by a word. The second is how long the work lasts: a tow, or the hauling of a line, may last from an eighth to four times
# what the table says, and for each voyage the length is taken under which its track is most likely. The most likely
# sequence of parts is then found for the whole voyage at once, in continuous time: the pings need not be evenly spaced.
#
# Left behind in fishymodel: a user's own lengths and speed range, and its reading of pots and other gear, which are read by
# the boat's own speeds alone (.rb_read_by_speed()): on pot boats abroad neither was clearly the better.
#
# Drafted with AI assistance (Claude); not yet checked by a person.

# What a gear's voyage is made of: how fast each part goes in words, how long it lasts, roughly and set by eye, and what
# may follow what (a row's shares are of what comes after it). `steps`: two or more where a very short stay is unlikely.
.rb_voyage_table <- function(kind) {
  part <- function(
    part,
    word,
    speed,
    minutes,
    steps = 1,
    starts = FALSE,
    operation = TRUE
  ) {
    data.frame(part, word, speed, minutes, steps, starts, operation)
  }
  outside <- function(running, slow, lying) {
    rbind(
      part(
        "running",
        "steaming",
        "cruising",
        running,
        starts = TRUE,
        operation = FALSE
      ),
      part(
        "slow running",
        "steaming",
        "between",
        slow,
        starts = TRUE,
        operation = FALSE
      ),
      part(
        "lying",
        "waiting",
        "hardly moving",
        lying,
        starts = TRUE,
        operation = FALSE
      )
    )
  }
  if (kind == "seine") {
    # laid out at cruising speed, closed at the work's and hauled in with the boat hardly moving
    parts <- rbind(
      outside(90, 20, 60),
      part("shooting", "setting", "cruising", 14, 2),
      part("towing", "towing", "work", 28, 3),
      part("hauling", "hauling", "hardly moving", 18, 2)
    )
    shares <- rbind(
      c(0, .3, .1, .6, 0, 0),
      c(.5, 0, .2, .3, 0, 0),
      c(.5, .3, 0, .2, 0, 0),
      c(0, 0, 0, 0, 1, 0),
      c(0, 0, 0, 0, 0, 1),
      c(.3, .15, .1, .45, 0, 0)
    )
    work <- "towing"
    kn <- c(8, 2)
  } else if (kind == "line") {
    # once the line is out the vessel waits, or runs back to it, until it hauls: the same set, in the same voyage
    parts <- rbind(
      outside(90, 20, 90),
      part("setting", "setting", "below cruising", 110, 4, starts = TRUE),
      part("back to the line", "steaming", "below cruising", 20),
      part("waiting", "waiting", "below the work", 120),
      part("hauling", "hauling", "work", 240, 2)
    )
    shares <- rbind(
      c(0, .25, .2, .5, 0, 0, .05),
      c(.4, 0, .2, .35, 0, 0, .05),
      c(.45, .25, 0, .25, 0, 0, .05),
      c(0, 0, 0, 0, .5, .4, .1),
      c(0, 0, 0, 0, 0, .35, .65),
      c(0, 0, 0, 0, .6, 0, .4),
      c(.4, .15, .15, .05, .2, .05, 0)
    )
    work <- "hauling"
    kn <- c(9, 1.5)
  } else if (kind == "nets") {
    # hauling alone; the setting is named afterwards, by its place
    parts <- rbind(
      outside(60, 15, 60),
      part("hauling", "hauling", "work", 60, 2, starts = TRUE)
    )
    shares <- rbind(
      c(0, .3, .2, .5),
      c(.4, 0, .1, .5),
      c(.4, .2, 0, .4),
      c(.5, .3, .2, 0)
    )
    work <- "hauling"
    kn <- c(8, 1)
  } else if (kind == "pelagic") {
    # a midwater trawl is shot more slowly than it is towed, and is long in hauling. The boat searches for fish as fast as
    # it tows, but less steadily, and with no hauling after it (fishycode decision 472)
    parts <- rbind(
      outside(90, 20, 60),
      part("shooting", "setting", "a little below the work", 30, 2),
      part("towing", "towing", "work", 200, 2),
      part("hauling", "hauling", "below the work", 90, 3),
      part(
        "searching",
        "steaming",
        "work",
        60,
        starts = TRUE,
        operation = FALSE
      )
    )
    shares <- rbind(
      c(0, .3, .1, .6, 0, 0, .3),
      c(.4, 0, .1, .5, 0, 0, 0),
      c(.4, .3, 0, .3, 0, 0, .3),
      c(0, 0, 0, 0, 1, 0, 0),
      c(0, 0, 0, 0, 0, 1, 0),
      c(.25, .2, .1, .45, 0, 0, .2),
      c(.4, 0, .1, .5, 0, 0, 0)
    )
    shares <- shares / rowSums(shares)
    work <- "towing"
    kn <- c(11, 3.7)
  } else {
    # a trawl or a dredge: shooting is a step above the tow, and hauling back is slower than it
    m <- if (kind == "dredge") c(4, 40, 5) else c(12, 200, 18)
    parts <- rbind(
      outside(90, 20, 60),
      part("shooting", "setting", "above the work", m[1], 2),
      part("towing", "towing", "work", m[2], 2),
      part("hauling", "hauling", "below the work", m[3], 2)
    )
    shares <- rbind(
      c(0, .3, .1, .6, 0, 0),
      c(.4, 0, .1, .5, 0, 0),
      c(.4, .3, 0, .3, 0, 0),
      c(0, 0, 0, 0, 1, 0),
      c(0, 0, 0, 0, 0, 1),
      c(.25, .2, .1, .45, 0, 0)
    )
    work <- "towing"
    kn <- c(10, if (kind == "dredge") 2 else 3.7)
  }
  dimnames(shares) <- list(parts$part, parts$part)
  list(
    parts = parts,
    follows = shares,
    work = work,
    usual_kn = c(cruising = kn[1], work = kn[2])
  )
}

.rb_vp_steady <- .2 # the spread of the log of a speed: cruising and towing are steady, everything else is loose
.rb_vp_loose <- .5
# Nets: the speed of the hauling as a share of the boat's own usual one, and its spread, from a gillnet survey that wrote down
# where each net lay and when its hauling began
.rb_vp_net_haul <- c(kn = .88, sd = .71)

# a word placed between the work's speed and cruising, in proportion
.rb_vp_place_speed <- function(word, work, cruise) {
  up <- function(share) work^(1 - share) * cruise^share
  unname(c(
    cruising = cruise,
    `below cruising` = up(2 / 3),
    between = up(1 / 2),
    `above the work` = up(1 / 3),
    work = work,
    `a little below the work` = .75 * work,
    `below the work` = work / 2,
    `hardly moving` = work / 4
  )[word])
}

# The peak of a vessel's speeds inside a range, and how wide it is. peak = FALSE takes the end of the range where the speeds
# still rise there: a boat that works a little outside it. peak = TRUE does not, for the cruising speed, where that end is
# only the slope of the work's own peak
.rb_vp_own_speed <- function(kn, lo, hi, peak = FALSE) {
  v <- log(kn[kn > .05])
  # one speed on every ping is a transmitter that tells none, not a boat's own speed
  if (
    length(v) < 50 ||
      diff(range(v)) == 0 ||
      !any(v > log(lo) & v < log(hi))
  ) {
    return(c(kn = NA, sd = NA))
  }
  d <- stats::density(v, bw = .9 * stats::sd(v) * length(v)^-.2, n = 2048)
  inside <- which(d$x >= log(lo) & d$x <= log(hi))
  if (peak) {
    inside <- inside[inside > 1 & inside < 2048]
    inside <- inside[
      d$y[inside] >= d$y[inside - 1] & d$y[inside] >= d$y[inside + 1]
    ]
  }
  if (!length(inside)) {
    return(c(kn = NA, sd = NA))
  }
  top <- inside[which.max(d$y[inside])]
  a <- top
  while (a > 1 && d$y[a] > d$y[top] / 10 && d$y[a - 1] <= d$y[a]) {
    a <- a - 1
  }
  b <- top
  while (b < 2048 && d$y[b] > d$y[top] / 10 && d$y[b + 1] <= d$y[b]) {
    b <- b + 1
  }
  c(kn = exp(d$x[top]), sd = (d$x[b] - d$x[a]) / 4.29)
}

# the matrix exponential, by scaling and squaring
.rb_vp_matrix_exp <- function(A) {
  s <- max(0, ceiling(log2(max(rowSums(abs(A))) + 1e-9)) + 4)
  A <- A / 2^s
  R <- term <- diag(nrow(A))
  for (k in 1:8) {
    term <- term %*% A / k
    R <- R + term
  }
  for (k in seq_len(s)) {
    R <- R %*% R
  }
  R
}

# How many times as long as the table says the work may last on a voyage
.rb_vp_times <- 2^(-3:2)

# The chance (log) of going from one step of a part to another over each of `gaps` half-minutes
.rb_vp_moves <- function(p, follows, gaps) {
  sub <- rep(seq_len(nrow(p)), p$steps)
  last <- cumsum(p$steps)
  first <- last - p$steps + 1
  Q <- matrix(0, length(sub), length(sub))
  for (i in seq_along(sub)) {
    s <- sub[i]
    rate <- p$steps[s] / p$minutes[s]
    if (i < last[s]) {
      Q[i, i + 1] <- rate
    } else {
      Q[i, first] <- Q[i, first] + rate * follows[s, ]
    }
    Q[i, i] <- Q[i, i] - rate
  }
  lapply(gaps, function(g) {
    log(pmax(.rb_vp_matrix_exp(Q * max(g, .2) / 2), 1e-12))
  })
}

# TRUE in the stretches of operation with less than `minutes` of towing. A ping stands for the time to its voyage's next one
.rb_vp_no_tow <- function(voyage, e, operation, towing, minutes) {
  dt <- c(diff(e), 0)
  dt[c(voyage[-1] != voyage[-length(voyage)], TRUE)] <- 0
  towed <- stats::ave(
    dt * towing,
    dplyr::consecutive_id(voyage, operation),
    FUN = sum
  )
  operation & towed < 60 * minutes
}

# One vessel's voyages: the part of each ping, and the speeds they were read at. `d` is in time order, its voyage_id whole
# numbers; `range` is where the peak of the work's speed is looked for, and `usual_work` its speed where none is seen (the
# seine takes neither: it closes at 2 knots). `d$ported`, where it is there, is TRUE for a voyage known to run from port to
# port. `near`, `set_line` and `turns`, what the track's shape says, are the function's own, for its later readings.
.rb_read_voyages <- function(
  d,
  gear,
  range = c(0, Inf),
  usual_work = NA,
  near = NULL,
  set_line = NULL,
  turns = NULL
) {
  table <- .rb_voyage_table(gear)
  p <- table$parts
  follows <- table$follows
  # a longline is read three times: the first reading finds the hauling, which then witnesses the setting, and the line set
  # then witnesses its own hauling
  if (gear == "line" && is.null(near)) {
    near <- .rb_vp_to_later_haul(
      d,
      .rb_read_voyages(d, gear, range, usual_work, near = NA)$part == "hauling"
    )
    set_line <- .rb_vp_to_set_line(
      d,
      .rb_read_voyages(d, gear, range, usual_work, near = near)$part ==
        "setting"
    )
  }
  # a seine is read twice: the first reading shows how much this boat turns in each part, which then witnesses the parts
  if (gear == "seine" && is.null(turns)) {
    k <- .rb_vp_turn_class(d)
    first <- .rb_read_voyages(d, gear, range, usual_work, turns = NA)$part
    turns <- list(class = k, says = .rb_vp_own_turns(k, first, p$part))
  }
  # the boat's two speeds, and every part placed from them by its word
  work <- table$usual_kn[["work"]]
  cruise <- table$usual_kn[["cruising"]]
  p$sd <- ifelse(
    p$part %in% c("running", "towing"),
    .rb_vp_steady,
    .rb_vp_loose
  )
  if (gear != "seine") {
    if (!is.na(usual_work)) {
      work <- usual_work
    }
    own <- .rb_vp_own_speed(d$speed, range[1], range[2])
    if (!is.na(own[["kn"]])) {
      work <- own[["kn"]]
      if (gear %in% c("trawl", "dredge")) {
        p$sd[p$part == "towing"] <- min(.35, max(.08, own[["sd"]]))
      }
    }
  }
  above <- switch(gear, line = c(7, 14), seine = c(5, 16), c(1.6 * work, 16))
  run <- .rb_vp_own_speed(d$speed, above[1], above[2], peak = TRUE)[["kn"]]
  if (!is.na(run)) {
    cruise <- run
  }
  p$kn <- .rb_vp_place_speed(p$speed, work, cruise)
  # nets are hauled at many speeds, down to a stop while the fish is cleared
  if (gear == "nets" && work >= .4) {
    k <- p$part == table$work
    p$kn[k] <- .rb_vp_net_haul[["kn"]] * work
    p$sd[k] <- .rb_vp_net_haul[["sd"]]
  }
  # a boat that hauls its nets while it lies still cannot be told from one that only lies: one part for both
  if (gear == "nets" && work < .4) {
    keep <- p$part != "lying"
    p$sd[p$part == table$work] <- 1
    p <- p[keep, ]
    follows <- follows[keep, keep] / rowSums(follows[keep, keep])
  }
  # the setting's speed as the boat shows it over ground where it hauls later, where there is enough of it to see
  if (gear == "line" && length(near) > 1) {
    seen <- near < 200 & d$speed > 3.5 & d$speed < 10
    if (sum(seen) >= 50) {
      p$kn[p$speed == "below cruising"] <- stats::median(d$speed[seen])
    }
    p$kn[1] <- max(cruise, 1.1 * p$kn[p$part == "setting"])
  }

  new <- c(TRUE, diff(d$voyage_id) != 0)
  gap <- as.integer(pmin(119, round(c(0, diff(d$e)) / 30))) # by half-minutes, an hour at most
  gaps <- sort(unique(gap))
  gap <- match(gap, gaps) - 1L

  # how well each ping fits each part: its speed, with room for a stray one, and what the shape of the track says
  lv <- log(pmax(d$speed, .05))
  E <- vapply(
    seq_len(nrow(p)),
    function(s) {
      log(
        .98 *
          stats::dnorm(lv, log(p$kn[s]), p$sd[s]) +
          .02 * stats::dunif(lv, log(.05), log(25))
      )
    },
    numeric(length(lv))
  )
  E <- matrix(E, ncol = nrow(p))
  # with towed gear a boat that lies as good as still is lying, however still: no other part goes slower. Without this a
  # speed of 0 fits no part, and the order alone decides
  if (gear %in% c("trawl", "pelagic", "dredge")) {
    s <- which(p$part == "lying")
    E[, s] <- log(
      .98 *
        stats::dnorm(pmax(lv, log(p$kn[s])), log(p$kn[s]), p$sd[s]) +
        .02 * stats::dunif(lv, log(.05), log(25))
    )
  }
  # a net boat waits away from its nets: lying still on ground it ran at speed 4 to 120 hours before, where it can have set
  # them, it hauls
  k <- which(p$part == "lying")
  if (gear == "nets" && length(k)) {
    at_nets <- .rb_vp_ran_before(d)
    E[at_nets, k] <- E[at_nets, k] - 10
  }
  if (length(near) > 1) {
    lr <- .rb_vp_witness_weight *
      log(
        .rb_vp_near_share / .rb_vp_near_share[rep(1, nrow(.rb_vp_near_share)), ]
      )[, .rb_vp_near_class(near)]
    says <- c(
      running = "running",
      `slow running` = "running",
      lying = "lying",
      waiting = "lying",
      setting = "setting"
    )
    for (w in names(says)) {
      E[, p$part == w] <- E[, p$part == w] + lr[says[[w]], ]
    }
  }
  if (!is.null(set_line)) {
    k <- findInterval(set_line$near, c(0, 200, 500, 1000, 2000)) +
      5 * (set_line$along > .3)
    lr <- .rb_vp_witness_weight *
      log(.rb_vp_line_share["hauling", ] / .rb_vp_line_share["not", ])[k]
    # near the line speaks for hauling; far from it says nothing, since the setting may have been missed
    E[, p$part == "hauling"] <- E[, p$part == "hauling"] +
      pmax(dplyr::coalesce(lr, 0), 0)
  }
  if (gear == "seine") {
    xy <- .rb_vp_to_metres(d)
    k <- findInterval(
      voyage_closing_cpp(d$e, xy[, 1], xy[, 2], d$voyage_id),
      c(0, .1, .2, .35, .6)
    )
    lr <- .rb_vp_witness_weight *
      log(.rb_vp_loop_share["operation", ] / .rb_vp_loop_share["not", ])[k]
    # that no ring is seen speaks against a set only where the pings are close enough to show one: 5 minutes or less
    spacing <- stats::ave(d$e, d$voyage_id, FUN = function(e) {
      if (length(e) > 1) stats::median(diff(e)) else Inf
    })
    lr <- ifelse(spacing > 300, pmax(lr, 0), lr)
    for (w in which(p$operation)) {
      E[, w] <- E[, w] + lr
    }
  }
  # how far from port: the hauls are mostly far out, the steaming mostly near
  k <- .rb_vp_reach_class(d)
  far <- !is.na(k)
  E[far, ] <- E[far, ] +
    .rb_vp_reach_weight * t(.rb_vp_reach[[gear]][p$part, k[far], drop = FALSE])
  if (is.list(turns)) {
    told <- !is.na(turns$class)
    E[told, ] <- E[told, ] +
      .rb_vp_witness_weight * t(turns$says[, turns$class[told], drop = FALSE])
  }
  fit <- E
  # each part as so many steps in a row, so that a stay is seldom very short
  sub <- rep(seq_len(nrow(p)), p$steps)
  E <- E[, sub, drop = FALSE]
  start <- log(ifelse(p$starts[sub], 1, 1e-6))
  # how long the work lasts is the voyage's own: of the lengths tried, the one under which its track is most likely
  voyage <- cumsum(new)
  P <- lapply(.rb_vp_times, function(times) {
    p$minutes[p$part == table$work] <- p$minutes[p$part == table$work] * times
    .rb_vp_moves(p, follows, gaps)
  })
  L <- vapply(
    P,
    function(P) voyage_likelihood_cpp(E, gap, P, new, start),
    numeric(max(voyage))
  )
  best <- max.col(
    matrix(L, ncol = length(.rb_vp_times)),
    ties.method = "first"
  )[voyage]
  path <- integer(length(gap))
  for (b in unique(best)) {
    i <- best == b
    path[i] <- voyage_path_cpp(
      E[i, , drop = FALSE],
      gap[i],
      P[[b]],
      new[i],
      start
    )
  }
  state <- sub[path + 1]
  # an operation with towed gear holds a tow. One with less towing than an eighth of the table's is most often a boat that
  # slows down near a harbour: each of its pings gets the other part its speed fits best
  if (gear %in% c("trawl", "pelagic", "dredge")) {
    tow <- p$part == table$work
    none <- .rb_vp_no_tow(
      d$voyage_id,
      d$e,
      p$operation[state],
      tow[state],
      min(.rb_vp_times) * p$minutes[tow]
    )
    others <- which(!p$operation)
    state[none] <- others[
      max.col(fit[none, others, drop = FALSE], ties.method = "first")
    ]
  }
  part <- p$part[state]
  word <- p$word[state]
  operation <- p$operation[state]
  # a net's setting is named by its place, most often on an earlier voyage than the hauling, which stays as read: at speed,
  # within 300 metres of where the boat hauls 4 to 120 hours later (fishycode decision 454). Where pings are dense, by the
  # majority over five minutes either side, so that a single ping does not make a setting
  if (gear == "nets") {
    hauls <- part == "hauling"
    fits <- !hauls &
      d$speed >= 3.5 &
      .rb_vp_to_later_haul(d, hauls, hours = 120, after = 4) < 300
    from <- findInterval(d$e - 300.5, d$e)
    to <- findInterval(d$e + 300, d$e)
    n <- c(0, cumsum(fits))
    set <- !hauls & (n[to + 1] - n[from + 1]) / (to - from) >= .5
    part[set] <- word[set] <- "setting"
    operation[set] <- TRUE
  }
  list(
    part = part,
    word = word,
    operation = operation,
    kn = c(
      cruising = p$kn[1],
      work = if (gear == "nets") work else p$kn[p$part == table$work]
    )
  )
}

# What the shape of a boat's own track says of the gear: used by .rb_read_voyages(). `d` is one vessel in
# time order: voyage_id (whole numbers), e (seconds), speed (knots), lon, lat.

# metres east and north, near enough for the distance between pings of one vessel. East is counted from the middle of the
# vessel's own track, so that a step north is as long at any longitude, and the track may cross 180 degrees
.rb_vp_to_metres <- function(d) {
  first <- d$lon[!is.na(d$lon)][1]
  lon <- (d$lon - first + 540) %% 360 - 180
  lon <- lon - stats::median(lon, na.rm = TRUE)
  cbind(lon * cos(d$lat * pi / 180), d$lat) * 111200
}

# Setting shows by what comes later: the vessel hauls along the same track. For each ping, the metres to the nearest place
# where the vessel hauls (a stretch of five pings or more) within the next `hours`, on this voyage or a later one, and not
# sooner than `after` hours
.rb_vp_to_later_haul <- function(d, hauling, hours = 72, after = 0) {
  xy <- .rb_vp_to_metres(d)
  near <- rep(Inf, nrow(d))
  r <- rle(hauling)
  end <- cumsum(r$lengths)
  start <- end - r$lengths + 1
  for (k in which(r$values & r$lengths >= 5 & start > 1)) {
    i <- findInterval(d$e[start[k]] - hours * 3600, d$e) + 1
    j <- if (after > 0) {
      findInterval(d$e[start[k]] - after * 3600, d$e)
    } else {
      start[k] - 1
    }
    if (i > j) {
      next
    }
    before <- i:j
    before <- before[!hauling[before]]
    if (!length(before)) {
      next
    }
    m <- RANN::nn2(
      xy[start[k]:end[k], , drop = FALSE],
      xy[before, , drop = FALSE],
      k = 1
    )$nn.dists[, 1]
    near[before] <- pmin(near[before], m)
  }
  near
}

# Nets lie where the boat ran at speed when it set them. TRUE for each ping within `m` metres of ground run at `kn` knots or
# more, `after` to `hours` hours before; the ground between two pings a quarter of an hour apart or less is a straight line
.rb_vp_ran_before <- function(d, m = 300, kn = 3.5, after = 4, hours = 120) {
  n <- nrow(d)
  k <- which(
    d$speed[-n] >= kn & d$speed[-1] >= kn & diff(d$e) <= 900
  )
  if (!length(k)) {
    return(logical(n))
  }
  xy <- .rb_vp_to_metres(d)
  x <- xy[, 1]
  y <- xy[, 2]
  parts <- pmax(1, ceiling(sqrt((x[k + 1] - x[k])^2 + (y[k + 1] - y[k])^2) / 100))
  i <- rep(k, parts)
  f <- (sequence(parts) - 1) / rep(parts, parts)
  along <- function(v) v[i] + f * (v[i + 1] - v[i])
  voyage_ran_before_cpp(
    d$e,
    x,
    y,
    along(d$e),
    along(x),
    along(y),
    m,
    after * 3600,
    hours * 3600
  )
}

# The line just set shows its hauling: it is hauled before the next is laid. For each ping after a setting of half an hour
# or more, until the next one or the voyage's end: the metres to that line, and how far the boat has moved along it over
# half an hour either side, as a share of the ground it covered
.rb_vp_to_set_line <- function(d, setting) {
  xy <- .rb_vp_to_metres(d)
  out <- data.frame(near = rep(NA_real_, nrow(d)), along = NA_real_)
  r <- dplyr::consecutive_id(d$voyage_id, setting)
  start <- which(!duplicated(r))
  end <- c(start[-1] - 1, nrow(d))
  k <- setting[start] & d$e[end] - d$e[start] >= 1800
  start <- start[k]
  end <- end[k]
  last <- length(d$voyage_id) + 1 - match(d$voyage_id, rev(d$voyage_id))
  for (i in seq_along(start)) {
    to <- min(last[end[i]], c(start, Inf)[i + 1] - 1)
    if (to - end[i] < 3) {
      next
    }
    line <- xy[start[i]:end[i], ]
    at <- c(0, cumsum(sqrt(rowSums(diff(line)^2))))
    if (max(at) < 1000) {
      next
    }
    points <- seq(0, max(at), by = 100)
    line <- cbind(
      stats::approx(at, line[, 1], points, ties = "ordered")$y,
      stats::approx(at, line[, 2], points, ties = "ordered")$y
    )
    p <- (end[i] + 1):to
    nn <- RANN::nn2(line, xy[p, ], k = 1)
    ground <- c(0, cumsum(sqrt(rowSums(diff(xy[p, ])^2))))
    a <- findInterval(d$e[p] - 1800, d$e[p], left.open = TRUE) + 1
    b <- findInterval(d$e[p] + 1800, d$e[p])
    out$near[p] <- nn$nn.dists[, 1]
    out$along[p] <- abs(points[nn$nn.idx[b, 1]] - points[nn$nn.idx[a, 1]]) /
      pmax(ground[b] - ground[a], 200)
  }
  out
}

# How often each shape is seen, %, counted from Iceland's logbooks on half of the boats of 2018. No boat is recognisable.
# By metres to a later haul (0, 150, 300, 600, 1000, 2000 and more): a longliner's pings, any but the hauling, and those
# running, lying and setting
.rb_vp_near_share <- rbind(
  any = c(16.9, 11.9, 9.3, 5.0, 5.9, 50.9),
  running = c(3.2, 2.2, 1.9, 1.0, 1.8, 89.9),
  lying = c(13.5, 14.4, 16.1, 11.6, 14.6, 29.8),
  setting = c(45.2, 26.1, 13.8, 3.8, 2.8, 8.3)
)
.rb_vp_near_class <- function(m) {
  findInterval(m, c(0, 150, 300, 600, 1000, 2000))
}
# by metres to the line just set (0, 200, 500, 1000, 2000 and more), first not moving along it, then moving along it
.rb_vp_line_share <- rbind(
  hauling = c(1.4, .9, .7, .6, 1.8, 59.4, 27.3, 5.5, 1.2, 1.1),
  not = c(1.2, 2.1, 3, 4.7, 50.2, 10.2, 7.9, 5.9, 5.2, 9.5)
)
# by how nearly a demersal seiner's track closes: a way back under .1, .2, .35, .6 of the ground covered, or none
.rb_vp_loop_share <- rbind(
  operation = c(61.4, 16.6, 9.3, 6.7, 5.9),
  not = c(14.1, 5.4, 5.4, 8.9, 66.2)
)
# neighbouring pings see the same shape and are not separate witnesses, so each counts for less than one
.rb_vp_witness_weight <- .5

# How far from port each ping is, in classes: the metres to the nearer of the voyage's two ends, as a share of its farthest
# ping's (half a kilometre at least). NA, so that nothing is said, where the voyage is not known to run from port to port
.rb_vp_reach_class <- function(d) {
  xy <- .rb_vp_to_metres(d)
  first <- match(d$voyage_id, d$voyage_id)
  last <- nrow(d) + 1 - match(d$voyage_id, rev(d$voyage_id))
  away <- function(i) sqrt(rowSums((xy - xy[i, , drop = FALSE])^2))
  m <- pmin(away(first), away(last))
  k <- findInterval(
    m / pmax(500, stats::ave(m, first, FUN = max)),
    c(0, .05, .1, .2, .4, .6, .8, .9)
  )
  if (!is.null(d$ported)) {
    k[!(d$ported %in% TRUE)] <- NA
  }
  k
}
# How much oftener than all pings those of a part are at each of these shares (log), counted from Iceland's logbooks on half
# of the boats of 2018. No boat is recognisable
.rb_vp_reach <- list(
  trawl = rbind(
    hauling = c(-1.97, -1.4, -1.2, -0.56, -0.26, -0.02, 0.15, 0.35),
    lying = c(2.23, 1.1, 0.14, -0.05, 0.23, -0.58, -0.58, -0.35),
    running = c(0.83, 1.03, 1.08, 0.66, 0.27, 0.01, -0.49, -1.44),
    shooting = c(-2.01, -1.37, -1.08, -0.47, -0.14, -0.02, 0.16, 0.28),
    `slow running` = c(1.09, 0.7, 0.38, 0.23, 0.01, -0.12, -0.22, -0.18),
    towing = c(-2.02, -1.38, -1.14, -0.38, -0.11, 0.03, 0.15, 0.23)
  ),
  pelagic = rbind(
    hauling = c(-2.77, -1.77, -2, -0.87, -0.45, -0.04, 0.34, 0.72),
    lying = c(0.88, -1.64, -1.54, -1.09, -0.38, 0.21, 0.15, 0.37),
    running = c(0.34, 0.64, 0.59, 0.42, 0.21, -0.04, -0.61, -1.24),
    searching = c(1.03, -0.17, -0.69, -0.68, -0.83, -0.15, 0.16, 0.39),
    shooting = c(-3.01, -1.88, -2.49, -1.2, -1.07, 0.31, 0.69, 0.49),
    `slow running` = c(0.15, -0.54, -0.35, -0.09, -0.03, 0.19, 0.08, 0.01),
    towing = c(-2.88, -2.1, -1.49, -0.68, -0.19, -0.07, 0.42, 0.59)
  ),
  dredge = rbind(
    hauling = c(-2.06, -1.34, -0.77, -0.57, -0.32, -0.25, 0.06, 0.25),
    lying = c(0.49, 0.31, -1.2, 0.11, 0.35, -0.32, -0.18, 0.05),
    running = c(1.21, 1.13, 1.07, 1.01, 0.9, 0.55, -0.87, -2.18),
    shooting = c(0.1, -0.05, 0.04, 0.06, 0.04, 0.39, 0.07, -0.21),
    `slow running` = c(0.89, -0.44, 0.31, 0.15, 0.26, 0.46, 0.06, -0.46),
    towing = c(-2.06, -1.25, -1.07, -0.95, -0.75, -0.33, 0.19, 0.28)
  ),
  seine = rbind(
    hauling = c(-1.82, -1.23, -1.06, -0.43, -0.25, 0.01, 0.24, 0.3),
    lying = c(-0.09, -0.32, -0.72, -0.38, 0.01, 0.01, 0.09, 0.17),
    running = c(0.87, 0.83, 0.82, 0.57, 0.33, -0.09, -0.62, -1.06),
    shooting = c(-1.52, -1.02, -0.8, -0.46, -0.19, -0.03, 0.08, 0.4),
    `slow running` = c(0.59, 0.07, -0.11, -0.27, -0.25, 0.01, 0.1, 0.09),
    towing = c(-1.72, -1.05, -0.95, -0.4, -0.17, 0.1, 0.25, 0.15)
  ),
  line = rbind(
    `back to the line` = c(-0.33, -0.2, -0.65, -0.63, -0.33, 0.11, 0.14, 0.09),
    hauling = c(-1.87, -1.55, -1.9, -0.98, -0.33, -0.02, 0.16, 0.25),
    lying = c(1.78, -0.62, -0.57, -1.1, -1.14, 0, 0.09, 0.04),
    running = c(1.17, 1.26, 1.31, 1.08, 0.64, 0, -0.88, -1.63),
    setting = c(-1.15, -0.86, -0.86, -0.45, -0.07, 0.07, 0.12, 0.09),
    `slow running` = c(1.38, -0.77, -0.55, -0.13, -0.44, -0.09, 0.12, -0.02),
    waiting = c(-2.14, -1.48, -2.23, -1.14, -0.77, 0.06, 0.25, 0.23)
  ),
  nets = rbind(
    hauling = c(-2.46, -0.35, -0.88, -0.95, -0.73, -0.08, 0.19, 0.36),
    lying = c(2.93, -2.66, -1.87, -2.6, -3.7, -1.84, 0.06, -0.55),
    running = c(0.75, 0.49, 0.75, 0.72, 0.65, 0.11, -0.4, -1.38),
    `slow running` = c(0.56, -0.39, -1.24, -0.86, -0.92, -0.13, 0.02, 0.36)
  )
)
# neighbouring pings are as far from port as each other, and the order of the parts says some of the same
.rb_vp_reach_weight <- .25

# How much the boat turns at each ping, in classes: the course over the five minutes before it against the five after
.rb_vp_turn_class <- function(d) {
  xy <- .rb_vp_to_metres(d)
  findInterval(
    voyage_turn_cpp(d$e, xy[, 1], xy[, 2], d$voyage_id, 300, 60, 3600),
    c(0, 3, 6, 12, 25, 50, 90)
  )
}
# A boat's own turning: how much oftener each class is seen in a part, by a first reading, than in the others (log). Fifty
# pings spread as all of them are go to each part, so that no class is impossible
.rb_vp_own_turns <- function(class, part, parts) {
  count <- function(k) tabulate(k[!is.na(k)], 7)
  all <- count(class) + 1
  n <- t(vapply(
    parts,
    function(p) count(class[part == p]) + 50 * all / sum(all),
    numeric(7)
  ))
  says <- log(n / rowSums(n))
  sweep(says, 2, colMeans(says))
}

# Pots, jigs and other gear, by the vessel's fishing speed alone. `d$smooth` is the speed smoothed over rb_activity()'s `window_s`.
.rb_read_by_speed <- function(d, gear, range) {
  work <- d$smooth >= range[1] & d$smooth <= range[2]
  word <- ifelse(work, if (gear == "jig") "jigging" else "hauling", "steaming")
  list(
    part = word,
    word = word,
    operation = work,
    kn = c(cruising = NA, work = NA)
  )
}

# Outbound, operation, between and homebound, from which pings are part of an operation. A stretch of operation has to last
# `min_s` seconds to count as the voyage's first or last. `voyage` numbers the voyages, whose pings stand together in time.
.rb_voyage_sections <- function(voyage, e, operation, min_s = 600) {
  r <- dplyr::consecutive_id(voyage, operation)
  long <- operation &
    stats::ave(e, r, FUN = max) - stats::ave(e, r, FUN = min) >= min_s
  i <- match(voyage, unique(voyage))
  a <- as.vector(tapply(ifelse(long, e, Inf), factor(i), min))[i]
  b <- as.vector(tapply(ifelse(long, e, -Inf), factor(i), max))[i]
  dplyr::case_when(
    operation ~ "operation",
    is.infinite(a) ~ "no operation",
    e < a ~ "outbound",
    e > b ~ "homebound",
    TRUE ~ "between"
  )
}

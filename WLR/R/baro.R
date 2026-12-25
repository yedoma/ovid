# R/baro.R  --  Barometric groups, primary and secondary barologgers per year, suggestions, and compensation.
# Part of Ovid Core // WLR. Sourced by wlr_pipeline.R; not meant to be run on its own.
#
# For each processing year, loggers are put in baro groups (by default, the barologger nearest each site; without
# coordinates, one filed in the same raw folder). Each group has a primary and a secondary barologger chosen by the user
# from the barologgers found that year. The app suggests both. The secondary fills any gap in the primary, and every
# filled reading is flagged.

BARO_GROUP_COLS  <- c("year", "group", "primary", "secondary", "notes")
BARO_MEMBER_COLS <- c("year", "group", "site", "serial")
BARO_STEP_KPA    <- 0.3    # two barologgers further apart than this are reported (about 3 cm of water)
BARO_NEAR_STEPS  <- 21L    # how many steps between readings tell the interval a record had at a time (an odd number)

# Linear interpolation of a barometric series onto other times, leaving holes where the series has a gap.
baro_at <- function(bt, bv, t, max_gap_s) {
  ok <- !is.na(bv) & !is.na(bt); bt <- as.numeric(bt[ok]); bv <- bv[ok]
  if (length(bt) < 2) return(rep(NA_real_, length(t)))
  t <- as.numeric(t); y <- stats::approx(bt, bv, xout = t, rule = 1, ties = mean)$y
  i <- findInterval(t, bt); lo <- bt[pmax(i, 1)]; hi <- bt[pmin(i + 1, length(bt))]
  far <- (hi - lo) > max_gap_s & !(t %in% bt)
  y[far | i == 0 | i >= length(bt) & t > max(bt)] <- NA
  y
}

# The interval a record had at the times t (s): the middle one of the steps around each time. A barologger may record
# every 6 hours for two years and every 30 minutes after that, and a hole in its record is not an interval. A record too
# short for that: the commonest step.
baro_step_at <- function(bt, t) {
  bt <- sort(unique(as.numeric(bt)))
  steps <- diff(bt)
  if (length(steps) < BARO_NEAR_STEPS) return(rep(step_of(bt), length(t)))
  usual <- as.numeric(stats::runmed(steps, BARO_NEAR_STEPS, endrule = "constant"))
  usual[pmin(pmax(findInterval(as.numeric(t), bt), 1L), length(steps))]
}

# The longest gap a barometric series is interpolated across (s): baro_max_gap_h or 1.5 logging intervals, whichever is
# longer. At the times t, one for each, by the interval it had then; without t, one for the series, by its commonest
# interval. 0 with baro_interp off, so only water readings at the time of a barometric reading are compensated.
baro_gap_s <- function(bt, cfg, t = NULL) {
  if (isFALSE(cfg$baro_interp)) return(0)
  step <- if (is.null(t)) step_of(bt) else baro_step_at(bt, t)
  pmax(cfg$baro_max_gap_h * 3600, 1.5 * step, na.rm = TRUE)
}

# Coverage of a time window by a barologger record (share of the window within reach of a baro reading).
baro_coverage <- function(bt, a, b) {
  if (length(bt) < 2 || is.na(a) || is.na(b) || b <= a) return(0)
  bt <- sort(as.numeric(bt))
  step <- baro_step_at(bt, bt)
  near <- bt >= as.numeric(a) - step & bt <= as.numeric(b) + step
  if (sum(near) < 2) return(0)
  gaps <- diff(bt[near])
  within <- gaps <= 1.5 * utils::head(step[near], -1)
  min(1, sum(gaps[within]) / (as.numeric(b) - as.numeric(a)))
}

# The start of a processing year: 15 September 12:00 of the calendar year before (season_year()).
season_start <- function(year) as.POSIXct(paste0(as.integer(year) - 1L, "-09-15 12:00:00"), tz = "UTC")

# The raw folder the files of a logger are in for one processing year: its study area, where each area has a raw folder
# of its own. A download can hold an earlier stay elsewhere too, so each part of the year counts for the first download
# that holds it, and the folder with the most time wins. No readings that year: the one folder of all its files, or NA.
season_folder <- function(files, year) {
  f <- files[!is.na(first_ts) & !is.na(last_ts)][order(last_ts)]
  from <- pmax(as.numeric(f$first_ts), as.numeric(season_start(year)))
  to <- pmin(as.numeric(f$last_ts), as.numeric(season_start(year + 1L)))
  held <- to > from
  if (!any(held)) {
    all_in <- unique(files$root)
    return(if (length(all_in) == 1) all_in else NA_character_)
  }
  from <- pmax(from[held], c(-Inf, utils::head(to[held], -1)))
  time <- tapply(pmax(to[held] - from, 0), f$root[held], sum)
  names(which.max(time))
}

# Suggested groups and barologgers for one year.
#   deps : deployments of water loggers that year (serial, site, start, end, easting, northing, place)
#   baros: list serial -> data.table(TIMESTAMP, baro_kpa); bmeta: data.table(serial, site, easting, northing, place)
#          place: the raw folder of the files that year (season_folder()), for sites without coordinates; may be missing
#   agreement: baro_agreement(), or a copy of it that remembers its answers (the pipeline's, kept between runs)
# away in the result: the sites with no barologger from their own raw folder that year, put with one from another area.
suggest_baro <- function(year, deps, baros, bmeta, agreement = baro_agreement) {
  none <- function(cols) as.data.table(setNames(rep(list(character()), length(cols)), cols))   # empty, with its columns (a run with no barologger failed: 'site' not found)
  if (!length(baros) || !nrow(deps)) {
    empty <- list(groups = none(BARO_GROUP_COLS), members = none(BARO_MEMBER_COLS))
    return(c(empty, list(scores = data.table(), away = character())))
  }
  bs <- names(baros)
  bm <- merge(data.table(serial = bs), bmeta, by = "serial", all.x = TRUE)
  bm[is.na(site) | !nzchar(site), site := paste("Baro", serial)]
  dist_km <- function(e, n, e2, n2) ifelse(is.na(e) | is.na(e2), NA_real_, sqrt((e - e2)^2 + (n - n2)^2) / 1000)
  # each site joins the group of its nearest barologger (by workbook coordinates)
  near <- vapply(seq_len(nrow(deps)), function(i) { d <- dist_km(deps$easting[i], deps$northing[i], bm$easting, bm$northing)
    if (all(is.na(d))) NA_character_ else bm$site[which.min(d)] }, "")
  members <- data.table(year = year, group = near, site = deps$site, serial = deps$serial)
  # A site without coordinates goes with the barologgers from its own raw folder: in the largest of their groups, else
  # in a new one that only they can serve. One from another area may stand at another elevation, and as the primary it
  # would set the level of every depth. A folder without a barologger that year: the largest group of all.
  largest <- function(g) names(sort(table(g), decreasing = TRUE))[1]
  area <- if ("place" %in% names(deps)) deps$place else rep(NA_character_, nrow(deps))
  baro_area <- if ("place" %in% names(bm)) bm$place else rep(NA_character_, nrow(bm))
  own <- list()
  for (p in setdiff(intersect(area[is.na(near)], baro_area), NA)) {
    here <- bm$site[baro_area %in% p]
    g <- largest(members$group[members$group %in% here])
    if (is.null(g)) {
      g <- here[1]
      own[[g]] <- here
    }
    members[is.na(near) & area %in% p, group := g]
  }
  if (any(is.na(members$group))) members[is.na(group), group := largest(members$group) %||% bm$site[1]]
  scores <- rbindlist(lapply(unique(members$group), function(gname) {
    m <- deps[members$group == gname]; a <- suppressWarnings(min(m$start, na.rm = TRUE)); b <- suppressWarnings(max(m$end, na.rm = TRUE))
    if (!is.finite(a)) a <- suppressWarnings(min(unlist(lapply(baros, function(x) min(x$TIMESTAMP)))))
    if (!is.finite(b)) b <- suppressWarnings(max(unlist(lapply(baros, function(x) max(x$TIMESTAMP)))))
    a <- as.POSIXct(a, origin = "1970-01-01", tz = "UTC"); b <- as.POSIXct(b, origin = "1970-01-01", tz = "UTC")
    ce <- mean(m$easting, na.rm = TRUE); cn <- mean(m$northing, na.rm = TRUE)
    rbindlist(lapply(which(bm$site %in% (own[[gname]] %||% bm$site)), function(j) {
      x <- baros[[bm$serial[j]]]
      that_year <- x$TIMESTAMP[x$TIMESTAMP >= a & x$TIMESTAMP <= b]          # its interval can change from year to year
      st <- step_of(if (length(that_year) > 1) that_year else x$TIMESTAMP)
      data.table(group = gname, serial = bm$serial[j], baro_site = bm$site[j],
                 coverage = round(baro_coverage(x$TIMESTAMP, a, b), 3),
                 distance_km = round(dist_km(ce, cn, bm$easting[j], bm$northing[j]), 2), interval_s = st) }))
  }))
  # agreement with the other barologgers: median absolute departure from the median of all of them (kPa)
  agree <- agreement(baros)
  scores <- merge(scores, agree[, .(serial, departure_kpa)], by = "serial", all.x = TRUE)
  scores[, score := coverage * 3 - ifelse(is.na(distance_km), 0.5, pmin(distance_km, 20) / 10) - pmin(interval_s, 21600) / 21600 * 0.5 -
           ifelse(is.na(departure_kpa), 0, pmin(departure_kpa, 2))]
  setorder(scores, group, -score)
  groups <- scores[, .(primary = serial[1], secondary = if (.N > 1) serial[2] else "",
                       notes = sprintf("suggested: %s covers %.0f%%%s", baro_site[1], 100 * coverage[1], if (.N > 1) sprintf("; then %s (%.0f%%)", baro_site[2], 100 * coverage[2]) else "")), by = group]
  groups[, year := year]
  first <- baro_area[match(groups$primary[match(members$group, groups$group)], bm$serial)]
  away <- is.na(near) & !is.na(area) & !is.na(first) & first != area & first %in% area
  list(
    groups = groups[, BARO_GROUP_COLS, with = FALSE],
    members = members[, BARO_MEMBER_COLS, with = FALSE],
    scores = scores,
    away = deps$site[away]
  )
}

# A few names of a longer list, and a number of sites, for the problem list.
name_some <- function(x, n = 8) {
  x <- unique(x)
  if (length(x) <= n + 1) return(paste(x, collapse = ", "))
  sprintf("%s and %d more", paste(x[1:n], collapse = ", "), length(x) - n)
}
n_sites <- function(x) sprintf("%d %s", uniqueN(x), if (uniqueN(x) == 1) "site" else "sites")

# A place in a group for every site of one processing year. What is saved stays as it is. A site in no group is placed
# by this run's suggestion (sg, suggest_baro()): in the saved group with the suggested name, else the one with the
# suggested primary, else the one most of the sites suggested with it are in (its neighbours, whatever barologger the
# user gave them), else in a new group. A group only named in the members table (typed on the Barometric page) gets the
# barologgers suggested for its sites. groups, members: that year's saved rows. Returns the rows to add, and a line
# about each (said) and about sites served from another area (away) for the problem list.
baro_place_sites <- function(sg, groups, members) {
  text <- function(d) d[, lapply(.SD, as.character)]
  sg$groups <- text(sg$groups)
  sg$members <- text(sg$members)
  largest <- function(g) names(sort(table(g), decreasing = TRUE))[1]
  served <- function(g) paste(unique(c(g$primary, if (nzchar(g$secondary)) g$secondary)), collapse = ", then ")
  add <- sg$groups[0]
  said <- character()

  for (name in setdiff(members[site %in% sg$members$site, group], c(groups$group, ""))) {
    g <- sg$groups[group == largest(sg$members[site %in% members[group == name, site], group])]
    add <- rbind(add, g[, group := name])
    said <- c(said, sprintf("group %s had no barologger yet and was given %s", name, served(g)))
  }
  groups <- rbind(groups, add, fill = TRUE)

  new <- sg$members[!site %in% members$site]
  goes_to <- new$group
  for (from in unique(new$group)) {
    g <- sg$groups[group == from]
    mates <- members[site %in% sg$members[group == from, site] & group %in% groups$group, group]
    to <- c(groups[group == from, group], groups[primary == g$primary, group], largest(mates))[1]
    sites <- new[group == from, site]
    if (is.na(to)) {
      add <- rbind(add, g)
      said <- c(said, sprintf("%s in no group, and none of the groups fits: new group %s, with %s. Sites: %s",
                              n_sites(sites), from, served(g), name_some(sites)))
    } else {
      goes_to[new$group == from] <- to
      said <- c(said, sprintf("%s in no group: put in %s, with %s. Sites: %s",
                              n_sites(sites), to, served(groups[group == to][1]), name_some(sites)))
    }
  }
  new[, group := goes_to]
  away <- intersect(sg$away, new$site)
  if (length(away)) {
    away <- sprintf(
      "%s with no barologger from the same raw folder in this season, so the depths may be off by a constant: %s",
      n_sites(away), name_some(away)
    )
  }
  list(groups = add, members = new, said = said, away = away)
}

# Each barologger's median absolute departure from the median of all of them, compared at the top of each hour (as before)
# or, when no hour has two of them (loggers recording at :15, say), at every time any of them recorded. Each value at a
# compared time is interpolated within max_gap_s of its own records (baro_at, the gap rule used for compensation); a time
# where fewer than two have a value is not compared. agreement says "no usable overlap" when a logger shares no time.
baro_agreement <- function(baros, max_gap_s = 6 * 3600) {
  none <- function(why) data.table(serial = names(baros), departure_kpa = NA_real_, compared = 0L, agreement = why)
  if (length(baros) < 2) return(none("only one barologger"))
  at <- function(t) { M <- vapply(baros, function(x) baro_at(x$TIMESTAMP, x$baro_kpa, t, max_gap_s), numeric(length(t)))
    if (is.null(dim(M))) M <- matrix(M, nrow = length(t)); M[rowSums(!is.na(M)) >= 2, , drop = FALSE] }
  all_t <- sort(unique(unlist(lapply(baros, function(x) as.numeric(x$TIMESTAMP)))))
  M <- at(all_t[all_t %% 3600 == 0])
  if (!nrow(M)) M <- at(all_t)                                                    # off-hour or staggered loggers: their own record times
  if (!nrow(M)) return(none("no usable overlap"))
  med <- apply(M, 1, stats::median, na.rm = TRUE); n <- colSums(!is.na(M))
  data.table(serial = names(baros), departure_kpa = round(vapply(seq_len(ncol(M)), function(k) if (n[k]) stats::median(abs(M[, k] - med), na.rm = TRUE) else NA_real_, 1), 3),
             compared = as.integer(n), agreement = ifelse(n > 0, "compared", "no usable overlap"))
}

# Pairs of barologgers compared over time (daily medians of the difference) for the Barometric page.
baro_compare <- function(baros) {
  if (length(baros) < 2) return(data.table())
  pr <- utils::combn(names(baros), 2, simplify = FALSE)
  rbindlist(lapply(pr, function(p) { a <- baros[[p[1]]]; b <- baros[[p[2]]]
    v <- baro_at(b$TIMESTAMP, b$baro_kpa, a$TIMESTAMP, 6 * 3600); d <- a$baro_kpa - v
    x <- data.table(day = as.Date(a$TIMESTAMP), d = d)[!is.na(d), .(diff_kpa = stats::median(d)), by = day]
    if (nrow(x)) x[, pair := paste(p, collapse = " - ")] else NULL }))
}

# Water pressure minus barometric pressure. Returns baro_kpa, baro_source (primary / secondary serial) and flags.
compensate <- function(dt, primary, secondary, cfg) {
  gap <- function(x) baro_gap_s(x$TIMESTAMP, cfg)
  b1 <- if (!is.null(primary)) baro_at(primary$TIMESTAMP, primary$baro_kpa, dt$TIMESTAMP, gap(primary)) else rep(NA_real_, nrow(dt))
  b2 <- if (!is.null(secondary)) baro_at(secondary$TIMESTAMP, secondary$baro_kpa, dt$TIMESTAMP, gap(secondary)) else rep(NA_real_, nrow(dt))
  use2 <- is.na(b1) & !is.na(b2)
  dt[, baro_kpa := ifelse(use2, b2, b1)][, baro_source := ifelse(!is.na(b1), "primary", ifelse(use2, "secondary", ""))]
  invisible(dt)
}

# ---- baro stations: one series per barologger location across years and instruments --------------------------------
# A barologger is often replaced, or moved between years. A station is a place with a barometric record; the serials that
# were there are stitched into one series (baro_stations.csv says which serial belongs to which station; by default the
# workbook site of the serial). Where two serials overlap, the one installed later wins; each change of instrument is a
# seam, reported with the difference between the two over their overlap.
BARO_STATION_COLS <- c("serial", "station", "notes")

# Loggers redeployed between roles: typed Baro in some workbook years and WLR (or Piezo) in others, and not in a baro folder.
redeployed_serials <- function(md, baro_serials, folder_baro = character()) {
  if (is.null(md) || !nrow(md)) return(character())
  setdiff(intersect(baro_serials, md[type != "Baro" & !is.na(serial) & nzchar(serial), serial]), folder_baro)
}
# When a barologger was in the water all the same, because the user says so: a file is set to water by hand (rules:
# file_rules.csv), or Deployment history has a row for the logger in the file's year (rows: deployments.csv).
#   files: the files outside the baro folders of loggers that are barologgers by their others; deps: build_deployments()
# One row per stay: the file's path, serial, start and end. The time of the file, inside the deployment's dates if any.
water_by_hand <- function(files, rules, rows, deps) {
  set <- rules$file[tolower(rules$action) == "water"]
  ruled <- files$name %in% set | files$rel %in% set | files$path %in% set
  listed <- rows[nzchar(serial) & nzchar(year), paste(serial, year)]
  stays <- deps[type != "Baro" & paste(serial, year) %in% listed, .(serial, year, from = start, to = end)]
  said <- ruled | paste(files$serial, files$year) %in% paste(stays$serial, stays$year)
  w <- merge(files[said, .(path, serial, year, first_ts, last_ts)], stays, by = c("serial", "year"), all.x = TRUE)
  w[, `:=`(start = pmax(first_ts, from, na.rm = TRUE), end = pmin(last_ts + 1, to, na.rm = TRUE))]
  w[start < end, .(path, serial, start, end)]
}
# Workbook rows of those loggers that name a different make from the logger's Baro rows (a Solinst WLR row for a HOBO
# barologger): two loggers sharing a short serial, not a redeployment. These rows are set aside for that serial.
role_conflicts <- function(md, serials) {
  if (!length(serials)) return(integer())
  make <- function(x) { x <- tolower(sub("\\s.*$", "", trim(as.character(x)))); x[is.na(x) | x %in% c("", "na")] <- NA; x }
  mk <- make(md$logger); out <- integer()
  for (s in serials) { a <- unique(na.omit(mk[md$serial %in% s & md$type == "Baro"]))
    if (length(a)) out <- c(out, which(md$serial %in% s & md$type != "Baro" & !is.na(mk) & !mk %in% a)) }
  out
}
# The time windows in which each of those loggers was a water logger: its WLR (or Piezo) deployments. Outside them,
# from its first Baro deployment on, it is a barologger (a barologger has no removal date: it reads until its next water deployment).
water_windows_of <- function(md, overrides, serials) {
  if (!length(serials)) return(data.table(serial = character(), start = as.POSIXct(character(), tz = "UTC"), end = as.POSIXct(character(), tz = "UTC")))
  build_deployments(md, overrides)[serial %in% serials & type != "Baro", .(serial, start, end)]
}
in_windows <- function(w, s, t) {
  w <- w[serial == s]; k <- rep(FALSE, length(t))
  for (i in seq_len(nrow(w))) k <- k | ((is.na(w$start[i]) | t >= w$start[i]) & (is.na(w$end[i]) | t < w$end[i]))
  k
}

default_baro_stations <- function(serials, md) {
  st <- vapply(serials, function(s) { r <- if (!is.null(md) && nrow(md)) md[serial == s & nzchar(site %||% "")][order(-year)] else data.table()
    if (nrow(r)) r$site[1] else paste("Baro", s) }, "")
  data.table(serial = serials, station = unname(st), notes = "from the metadata workbook")
}

stitch_baro_station <- function(station, serials, cleaned) {
  parts <- lapply(serials, function(s) { b <- cleaned[[s]]; if (is.null(b) || !nrow(b)) NULL else b[, .(TIMESTAMP, baro_kpa, baro_serial = s)] })
  parts <- parts[!vapply(parts, is.null, TRUE)]
  if (!length(parts)) return(list(series = NULL, seams = data.table()))
  first <- vapply(parts, function(p) as.numeric(min(p$TIMESTAMP)), 0); parts <- parts[order(first)]
  rank <- setNames(seq_along(parts), vapply(parts, function(p) p$baro_serial[1], ""))
  x <- rbindlist(parts)[, .r := rank[baro_serial]]
  setorder(x, TIMESTAMP, -.r); x <- x[!duplicated(TIMESTAMP)][, .r := NULL]
  seams <- if (length(parts) > 1) rbindlist(lapply(2:length(parts), function(i) { a <- parts[[i - 1]]; b <- parts[[i]]
    v <- baro_at(a$TIMESTAMP, a$baro_kpa, b$TIMESTAMP, 6 * 3600); ok <- !is.na(v)
    data.table(station = station, from_serial = a$baro_serial[1], to_serial = b$baro_serial[1], change_at = min(b$TIMESTAMP),
               overlap_days = round(sum(ok) * step_of(b$TIMESTAMP) / 86400, 1), difference_kpa = if (any(ok)) round(stats::median(b$baro_kpa[ok] - v[ok]), 3) else NA_real_,
               gap_hours = round(max(0, as.numeric(min(b$TIMESTAMP)) - as.numeric(max(a$TIMESTAMP))) / 3600, 1)) })) else data.table()
  list(series = x, seams = seams)
}

# ---- other barometric records as fill-ins (config/external_baro.csv) --------------------------------------------------------
# Station pressure from another instrument, a Campbell climate station's export for instance, used after the barologgers when
# neither chosen one has a reading (with baro_fill on). Any CSV with a time and a pressure column: units kPa, hPa, mbar, Pa,
# mmHg or inHg; utc_offset_h the zone of its times (blank: the base zone). Where both elevations are given the pressure is
# brought to reference_elevation_m with the hypsometric equation (air temperature from temp_column, else 5 C); like every
# fill-in it is then shifted onto the primary barologger's level (median difference where both have readings).
EXT_BARO_COLS <- c("name", "file", "time_column", "pressure_column", "units", "utc_offset_h", "station_elevation_m", "reference_elevation_m", "temp_column", "notes")
EXT_BARO_UNITS <- c(kpa = 1, hpa = 0.1, mbar = 0.1, mb = 0.1, pa = 0.001, mmhg = 0.133322, inhg = 3.38639)
read_external_baro <- function(tab) {
  out <- list(); if (is.null(tab) || !nrow(tab)) return(out)
  for (i in seq_len(nrow(tab))) { r <- tab[i]; nm <- trim(r$name); f <- path.expand(trim(r$file)); if (!nzchar(nm) || !nzchar(f)) next
    where <- paste("external_baro.csv row", i)
    if (!file.exists(f)) { problem(where, paste("file not found:", r$file)); next }
    d <- tryCatch(fread(file = f, showProgress = FALSE), error = function(e) { problem(where, conditionMessage(e)); NULL }); if (is.null(d) || !nrow(d)) next
    tc <- if (nzchar(trim(r$time_column))) trim(r$time_column) else names(d)[grepl("^(timestamp|datetime|date ?time|time)$", names(d), ignore.case = TRUE)][1]
    pc <- trim(r$pressure_column); u <- EXT_BARO_UNITS[tolower(gsub("[^A-Za-z]", "", r$units %||% "kpa"))]; if (is.na(u)) u <- 1
    if (is.na(tc) || !tc %in% names(d) || !pc %in% names(d)) { problem(where, paste0("columns '", tc, "' / '", pc, "' not found in ", basename(f))); next }
    t <- parse_date_cell(as.character(d[[tc]])); p <- suppressWarnings(as.numeric(d[[pc]])) * u
    off <- suppressWarnings(as.numeric(r$utc_offset_h)); if (!is.na(off)) t <- t - (off - BASE_OFFSET) * 3600
    zs <- suppressWarnings(as.numeric(r$station_elevation_m)); zr <- suppressWarnings(as.numeric(r$reference_elevation_m))
    if (!is.na(zs) && !is.na(zr)) { tk <- 273.15 + if (nzchar(trim(r$temp_column)) && trim(r$temp_column) %in% names(d)) suppressWarnings(as.numeric(d[[trim(r$temp_column)]])) else 5
      tk[!is.finite(tk)] <- 278.15; p <- p * exp(-9.80665 * (zr - zs) / (287.05 * tk)) }
    ok <- !is.na(t) & is.finite(p) & p > 50 & p < 110                                     # kPa; anything else is not station pressure
    if (!any(ok)) { problem(where, "no readable pressure (check the units)"); next }
    x <- data.table(TIMESTAMP = t[ok], baro_kpa = round(p[ok], 4))[order(TIMESTAMP)]; x <- unique(x, by = "TIMESTAMP")
    out[[paste("ext:", nm)]] <- x }
  out
}

# The processing year a time belongs to: a year's sheet runs from the previous mid-September download sweep to its own.
# The year of each time: from the day number when the times are UTC (format() took seconds on large records), else format().
utc_year <- function(t) if (inherits(t, "POSIXct") && isTRUE(attr(t, "tzone") %in% c("UTC", "GMT"))) data.table::year(data.table::as.IDate(floor(as.numeric(t) / 86400))) else as.integer(format(t, "%Y"))
season_year <- function(t) { y <- utc_year(t)
  u <- unique(y)
  if (anyNA(u)) return(y + (t > as.POSIXct(paste0(y, "-09-15 12:00:00"), tz = "UTC")))              # a missing time: as it always was
  y + (t > as.POSIXct(paste0(u, "-09-15 12:00:00"), tz = "UTC")[match(y, u)]) }                     # each year's 15 September parsed once, not once a record

# The water (hydrological) year a time belongs to, for summaries, hydroperiod, recharge and the season plots: from `start`
# ("MM-DD") to the day before it, named for the year it ends in. Default 1 October to 30 September (USGS; AMS Glossary of
# Meteorology; Haynes et al. 2018; Connon et al. 2021). A project
# may set another start (setting water_year_start). The deployment (processing) year above stays on the download sweep.
WATER_YEAR_START <- "10-01"
water_year_start_valid <- function(start) { start <- trimws(as.character(start %||% ""))[1]
  # safe: this tests whether start is a valid month-day
  !is.na(start) && grepl("^[0-9]{1,2}-[0-9]{1,2}$", start) && !is.na(tryCatch(as.Date(paste0("2001-", start)), error = function(e) NA)) }
water_year_start_ok <- function(start) if (water_year_start_valid(start)) format(as.Date(paste0("2001-", trimws(start[1]))), "%m-%d") else WATER_YEAR_START
water_year_of <- function(t, start = WATER_YEAR_START) { start <- water_year_start_ok(start)
  if (inherits(t, "Date")) t <- as.POSIXct(paste(t, "12:00:00"), tz = "UTC")
  y <- utc_year(t); u <- unique(y)   # each year's start parsed once, not once a record
  y + (t >= as.POSIXct(paste0(u, "-", start, " 00:00:00"), tz = "UTC")[match(y, u)]) - (start == "01-01") }
water_year_first_day <- function(year, start = WATER_YEAR_START) { start <- water_year_start_ok(start)
  as.POSIXct(paste0(year - (start != "01-01"), "-", start), tz = "UTC") }
water_year_label <- function(start = WATER_YEAR_START) { d <- as.Date(paste0("2001-", water_year_start_ok(start))); paste(as.integer(format(d, "%d")), format(d, "%B")) }

# How far a fill-in is below the level of the reference (kPa): the median difference at the fill-in's times, the
# reference read across gaps of up to 3 hours or, where that leaves fewer than 25 times (both record less often), up to
# 1.5 of its intervals. 0 where the two have too little time in common.
baro_shift <- function(series, ref) {
  difference <- function(gap) baro_at(ref$TIMESTAMP, ref$baro_kpa, series$TIMESTAMP, gap) - series$baro_kpa
  short <- 3 * 3600
  d <- difference(short)
  if (sum(!is.na(d)) < 25) {
    d <- difference(pmax(short, 1.5 * baro_step_at(ref$TIMESTAMP, series$TIMESTAMP), na.rm = TRUE))
  }
  if (sum(!is.na(d)) < 25) return(0)
  stats::median(d, na.rm = TRUE)
}

# Fill a water record's barometric pressure from an ordered chain of sources (primary, secondary, then fill-ins).
# Fill-ins are shifted onto the level of the first source in the chain (median difference over their overlap), so a
# barologger at another elevation does not put a step into the water level.
compensate_chain <- function(t, chain, cfg, ref = NULL) {
  out <- rep(NA_real_, length(t)); src <- rep("", length(t)); nm <- rep("", length(t)); off <- rep(0, length(t)); ser <- rep("", length(t)); nb <- 0
  for (c in chain) {
    if (is.null(c$series) || !nrow(c$series)) next
    todo <- which(is.na(out)); if (!length(todo)) break
    v <- baro_at(c$series$TIMESTAMP, c$series$baro_kpa, t[todo], baro_gap_s(c$series$TIMESTAMP, cfg, t[todo]))
    shift <- if (identical(c$role, "fill") && !is.null(ref) && nrow(ref)) baro_shift(c$series, ref) else 0
    k <- !is.na(v); bt <- as.numeric(c$series$TIMESTAMP[!is.na(c$series$baro_kpa)]); tk <- as.numeric(t[todo[k]]); i <- findInterval(tk, bt)   # bridged: across a gap of more than a step
    across <- bt[pmin(i + 1, length(bt))] - bt[pmax(i, 1)]
    nb <- nb + sum(!tk %in% bt & i > 0 & across > 1.5 * baro_step_at(c$series$TIMESTAMP, tk), na.rm = TRUE)
    out[todo[k]] <- v[k] + shift; src[todo[k]] <- c$role; nm[todo[k]] <- c$name; off[todo[k]] <- round(shift, 3)
    if ("baro_serial" %in% names(c$series) && any(k)) ser[todo[k]] <- c$series$baro_serial[pmax(1L, findInterval(as.numeric(t[todo[k]]), as.numeric(c$series$TIMESTAMP)))]
  }
  structure(list(baro_kpa = out, baro_source = src, baro_name = nm, baro_shift = off, baro_serial = ser), bridged = nb)   # bridged: readings interpolated across a gap
}

# ---- steps between seasons -------------------------------------------------------------------------------------------
# Where the air pressure used at a site steps as a processing year starts, because its group has other barologgers from
# then on and they are not on one level (another area or elevation, or an offset). The chains of both years are read at
# the same hours around 15 September: the weather is in both and cancels, and what is left is the step the depths take.
# Only sites with records within `days` of that date on both sides count.
#   deps: deployments (site, year, start, end: the times they have records); members: every year's saved rows
#   chain_of(year, site, year of the deployment): the pipeline's baro_chain()
# One row per step over BARO_STEP_KPA: year, site (a list), before and after (what is read then), step_kpa.
baro_level_steps <- function(deps, members, chain_of, cfg, days = 30) {
  cfg$baro_interp <- TRUE
  near <- days * 86400
  deps <- deps[!is.na(start) & !is.na(end)]
  if (!nrow(deps)) return(data.table())
  years <- range(season_year(c(deps$start, deps$end)))
  # the group of each site in season y, as baro_chain() takes it: that season's, else the one of its deployment's year
  saved <- paste(members$year, members$site)
  group_in <- function(y, site, dep_year) {
    k <- match(paste(y, site), saved)
    k <- ifelse(is.na(k), match(paste(dep_year, site), saved), k)
    paste(members$year[k], members$group[k])
  }
  # what is read on one side of the date: the barologger read most, and whose level it is brought to if it only fills in
  read_as <- function(chain, r, side) {
    k <- side & nzchar(r$baro_name)
    if (!any(k)) k <- nzchar(r$baro_name)
    name <- names(sort(table(r$baro_name[k]), decreasing = TRUE))[1]
    level <- if (is.null(chain$chain[[1]]$series)) chain$s else chain$p
    fills <- r$baro_source[k][match(name, r$baro_name[k])] == "fill" && nzchar(level)
    if (fills) sprintf("%s on the level of %s", name, level) else name
  }
  out <- lapply(seq_len(diff(years)) + years[1], function(y) {
    t0 <- season_start(y)
    old <- deps[start < t0 & end >= t0 - near][order(-as.numeric(end))][!duplicated(site), .(site, year)]
    new <- deps[start <= t0 + near & end >= t0][order(start)][!duplicated(site), .(site, year)]
    old[, group := group_in(y - 1L, site, year)]
    new[, group := group_in(y, site, year)]
    both <- merge(old, new, by = "site", suffixes = c("_old", "_new"))
    t <- seq(t0 - near / 2, t0 + near / 2, by = 3600)
    rbindlist(lapply(split(both, by = c("group_old", "group_new")), function(s) {
      a <- chain_of(y - 1L, s$site[1], s$year_old[1])
      b <- chain_of(y, s$site[1], s$year_new[1])
      ra <- compensate_chain(t, a$chain, cfg, a$ref)
      rb <- compensate_chain(t, b$chain, cfg, b$ref)
      d <- rb$baro_kpa - ra$baro_kpa
      if (sum(!is.na(d)) < 24) return(NULL)
      data.table(year = y, site = list(s$site), before = read_as(a, ra, t < t0), after = read_as(b, rb, t >= t0),
                 step_kpa = stats::median(d, na.rm = TRUE))
    }))
  })
  out <- rbindlist(out)
  if (nrow(out)) out[abs(step_kpa) > BARO_STEP_KPA] else out
}

# One of those steps in words, for the problem list.
baro_step_note <- function(step, cfg) {
  sites <- step$site[[1]]
  falls <- step$step_kpa < 0
  sprintf(
    paste(
      "the air pressure used at %s %s by %.2f kPa where this season starts (15 September %d), which %s the depths",
      "there by about %.0f cm. %s is read before it, %s after it. Choose barologgers on one level, or correct an",
      "offset, on the Barometric page. Sites: %s"
    ),
    n_sites(sites),
    if (falls) "falls" else "rises",
    abs(step$step_kpa),
    step$year - 1L,
    if (falls) "raises" else "lowers",
    100 * kpa_to_m(abs(step$step_kpa), NULL, cfg),
    step$before,
    step$after,
    name_some(sites)
  )
}

# tests/test_baro_groups.R  --  Which barologger a site is put with, the warning where the air pressure used at a site
# steps from one season to the next, barologgers that recorded less often in some seasons than in others, and one that
# later went into the water. Small projects of two study areas on different levels, run as a whole.
#   Rscript tests/test_baro_groups.R           (from the WLR folder; also run by tests/run_tests.R)

if (!exists("check")) {
  invisible(Sys.setlocale("LC_CTYPE", if (.Platform$OS.type == "windows") "English_United States.utf8" else "C.UTF-8"))
  Sys.setenv(WLR_NO_RUN = "1", OVID_RUN_SYNC = "1")
  here <- if (file.exists("wlr_pipeline.R")) "." else ".."
  suppressMessages(source(file.path(here, "wlr_pipeline.R")))
  say <- function(...) invisible(NULL)
  n_ok <- 0L
  n_bad <- 0L
  BG_ALONE <- TRUE
  check <- function(what, cond) {
    good <- isTRUE(cond)
    if (good) n_ok <<- n_ok + 1L else n_bad <<- n_bad + 1L
    cat(if (good) "  ok   " else "  FAIL ", what, "\n")
  }
}

cat("the barologger a site is put with, and steps between seasons\n")
local({
  top <- tempfile("baro_groups")
  utc <- function(x) as.POSIXct(x, tz = "UTC")
  same <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))
  hours <- function(from, to) seq(utc(from), utc(to), by = 3600)
  # one weather for both areas; the south stands about 220 m higher, so its air pressure is 2.6 kPa lower
  weather <- function(t) 0.8 * sin(as.numeric(t) / 86400 / 3) + 0.2 * sin(as.numeric(t) / 86400 * 2 * pi)
  NORTH <- 100
  SOUTH <- 97.4
  WATER_KPA <- 5
  DEPTH <- kpa_to_m(WATER_KPA, 8, CFG)

  # a HOBOware export of one logger
  hobo <- function(folder, sub, serial, t, kpa) {
    dir.create(file.path(top, folder, sub), recursive = TRUE, showWarnings = FALSE)
    head <- c(
      sprintf("\"Plot Title: %s\"", serial),
      sprintf('"#","Date Time, GMT-07:00","Abs Pres, kPa (LGR S/N: %1$s)","Temp, \u00b0C (LGR S/N: %1$s)"', serial)
    )
    rows <- sprintf("%d,%s,%.3f,8.00", seq_along(t), format(t, "%m/%d/%y %I:%M:%S %p"), kpa)
    writeLines(c(head, rows), file.path(top, folder, sub, paste0(serial, ".csv")))
  }
  air <- function(folder, sub, serial, t, level) hobo(folder, file.path("baro", sub), serial, t, level + weather(t))
  water <- function(folder, sub, serial, t, level) hobo(folder, sub, serial, t, level + weather(t) + WATER_KPA)

  project <- function(name) file.path(top, name)
  run <- function(name, folders) {
    cfg <- modifyList(CFG, list(
      raw_dirs = file.path(top, folders),
      metadata_dir = "",
      dgps_dir = "",
      project_dir = project(name),
      make_plots = FALSE
    ))
    invisible(capture.output(run_pipeline(cfg)))
  }
  table_of <- function(name, ...) {
    f <- file.path(project(name), ...)
    if (file.exists(f)) fread(file = f, colClasses = "character", na.strings = NULL) else data.table()
  }
  groups_of <- function(name) table_of(name, "config", "baro_groups.csv")
  members_of <- function(name) table_of(name, "config", "baro_members.csv")
  problems_of <- function(name) {
    p <- table_of(name, "output", "audit", "problems.csv")
    if (nrow(p)) p[grepl("^baro groups", where)] else data.table(where = character(), problem = character())
  }
  # the first barologger of the group a site is in
  primary_of <- function(name, y, s) {
    g <- members_of(name)[year == y & site == s, group]
    groups_of(name)[year == y & group %in% g, primary]
  }
  depths_of <- function(name, serial) {
    f <- list.files(file.path(project(name), "output", "sites"), paste0("^", serial, "__"), full.names = TRUE)
    rbindlist(lapply(f, function(x) fread(file = x)), fill = TRUE)
  }
  # the largest error of a logger's depths, all of which should be DEPTH
  error_of <- function(name, serial) {
    d <- depths_of(name, serial)
    if (!nrow(d) || anyNA(d$depth_m)) Inf else max(abs(d$depth_m - DEPTH))
  }
  save_groups <- function(name, groups, members) {
    dir.create(file.path(project(name), "config"), recursive = TRUE, showWarnings = FALSE)
    fwrite(groups, file.path(project(name), "config", "baro_groups.csv"))
    fwrite(members, file.path(project(name), "config", "baro_members.csv"))
  }

  # ---- two study areas, each a raw folder of its own, no coordinates -------------------------------------------------
  # the north's barologger stops half way, so the south's covers the season better
  summer <- hours("2025-06-01", "2025-07-30")
  water("south", "2025", "30000001", summer, SOUTH)
  air("south", "2025", "30000009", summer, SOUTH)
  water("north", "2025", "40000001", summer, NORTH)
  water("north", "2025", "40000002", summer, NORTH)
  air("north", "2025", "40000009", summer[seq_len(length(summer) / 2)], NORTH)

  run("both", c("south", "north"))
  check(
    "on a first run without coordinates, each site goes with the barologger filed in its own raw folder",
    identical(primary_of("both", "2025", "Unlisted 30000001"), "Baro 30000009") &&
      identical(primary_of("both", "2025", "Unlisted 40000001"), "Baro 40000009") &&
      identical(primary_of("both", "2025", "Unlisted 40000002"), "Baro 40000009")
  )
  check(
    "and its depths are right, also where another area's barologger fills in",
    error_of("both", "40000001") < 0.002 && error_of("both", "40000002") < 0.002 && error_of("both", "30000001") < 0.002
  )
  check(
    "a barologger of another area is not made the secondary (a secondary is not shifted onto the primary's level)",
    nrow(groups_of("both")) == 2 && all(groups_of("both")$secondary == "")
  )

  # ---- a second study area added to a season that has its groups -----------------------------------------------------
  run("added", "south")
  was <- groups_of("added")
  run("added", c("south", "north"))
  now <- groups_of("added")
  check(
    "sites added to a season get a group of their own when no saved group has a barologger that fits",
    nrow(was) == 1 && nrow(now) == 2 && identical(primary_of("added", "2025", "Unlisted 40000001"), "Baro 40000009") &&
      error_of("added", "40000001") < 0.002
  )
  check(
    "the groups that were there stay as they were",
    same(now[group == was$group], was) && identical(primary_of("added", "2025", "Unlisted 30000001"), "Baro 30000009")
  )
  said <- problems_of("added")
  check(
    "the run says which sites it placed, and with which barologger",
    any(grepl("Unlisted 40000001", said$problem) & grepl("Baro 40000009", said$problem))
  )
  run("added", c("south", "north"))
  check("with every site in a group, the next run changes and reports nothing", {
    same(groups_of("added"), now) && !any(grepl("Unlisted 4000000", problems_of("added")$problem))
  })

  # ---- one more logger at an area whose group the user renamed -------------------------------------------------------
  g <- copy(now)[primary == "Baro 40000009", group := "North"]
  m <- copy(members_of("added"))[grepl("4000000", site), group := "North"]
  save_groups("added", g, m)
  water("north", "2025", "40000003", summer, NORTH)
  run("added", c("south", "north"))
  check(
    "a new logger joins its area's group under the name the user gave it",
    identical(members_of("added")[site == "Unlisted 40000003", group], "North") && nrow(groups_of("added")) == 2 &&
      error_of("added", "40000003") < 0.002
  )
  # the user chose the south's barologger for the north: a new logger goes with its neighbours, whatever is suggested
  save_groups("chosen", copy(g)[group == "North", primary := "Baro 30000009"], m)
  run("chosen", c("south", "north"))
  check(
    "a barologger the user chose for an area is kept for a new logger there",
    identical(members_of("chosen")[site == "Unlisted 40000003", group], "North") && nrow(groups_of("chosen")) == 2 &&
      identical(groups_of("chosen")[group == "North", primary], "Baro 30000009")
  )

  # a new group name typed in the members table ("Which site is in which group"), with no barologger chosen for it yet
  typed <- copy(m)[site == "Unlisted 40000002", group := "Fen"]
  save_groups("typed", g, typed)
  run("typed", c("south", "north"))
  check(
    "a group typed in the members table gets the barologger suggested for its sites, and the run says so",
    identical(primary_of("typed", "2025", "Unlisted 40000002"), "Baro 40000009") &&
      error_of("typed", "40000002") < 0.002 && any(grepl("group Fen", problems_of("typed")$problem))
  )

  # ---- an area with no barologger of its own -------------------------------------------------------------------------
  water("east", "2025", "50000001", summer, NORTH)
  run("both", c("south", "north", "east"))
  said <- problems_of("both")
  check(
    "a site whose raw folder has no barologger that season is placed, and the run says its level may be off",
    nrow(members_of("both")[site == "Unlisted 50000001"]) == 1 &&
      any(grepl("Unlisted 50000001", said$problem) & grepl("no barologger", said$problem))
  )

  # ---- a season with saved groups in which no barologger has records -------------------------------------------------
  water("west", "2023", "70000001", hours("2023-06-01", "2023-06-20"), NORTH)
  air("west", "2025", "70000009", summer, NORTH)
  save_groups(
    "dry",
    data.table(year = "2023", group = "Old", primary = "Baro 70000009", secondary = "", notes = ""),
    data.table(year = "2023", group = "Old", site = "Gone", serial = "7")
  )
  run("dry", "west")
  check(
    "a site is left out of every group while no barologger has records in its season, and the run says so",
    nrow(members_of("dry")[site == "Unlisted 70000001"]) == 0 &&
      any(grepl("no barologger has records in this season: Unlisted 70000001", problems_of("dry")$problem))
  )

  # ---- where a logger was in one season, and coordinates -------------------------------------------------------------
  # read out in the north in July 2024, then in the south in 2025 with the first year still in its memory
  files <- data.table(
    root = c("north", "south"),
    first_ts = utc("2023-09-20"),
    last_ts = utc(c("2024-07-01", "2025-08-01"))
  )
  check(
    "a logger that was moved counts for the area it was in that season, not for where it was read out later",
    identical(season_folder(files, 2024), "north") && identical(season_folder(files, 2025), "south") &&
      is.na(season_folder(files, 2020)) && identical(season_folder(files[2], 2020), "south")
  )
  one_site <- function(from, to) data.table(site = "A", serial = "1", start = from, end = to, easting = 0, northing = 0)
  near_south <- one_site(summer[1], summer[500])[, place := "north"]
  baros <- lapply(c(N = NORTH, S = SOUTH), function(level) data.table(TIMESTAMP = summer, baro_kpa = level))
  where_is <- data.table(serial = c("N", "S"), site = c("N", "S"), easting = c(90000, 10), northing = 0)
  where_is[, place := c("north", "south")]
  by_place <- copy(near_south)[, easting := NA_real_]
  check(
    "with coordinates the nearest barologger decides, whatever folder the files are in",
    identical(suggest_baro(2025, near_south, baros, where_is)$groups$primary, "S") &&
      identical(suggest_baro(2025, by_place, baros, where_is)$groups$primary, "N")
  )
  check("with one raw folder for everything, every barologger is still a candidate", {
    all_one <- suggest_baro(2025, by_place, baros, copy(where_is)[, place := "north"])
    nrow(all_one$scores) == 2 && nzchar(all_one$groups$secondary) && !length(all_one$away)
  })

  # ---- coverage of a barologger whose interval changed ---------------------------------------------------------------
  every_6h <- seq(utc("2023-10-01"), utc("2024-09-10"), by = 6 * 3600)
  every_30min <- seq(utc("2024-09-20"), utc("2025-09-10"), by = 1800)
  long <- data.table(TIMESTAMP = c(every_6h, every_30min), baro_kpa = NORTH)
  dep <- one_site(utc("2023-10-01"), utc("2024-09-10"))
  s <- suggest_baro(2024, dep, list(B = long), data.table(serial = "B", site = "B", easting = 0, northing = 0))
  check(
    "a season recorded every 6 hours counts as covered when other seasons were recorded every 30 minutes",
    abs(s$scores$coverage - 1) < 0.01 && s$scores$interval_s == 6 * 3600
  )
  six_hours <- function(from, to) seq(utc(from), utc(to), by = 6 * 3600)
  half_hours <- function(from, to) seq(utc(from), utc(to), by = 1800)
  long <- data.table(
    TIMESTAMP = c(six_hours("2023-10-01", "2023-11-15"), half_hours("2023-11-15 02:00", "2024-09-10")),
    baro_kpa = NORTH
  )
  s <- suggest_baro(2024, dep, list(B = long), data.table(serial = "B", site = "B", easting = 0, northing = 0))
  check("and so does a season in which the interval was changed", abs(s$scores$coverage - 1) < 0.01)

  # ---- a barologger that recorded every 6 hours in one season and every 30 minutes in the next -----------------------
  water("fen", "2024", "80000001", half_hours("2024-07-01", "2024-07-15"), NORTH)
  air("fen", "2024", "80000009", six_hours("2024-06-28", "2024-07-20"), NORTH)
  run("slow", "fen")
  first <- depths_of("slow", "80000001")
  check(
    "a barologger that records every 6 hours is interpolated to a water logger's half hours",
    nrow(first) == 673 && error_of("slow", "80000001") < 0.01
  )
  air("fen", "2025", "80000009", half_hours("2025-06-01", "2025-07-15"), NORTH)
  run("slow", "fen")
  check(
    "and still is when the same barologger records every 30 minutes a year later",
    same(depths_of("slow", "80000001")$depth_m, first$depth_m)
  )
  limit <- function(bt, t) baro_gap_s(bt, list(baro_max_gap_h = 3), t) / 3600
  both <- c(six_hours("2023-07-01", "2023-09-29"), half_hours("2023-09-29 04:30", "2024-09-01"))
  check(
    "the longest gap bridged follows the interval the barologger had at that time, up to the change and from it",
    identical(limit(both, utc(c("2023-07-01 01:00", "2023-09-28 20:00"))), c(9, 9)) &&
      identical(limit(both, utc(c("2023-09-29 06:10", "2024-08-30 06:10"))), c(3, 3))
  )
  chain_at <- function(bt, t) {
    air_there <- data.table(TIMESTAMP = bt, baro_kpa = NORTH)
    compensate_chain(t, list(list(name = "B", role = "primary", series = air_there)), CFG)
  }
  out <- (both > utc("2023-08-01") & both < utc("2023-08-01 12:00")) |
    (both > utc("2024-01-01") & both < utc("2024-01-01 05:00"))
  r <- chain_at(both[!out], utc(c("2023-08-01 06:30", "2023-08-02 03:00", "2024-01-01 02:15", "2024-01-02 02:15")))
  check(
    "an outage is not bridged: 12 hours of a 6-hour record, 5 hours of a 30-minute one",
    identical(is.na(r$baro_kpa), c(TRUE, FALSE, TRUE, FALSE)) && attr(r, "bridged") == 0
  )
  # two barologgers that record every 6 hours at different hours never have a reading within 3 hours on both sides
  at_noon <- data.table(TIMESTAMP = six_hours("2023-07-01", "2023-08-01"), baro_kpa = NORTH)
  at_one <- data.table(TIMESTAMP = six_hours("2023-07-01 01:00", "2023-09-01"), baro_kpa = SOUTH)
  r <- compensate_chain(utc("2023-08-15"), list(
    list(name = "N", role = "primary", series = at_noon),
    list(name = "S", role = "fill", series = at_one)
  ), CFG, at_noon)
  check(
    "a fill-in is brought to the primary's level when both record every 6 hours, at different hours",
    identical(r$baro_name, "S") && abs(r$baro_kpa - NORTH) < 1e-9
  )

  # ---- a barologger in one season, a water logger in the next --------------------------------------------------------
  # 90000001 hung in the air in 2024, and in the water in 2025, when 90000009 was the barologger
  air("marsh", "2024", "90000001", hours("2024-06-01", "2024-07-30"), NORTH)
  water("marsh", "2024", "90000002", hours("2024-06-05", "2024-07-25"), NORTH)
  water("marsh", "2025", "90000001", summer, NORTH)
  water("marsh", "2025", "90000002", summer, NORTH)
  air("marsh", "2025", "90000009", summer, NORTH)
  set_up <- function(name, table, row) {
    dir.create(file.path(project(name), "config"), recursive = TRUE, showWarnings = FALSE)
    fwrite(row, file.path(project(name), "config", table))
  }
  about <- function(name) {
    p <- table_of(name, "output", "audit", "problems.csv")
    if (nrow(p)) p[grepl("2025/90000001.csv", where, fixed = TRUE)] else data.table()
  }
  both_right <- function(name) {
    d <- depths_of(name, "90000001")
    nrow(d) == length(summer) && error_of(name, "90000001") < 0.002 && error_of(name, "90000002") < 0.002
  }
  run("silent", "marsh")
  check(
    "a file outside the baro folders that is read as a barologger's is listed, with what to do",
    nrow(about("silent")) == 1 && grepl("Deployment history", about("silent")$problem) &&
      !nrow(depths_of("silent", "90000001"))
  )
  set_up("placed", "deployments.csv", data.table(
    serial = "90000001", year = "2025", site = "Fen", deployed = "", removed = "", T_ST_m = "", T_ST_from_year = "",
    reference = "", reason = "", author = ""
  ))
  run("placed", "marsh")
  check(
    "with a deployment added by hand it is a water logger at that site, and still the barologger of the year before",
    both_right("placed") && identical(unique(depths_of("placed", "90000001")$site), "Fen") && !nrow(about("placed"))
  )
  check(
    "and its water record is not offered as a barologger",
    identical(groups_of("placed")[year == "2025", primary], "Baro 90000009") &&
      identical(groups_of("placed")[year == "2025", secondary], "") &&
      identical(groups_of("placed")[year == "2024", primary], "Baro 90000001")
  )
  set_up("ruled", "file_rules.csv", data.table(
    file = "2025/90000001.csv", action = "water", serial = "", offset_hours = "", reason = "", author = ""
  ))
  run("ruled", "marsh")
  check(
    "the same with the file set to a water logger on Bring in files, without a deployment",
    both_right("ruled") && !nrow(about("ruled")) && !nrow(depths_of("ruled", "90000001")[TIMESTAMP < "2025-01-01"])
  )
  set_up("said", "file_rules.csv", data.table(
    file = "2025/90000001.csv", action = "baro", serial = "", offset_hours = "", reason = "", author = ""
  ))
  run("said", "marsh")
  check("a file set to a barologger by hand is not listed", !nrow(about("said")))

  # 95000001 hung in the air in 2024 and in June 2025, and went into the water on 1 July: one file of 2025 has both.
  # 95000009 is the barologger from 1 July on.
  june <- hours("2025-06-01", "2025-06-30 23:00")
  july <- hours("2025-07-01", "2025-07-30")
  air("creek", "2024", "95000001", hours("2024-06-01", "2024-07-30"), NORTH)
  both <- c(june, july)
  hobo("creek", "2025", "95000001", both, NORTH + weather(both) + ifelse(both < july[1], 0, WATER_KPA))
  water("creek", "2025", "95000002", both, NORTH)
  air("creek", "2025", "95000009", july, NORTH)
  set_up("moved", "deployments.csv", data.table(
    serial = "95000001", year = "2025", site = "Ford", deployed = "2025-07-01", removed = "", T_ST_m = "",
    T_ST_from_year = "", reference = "", reason = "", author = ""
  ))
  run("moved", "creek")
  check(
    "one that went into the water half way through a file is a water logger from the date given for it",
    identical(range(depths_of("moved", "95000001")$TIMESTAMP), range(july)) && error_of("moved", "95000001") < 0.002
  )
  check("and the barologger until then", error_of("moved", "95000002") < 0.002)

  # Deployment history corrects a row that the metadata already has for that year, instead of adding one
  listed <- sheet_metadata(data.table(serial = "95000001", year = 2025L, site = "Creek 1", type = "WLR"))
  typed <- data.table(
    serial = "95000001", year = "2025", site = "Ford", deployed = "", removed = "", T_ST_m = "", T_ST_from_year = "",
    reference = "", reason = "", author = ""
  )
  a_file <- data.table(
    name = "95000001.csv", rel = "2025/95000001.csv", path = "/raw/2025/95000001.csv", serial = "95000001",
    year = 2025L, first_ts = june[1], last_ts = max(july)
  )
  no_rules <- data.table(file = character(), action = character())
  stay <- function(rows) water_by_hand(a_file, no_rules, rows, build_deployments(listed, rows))
  check(
    "a row on Deployment history counts too where the metadata lists the logger that year",
    nrow(stay(typed)) == 1 && !nrow(stay(typed[0]))
  )

  # ---- the air pressure used at a site steps between two seasons -----------------------------------------------------
  # one logger through 15 September 2024; three barologgers: north, 0.2 kPa above it, and the south's level
  autumn <- hours("2024-07-15", "2024-11-15")
  water("two", "2024", "60000001", autumn, NORTH)
  air("two", "2024", "60000007", autumn, NORTH + 0.2)
  air("two", "2024", "60000008", autumn, SOUTH)
  air("two", "2024", "60000009", autumn, NORTH)
  # and one that was out of the water, and out of the ground, from August to November
  water("two", "2024", "60000002", hours("2024-06-01", "2024-08-01"), NORTH)
  water("two", "2025", "60000002", hours("2024-11-01", "2024-12-01"), NORTH)
  seasons <- function(name, before, after) {
    y <- c("2024", "2025")
    save_groups(
      name,
      data.table(year = y, group = "All", primary = c(before, after), secondary = "", notes = ""),
      CJ(year = y, group = "All", site = c("Unlisted 60000001", "Unlisted 60000002"))[, serial := sub("^.* ", "", site)]
    )
    run(name, "two")
    problems_of(name)
  }
  jump <- seasons("jump", "Baro 60000009", "Baro 60000008")
  check(
    "a season that starts on another level is reported, with the size of the step",
    nrow(jump) == 1 && identical(jump$where, "baro groups 2025") && grepl("2[.]60 kPa", jump$problem) &&
      grepl("raises the depths there by about 27 cm", jump$problem) &&
      grepl("Baro 60000009 is read before it, Baro 60000008 after it", jump$problem)
  )
  check("only the sites with records on both sides of 15 September are named", {
    grepl("Unlisted 60000001", jump$problem) && !grepl("60000002", jump$problem)
  })
  check("barologgers on one level, or within 0.3 kPa of it, are not reported", {
    nrow(seasons("level", "Baro 60000009", "Baro 60000009")) == 0 &&
      nrow(seasons("near", "Baro 60000009", "Baro 60000007")) == 0
  })
})

if (exists("BG_ALONE")) {
  cat(sprintf("\n%d passed, %d failed\n", n_ok, n_bad))
  quit(status = if (n_bad) 1 else 0)
}

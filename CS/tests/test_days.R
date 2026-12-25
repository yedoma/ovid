# tests/test_days.R  --  The day a record counts for. A Campbell logger stamps a record at the end of its interval, so a
# record stamped exactly 00:00 holds the last interval of the day that just ended. Here one logger writes a half-hourly
# table and its own daily table (stamped 00:00 the next morning); both must give the same days everywhere in CS.
#   Rscript tests/test_days.R                  (from the CS folder; also run by tests/run_tests.R)

if (!exists("check")) {
  invisible(Sys.setlocale("LC_CTYPE", if (.Platform$OS.type == "windows") "English_United States.utf8" else "C.UTF-8"))
  Sys.setenv(CS_NO_RUN = "1", OVID_RUN_SYNC = "1")
  .app <- if (file.exists("cs_pipeline.R")) "." else ".."
  suppressMessages(source(file.path(.app, "cs_pipeline.R")))
  say <- function(...) invisible(NULL)
  n_ok <- 0L
  n_bad <- 0L
  days_alone <- TRUE
  check <- function(what, cond) {
    good <- tryCatch(isTRUE(cond), error = function(e) FALSE)
    if (good) n_ok <<- n_ok + 1L else n_bad <<- n_bad + 1L
    cat(if (good) "  ok   " else "  FAIL ", what, "\n")
  }
}
if (!exists("app")) {                                       # app.R in a sandbox, as in run_tests.R, without starting it
  app <- new.env()
  assign("shinyApp", function(...) invisible(NULL), envir = app)
  local({
    old <- setwd(.app)
    on.exit(setwd(old))
    suppressMessages(sys.source("app.R", envir = app, keep.source = FALSE))
  })
  app$SETTINGS_FILE <- tempfile(fileext = ".json")
  app$VIEWER <- FALSE
  app$SETTINGS <- as.list(app$CFG)
}

cat("the day a record counts for\n")
local({
  utc <- function(x) as.POSIXct(x, tz = "UTC")
  same <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))
  no_sites <- list(sites = data.table(station = "S", snow_sensor_height_m = NA))
  rules <- list(min_complete = 0.8, water_year_start_month = 10)
  station <- function(t, ...) data.table(station = "S", stream = "T", logger_id = "1", TIMESTAMP = t, ...)

  # ---- the rule ----
  around <- utc(c("2023-06-01 23:30", "2023-06-02 00:00", "2023-06-02 00:30"))
  check("a record stamped 00:00 counts for the day that just ended, one stamped a moment later for the new day",
        identical(record_day(around), as.Date(c("2023-06-01", "2023-06-01", "2023-06-02"))) &&
          identical(record_day(utc("2023-06-02") + 0.25), as.Date("2023-06-02")) &&
          is.na(record_day(utc(NA_character_))))
  half_hours <- utc("2023-06-01") + 1800 * (0:144)
  second <- as.Date("2023-06-02")
  check("the records of a chosen day run from the first after midnight to the one stamped 00:00 at its end",
        identical(half_hours[in_days(half_hours, second, second)], utc("2023-06-02") + 1800 * (1:48)) &&
          all(in_days(half_hours)) && sum(in_days(half_hours, to = as.Date("2023-06-01"))) == 49)

  # ---- daily, monthly and water-year values ----
  hours <- seq(utc("2022-09-01 01:00"), utc("2022-11-01 00:00"), by = 3600)
  late_rain <- ifelse(hours == utc("2022-10-01 00:00"), 3, 0)          # 3 mm in the last hour of September
  p <- derive_products(station(hours, rain = late_rain, air_temp = 5), no_sites, rules)
  check("rain in the last hour of a month counts for that day, that month and that water year",
        p$daily[Date == as.Date("2022-09-30"), rain] == 3 && p$daily[Date == as.Date("2022-10-01"), rain] == 0 &&
          identical(p$monthly$Month, c("2022-09", "2022-10")) && identical(p$monthly$rain, c(3, 0)) &&
          identical(p$water_year[parameter == "rain", value], c(3, 0)))
  check("every day of a complete table has all its records, the first and the last too", all(p$daily$records == 24))
  lone <- derive_products(station(utc("2023-06-01") + 1800 * (0:48), air_temp = 5), no_sites, rules)$daily
  check("a table that starts at 00:00 has one record of the day before, which gets no value",
        identical(lone$Date, as.Date(c("2023-05-31", "2023-06-01"))) && identical(lone$records, c(1L, 48L)) &&
          is.na(lone$air_temp[1]) && lone$air_temp[2] == 5)

  # ---- one logger, two tables, run as a whole ----
  top <- tempfile("cs_days")
  raw <- file.path(top, "raw")
  proj <- file.path(top, "project")
  dir.create(raw, recursive = TRUE)
  on.exit(unlink(top, recursive = TRUE), add = TRUE)
  toa5_table <- function(id, table, t, temp, rain) {
    head <- c(sprintf('"TOA5","S%s","CR1000","%s","CR1000.Std.27","CPU:p.CR1","1234","%s"', id, id, table),
              '"TIMESTAMP","RECORD","AirTC_Avg","Rain_mm_Tot"', '"TS","RN","Deg C","mm"', '"","","Avg","Tot"')
    lines <- sprintf('"%s",%d,%s,%s', format(t, "%Y-%m-%d %H:%M:%S"), seq_along(t), temp, rain)
    writeLines(c(head, lines), file.path(raw, paste0(id, "_", table, ".dat")))
  }
  days <- seq(as.Date("2023-06-28"), as.Date("2023-07-03"), by = "day")
  temp_of <- c(10, 11, 12, 13, 14, 15)
  rain_of <- c(0, 1, 6, 0, 2, 4)
  t <- seq(utc("2023-06-29 00:30"), utc("2023-07-03 00:00"), by = 1800)
  rain <- rep(0, length(t))
  wet <- utc(c("2023-06-29 12:00", "2023-06-30 12:00", "2023-07-01 00:00", "2023-07-02 06:00"))
  rain[match(wet, t)] <- c(1, 1, 5, 2)
  toa5_table("99050", "HalfHour", t, rep(temp_of[2:5], each = 48), rain)
  toa5_table("99050", "Daily", utc(format(days + 1)), temp_of, rain_of)            # a day's row is stamped next morning
  toa5_table("99051", "HalfHour", t, rep(temp_of[2:5], each = 48) - 5, rain)
  settings <- modifyList(CFG, list(raw_dirs = raw, project_dir = proj, make_plots = FALSE, write_stitched = FALSE))
  invisible(capture.output(run_pipeline(settings)))
  derived <- function(table) {
    d <- fread(file.path(proj, "output", "derived", paste0("99050__", table, "_daily.csv")))
    d[, Date := as.Date(Date)][]
  }
  ours <- derived("HalfHour")
  loggers <- derived("Daily")
  check("CS's daily values from the half-hourly table: four full days, the rain before midnight on the day it fell",
        same(ours$Date, days[2:5]) && all(ours$records == 48) && same(ours$air_temp, temp_of[2:5]) &&
          same(ours$rain, rain_of[2:5]))
  check("the logger's own daily table is listed under the days it describes, not a day late",
        same(loggers$Date, days) && same(loggers$air_temp, temp_of) && same(loggers$rain, rain_of))
  both <- merge(ours, loggers, by = "Date")
  check("so the two tables of one logger agree on every day",
        nrow(both) == 4 && same(both$air_temp.x, both$air_temp.y) && same(both$rain.x, both$rain.y))

  joined <- load_station_all("99050", proj)
  kept <- joined[stream == "Daily" & !is.na(air_temp)]
  check("in the joined record the daily table fills only the days the half-hourly table does not cover",
        identical(kept$TIMESTAMP, utc(c("2023-06-29", "2023-07-04"))) && same(kept$air_temp, c(10, 15)))

  # ---- weighing gauges ----
  gt <- utc("2023-01-01 00:00") + 1800 * (1:480)
  last <- seq_along(gt) %% 48 == 0                                                 # 2 mm in each day's last half hour
  gauge <- c(list(station = "G", stream = "T", gauge_type = "geonor"), as.list(GAUGE_DEFAULTS$geonor),
             list(manual_servicing = ""))
  gauge$bucket_col <- "b"
  gauge$noise_mm <- "0"
  gauge$smooth_records <- "1"
  g <- process_gauge(data.table(TIMESTAMP = gt, b = 400 + cumsum(2 * last), source_file = "x.dat"), gauge)
  check("a weighing gauge's day ends with the record stamped 00:00: ten full days of 2 mm",
        nrow(g$daily) == 10 && all(g$daily$n_records == 48) && all(g$daily$qc_flag == "good") &&
          all(g$daily$precip_mm == 2))
  emptied <- 400 + cumsum(2 * last) - 30 * (gt >= utc("2023-01-06"))               # 30 mm out at the end of 5 January
  gauge$manual_servicing <- "2023-01-05"
  g2 <- process_gauge(data.table(TIMESTAMP = gt, b = emptied, source_file = "x.dat"), gauge)
  check("servicing entered as a date is found in the last half hour of that day too",
        identical(g2$servicing$Time, "2023-01-06 00:00") && abs(g2$info$total_mm - 18) < 0.01)
  pluvio <- c(list(station = "G", stream = "T", gauge_type = "pluvio2"), as.list(GAUGE_DEFAULTS$pluvio2),
              list(manual_servicing = "", bucket_only = "yes", bucket_only_start = "2023-01-03"))
  pluvio[c("bucket_col", "acc_col", "status_col")] <- c("b", "a", "")
  window_days <- function(end) {
    pluvio$bucket_only_end <- end
    total <- cumsum(2 * last)
    d <- data.table(TIMESTAMP = gt, b = 400 + total, a = total, source_file = "x.dat")
    process_gauge(d, pluvio)$info$bucket_only_days
  }
  check("a bucket-only window that ends on a date holds that whole day, one that ends at 00:00 the day before",
        window_days("2023-01-05") == 3 && window_days("2023-01-06 00:00") == 3 && window_days("2023-01-06 00:30") == 4)
  dir.create(file.path(top, "wind", "output", "stations"), recursive = TRUE)
  fwrite(data.table(station = "G", stream = "T", logger_id = "1", TIMESTAMP = gt, wind_speed = 3, air_temp = -5,
                    source_file = "x.dat"),
         file.path(top, "wind", "output", "stations", "G__T.csv"), dateTimeAs = "write.csv")
  gauge$undercatch <- "single_alter"
  g3 <- apply_undercatch(g, gauge, list(project_dir = file.path(top, "wind")))
  by_day <- g3$interval[, .(mm = sum(precip_corrected_mm)), by = .(Date = record_day(TIMESTAMP))]
  check("the undercatch correction adds up over the same days",
        same(g3$daily$Date, by_day$Date) && same(g3$daily$precip_corrected_mm, round(by_day$mm, 3)) &&
          all(g3$daily$precip_corrected_mm > 2))

  # ---- combined records ----
  source_row <- function(station, priority, start = "", end = "") {
    data.table(composite = "c", parameter = "air_temp", station = station, stream = "HalfHour", start = start,
               end = end, priority = priority, offset = "", step = "day", notes = "")
  }
  daily_of <- function(...) {
    build_composite(rbind(...), proj)$record[, .(Date = as.Date(TIMESTAMP), value, station)]
  }
  combined <- daily_of(source_row("99051", "1", start = "2023-07-01"), source_row("99050", "2"))
  check("a combined record by day has the same days, and a source that starts on a date gives none of the day before",
        same(combined$Date, days[2:5]) && same(combined$value, c(11, 12, 8, 9)) &&
          identical(combined$station, rep(c("99050", "99051"), each = 2)))
  ended <- daily_of(source_row("99051", "1", end = "2023-06-30"), source_row("99050", "2"))
  check("a source that ends on a date supplies that whole day", same(ended$value, c(6, 7, 13, 14)))

  # ---- periods given as dates ----
  june_30 <- as.Date("2023-06-30")
  exported <- flagged_station("99050", "HalfHour", proj, from = june_30, to = june_30)
  check("an export of one day holds that day's 48 records, from 00:30 to 00:00",
        identical(range(exported$TIMESTAMP), utc(c("2023-06-30 00:30", "2023-07-01 00:00"))) && nrow(exported) == 48)
  check("and of the logger's own daily table the row that describes that day",
        same(flagged_station("99050", "Daily", proj, from = june_30, to = june_30)$air_temp, 12))
  zip <- file.path(top, "export.zip")
  build_export(proj, data.table(station = "99050", stream = c("HalfHour", "Daily")), zip, from = june_30,
               to = june_30, flags = FALSE, summaries = FALSE, report = FALSE)
  utils::unzip(zip, exdir = file.path(top, "export"))
  contents <- fread(file.path(top, "export", "campbell_export", "contents.csv"))
  check("an export without flags takes the same records",
        identical(contents$records, c(48L, 1L)) && all(contents$last == utc("2023-07-01")))
  stations <- data.table(station = "99050", stream = "HalfHour", records = 192, first = "2023-06-29 00:00:00",
                         last = "2023-07-01 12:00:00")
  check("the period offered on Export starts with the day of the first record",
        identical(app$cs_station_dates(stations)$period, as.Date(c("2023-06-28", "2023-07-01"))))
  check("the Simple view counts the days of the period by the same rule, and names its first and last day so",
        app$sp_cs_facts(list(stations = stations), proj)$f$span == 4L &&
          identical(app$sp_cs_day(utc(c("2023-06-29 00:00", "2023-07-01 12:00"))), c("2023-06-28", "2023-07-01")))

  # ---- Plot and explore ----
  mine <- joined[stream == "HalfHour"]
  by <- function(res) app$aggregate_records(mine, c("air_temp", "rain"), res)
  check("daily means on Plot and explore are the daily values, dated by their day",
        identical(by("day")$TIMESTAMP, utc(format(days[2:5]))) && same(by("day")$air_temp, temp_of[2:5]) &&
          same(by("day")$rain, rain_of[2:5]))
  check("monthly totals too: the rain before midnight on 30 June is June's",
        identical(by("month")$TIMESTAMP, utc(c("2023-06-01", "2023-07-01"))) && same(by("month")$rain, c(7, 2)))
  year_ends <- utc(c("2022-10-01 00:00", "2022-10-01 00:30", "2023-01-01 00:00", "2023-01-01 00:30"))
  ends <- data.table(TIMESTAMP = year_ends, rain = c(1, 2, 4, 8))
  total <- function(by) unlist(app$stat_breakdown(ends, "rain", by, "sum")[, -(1:2)])
  check("Summaries by year, month and water year put a record stamped 00:00 with the period that just ended",
        identical(total("year"), c(`2022` = 7, `2023` = 8)) &&
          identical(total("month"), c(Jan = 8, Sep = 1, Oct = 2, Dec = 4)) &&
          identical(total("wy"), c(`2022` = 1, `2023` = 14)))

  # ---- what the pages show and send to the shared chart, whose daily view is worked out in the browser ----
  if (requireNamespace("shiny", quietly = TRUE)) local({
    sent <- list()
    subtitle <- ""
    compared <- ""
    home <- ""
    before <- list(send = app$ts_view_send, settings = app$SETTINGS)
    on.exit({
      app$ts_view_send <- before$send
      app$SETTINGS <- before$settings
    })
    app$ts_view_send <- function(session, id, t, ..., stamp_end = FALSE) {
      sent[[id]] <<- list(t = t, stamp_end = stamp_end)
    }
    app$SETTINGS$project_dir <- proj
    shiny::testServer(app$server, {
      session$setInputs(rf_show = "all", au_station = "All", au_column = "All")            # pages not looked at here
      session$setInputs(project_dir = proj, nav = "Explore", ex_tab = "One station", ex_kind = "ts",
                        ex_station = "99050", ex_params = "air_temp", ex_res = "raw", ex_dates = c(june_30, june_30))
      session$flushReact()
      subtitle <<- ex_g()$labels$subtitle
      session$setInputs(ex_tab = "Compare stations", cp_param = "air_temp", cp_stations = c("99050", "99051"),
                        cp_res = "hour", cp_diff = "")
      session$flushReact()
      compared <<- output$cp_stats
      session$setInputs(nav = "Home", hm_chips = character())
      session$flushReact()
      home <<- output$hm_cards$html
    })
    check("one day on One station is drawn from 00:30 to 00:00, and the saved picture names that day only",
          identical(range(sent$ex_tsv$t), utc(c("2023-06-30 00:30", "2023-07-01 00:00"))) &&
            grepl("2023-06-30 to 2023-06-30", subtitle, fixed = TRUE))
    # 99050 has the days of its own daily table as well (28 June and 3 July), 99051 the half-hourly ones only
    dates <- regmatches(compared, gregexpr("2023-[0-9]{2}-[0-9]{2}", compared))[[1]]
    check("Home and Compare stations name the last day, not the morning after it",
          grepl("last 30 days to 2023-07-02", home, fixed = TRUE) &&
            identical(dates, c("2023-06-28", "2023-07-03", "2023-06-29", "2023-07-02")))
    check("Home and One station say how their records are stamped; Compare stations sends hours, dated by their start",
          isTRUE(sent$ex_tsv$stamp_end) && isTRUE(sent$hm_plot$stamp_end) && isFALSE(sent$cp_tsv$stamp_end))
  })

  # ---- flags made from days ----
  d <- seq(as.Date("2022-01-01"), as.Date("2022-12-31"), by = "day")
  base <- -15 * cos(2 * pi * as.numeric(d - d[1]) / 365)
  high <- as.Date(c("2022-07-10", "2022-07-14"))
  means <- function(x) data.table(Date = d, parameter = "air_temp", value = base + x)
  set.seed(3)
  noise <- function() rnorm(length(d), 0, 0.3)
  FLAGS$list <- list()
  neighbour_checks(list(`A__T` = means(noise()), `B__T` = means(2 + noise()), `C__T` = means(1 + noise()),
                        `D__T` = means(noise() + 9 * (d >= high[1] & d <= high[2]))), CFG)
  flag <- rbindlist(FLAGS$list)
  FLAGS$list <- list()
  july <- seq(utc("2022-07-01"), utc("2022-08-01"), by = 1800)
  marked <- july[july >= parse_time(flag$start) & july <= parse_time(flag$end)]
  check("a flag on days marks those days' records: 48 a day, and a daily table's row for each",
        nrow(flag) == 1 && identical(range(marked), utc(c("2022-07-10 00:30", "2022-07-15 00:00"))) &&
          length(marked) == 5 * 48 &&
          same(record_day(marked[as.numeric(marked) %% 86400 == 0]), seq(high[1], high[2], by = "day")))

  # ---- stored results, and every page ----
  here <- environment(derive_products)
  changed <- new.env(parent = here)
  changed$record_day <- function(t) as.Date(t)
  check("a change to the rule redoes every station's stored result",
        !identical(code_fingerprint("derive_products", env = changed), code_fingerprint("derive_products", env = here)))
  files <- c(file.path(.app, "home.R"),
             list.files(file.path(.app, c("R", "pages", "simple")), "\\.R$", full.names = TRUE, recursive = TRUE))
  code <- rbindlist(lapply(files, function(f) data.table(file = basename(f), line = readLines(f, warn = FALSE))))
  own <- code[grepl("as\\.Date\\([^()]*TIMESTAMP|month\\(TIMESTAMP|/ 86400\\) \\* 86400", line)]
  own <- own[!grepl("hour = ", line, fixed = TRUE)]                # the chart by day and hour: both are the stamp's own
  if (nrow(own)) print(own[, .(file, line = substr(trimws(line), 1, 100))])
  check("no page or step works out a record's day on its own: all use record_day()", !nrow(own))
})

if (exists("days_alone")) {
  cat(sprintf("\n%d passed, %d failed\n", n_ok, n_bad))
  quit(status = if (n_bad) 1 else 0)
}

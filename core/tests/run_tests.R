# core/tests/run_tests.R  --  Tests of the shared core on its own (no app): the deployment sheet (deployments.R), set-up table rules, the editor, and
# the output kept while a run goes (manifest.R).
#   Rscript core/tests/run_tests.R      (exit status 1 if anything fails)
suppressMessages(library(data.table))
CORE_DIR <- local({ a <- grep("^--file=", commandArgs(FALSE), value = TRUE); if (length(a)) dirname(dirname(normalizePath(sub("^--file=", "", a[1])))) else "core" })
for (.f in c("util", "convert", "audit", "cache", "manifest", "projects", "config", "calibration",
             "table_rules", "metasheet", "import", "deployments"))
  source(file.path(CORE_DIR, paste0(.f, ".R")))
SERIAL_KEEP <- "alnum"; RES <- new.env(); RES$ok <- 0L; RES$fail <- character()
check <- function(what, cond) { if (isTRUE(cond)) { RES$ok <- RES$ok + 1L; cat("  ok   ", what, "\n") } else { RES$fail <- c(RES$fail, what); cat("  FAIL ", what, "\n") } }
t <- function(x) as.POSIXct(x, tz = "UTC")
# What a child process printed (its stdout and stderr files), shown when it did not do what a test waited for, so a failure on
# another system (GitHub's Windows runner) says why. The last 15 lines of each file that has any.
show_child_output <- function(files) for (f in files[file.exists(files)]) { x <- readLines(f, warn = FALSE)
  if (length(x)) cat("    ", basename(f), ":\n", paste0("      ", utils::tail(x, 15), "\n"), sep = "") }

# A project linked into a synthetic raw folder must refuse edits before creating even a history file.
local({
  source(file.path(CORE_DIR, "rename.R"), local = TRUE)
  source(file.path(CORE_DIR, "metasheet_ui.R"), local = TRUE)
  source(file.path(dirname(CORE_DIR), "GS", "pages", "fct_gpr_flow.R"), local = TRUE)
  folder <- tempfile("boundary")
  project <- file.path(folder, "project")
  raw <- file.path(folder, "input")
  dir.create(project, recursive = TRUE)
  dir.create(raw)
  if (file.symlink(raw, file.path(project, "config"))) {
    previous <- get0("CFG", envir = globalenv())
    assign("CFG", list(project_dir = project, raw_dirs = raw), envir = globalenv())
    on.exit(if (is.null(previous)) rm(CFG, envir = globalenv()) else assign("CFG", previous, envir = globalenv()))
    calls <- list(
      quote(rename_apply(project, data.table())),
      quote(rename_undo(project, list())),
      quote(dep_accept_dates(project, data.table())),
      quote(dep_split(project, "0001", "2026-12-01")),
      quote(meta_write_spec(data.table(), project)),
      quote(meta_ensure_file(project, data.table(field = "serial"))),
      quote(apply_config_import(list(), project)),
      quote(write_cfg(data.table(), project, "surveys", who = "app")),
      quote(gpr_flow_save(project, "A", list(), 0.1)),
      quote(gpr_marker_add(project, "A", 1)),
      quote(gpr_marker_drop_last(project, "A")),
      quote(gpr_pick_add(project, data.table())),
      quote(gpr_pick_drop_last(project, "A"))
    )
    for (expr in calls) {
      refusal <- tryCatch(eval(expr), error = identity)
      check(paste("Refuses a linked raw folder in", expr[[1]]),
            inherits(refusal, "ovid_project_check") && !length(list.files(raw, all.files = TRUE, no.. = TRUE)))
    }
  }
})
cat("deployment sheet: cleaning\n")
ex <- fread(file.path(CORE_DIR, "templates", "metadata_example.csv"), colClasses = "character", na.strings = NULL)
map <- meta_guess(names(ex), meta_defaults(DEPLOY_FIELDS)); x <- copy(ex); setnames(x, map)
cl <- dep_clean(x); r <- cl$rows
check("the template's headings are recognised as the eight fields", identical(map, DEPLOY_COLS))
check("serials are cleaned (leading zeros of all-digit serials go, letters stay)", identical(r$.serial, c("10000001", "1000002", "1000002", "1000003", "1000004", "E00001", "123")))
check("a year alone stands for the whole year; a To is inclusive", r$.from_prec[4] == "year" && format(r$.from[4]) == "2019-01-01" && format(r$.to[2], "%H:%M:%S") == "23:59:59")
check("the example has no problems", !nrow(cl$problems))
bad <- data.table(serial = c("SN: 123", "123", "", "77"), from = c("2024-05-01", "2024-06-01", "", "Sept 2024"), to = c("2024-07-01", "", "", "2024-01-01"),
                  latitude = c("60 06 11 N", "", "", "60.1"), longitude = c("120 06 30 W", "120.1", "", "-120.1"))
cb <- dep_clean(bad)
check("SN: prefixes, DMS coordinates and month names are read", cb$rows$.serial[1] == "123" && abs(cb$rows$.lat[1] - 60.10306) < 1e-4 && cb$rows$.lon[1] < 0 && cb$rows$.from_prec[4] == "month")
check("problems: overlapping rows of one serial, To before From, a missing serial, a west longitude without its minus",
      all(c("overlaps", "before From", "no serial", "minus sign") %in% unlist(lapply(c("overlaps", "before From", "no serial", "minus sign"), function(k) if (any(grepl(k, cb$problems$problem))) k))))

cat("deployment sheet: what the files say, and matching\n")
files <- data.table(serial = c("1000002", "1000002", "1000002", "1000003", "1000004", "10000001", ""), name = c("ST01", "ST01", "ST02", "Upland", "Upland", "Outlet", "x"),
                    first = t(c("2022-06-01", "2023-06-01", "2023-09-25", "2019-06-01", "2021-09-12", "2020-01-01", "2020-01-01")),
                    last = t(c("2023-06-01", "2023-09-20", "2024-09-01", "2021-09-01", "2024-09-01", "2024-01-01", "2020-02-01")), file = paste0("f", 1:7))
pr <- dep_propose(files); d <- pr$deployments
check("files become deployments: a serial saved under a new name later is a second deployment; a file with no serial is set apart",
      nrow(d) == 5 && sum(d$serial == "1000002") == 2 && nrow(pr$unassigned) == 1)
m <- dep_match(r, d)
check("rows match by dates, by year, or by the station name saved in the files; a serial with no files is 'no data'",
      identical(m$match, c("name", "dates", "dates", "year", "dates", "no data", "no data")) && m$files[2] == 2 && m$dep_ids[3] == "1000002#2")
check("a serial with one deployment and no dates or name to go by is matched as its only one",
      dep_match(dep_clean(data.table(serial = "1000003"))$rows, d)$match == "only")
check("every deployment the files show is claimed by a row", !nrow(dep_unclaimed(m, d)))

cat("deployment sheet: merging\n")
new <- data.table(serial = c("1000002", "10000001", "555"), station = c("Transect 3", "Outlet", "New"), from = c("2024-09-30", "", ""), notes = c("", "checked", ""), latitude = c("", "60.2", ""))
mg <- dep_merge(x, new); o <- mg$rows; lg <- mg$log
check("a later row at another station closes the open one the day before, and is added", any(lg$action == "closed" & lg$now == "2024-09-29") && sum(dep_serial(o$serial) == "1000002") == 3)
check("blank cells are filled, a differing filled cell is a conflict kept as it was, a new serial is added, nothing is deleted",
      any(lg$action == "conflict" & lg$field == "latitude") && nrow(o) == nrow(ex) + 2 && any(lg$action == "added" & lg$serial == "555"))
check("the summary line counts each action", grepl("added", dep_merge_summary(lg)) && grepl("closed", dep_merge_summary(lg)))

cat("deployment sheet: against the files an app listed\n")
local({ pd <- tempfile("dep"); dir.create(file.path(pd, "config"), recursive = TRUE); dir.create(file.path(pd, "output", "audit"), recursive = TRUE)
  fwrite(x, file.path(pd, "config", DEPLOY_SHEET))
  fwrite(files[, .(serial, title = name, first_ts = format(first), last_ts = format(last), rel = file, status = "ok")][nzchar(serial)][, serial := fifelse(serial == "10000001", "999", serial)],
         file.path(pd, "output", "audit", "files.csv"))
  ck <- dep_check(pd, list(file = "output/audit/files.csv", serial = "serial", name = "title", file_col = "rel"))
  check("the check lists each row's match and the deployments found in no row", nrow(ck$rows) == 7 && ck$rows[1, match] == "no data" && nrow(ck$unclaimed) == 1 && ck$unclaimed$serial == "999")
  add <- dep_rows_found(ck$unclaimed); mg <- dep_merge(read_cfg(file.path(pd, "config", DEPLOY_SHEET)), add)
  check("adding what was found names the station from the files and keeps every row", nrow(mg$rows) == 8 && mg$rows[serial == "999", station] == "Outlet") })

cat("deployment sheet: accepting a suggested match\n")
local({ pd <- tempfile("depacc"); dir.create(file.path(pd, "config"), recursive = TRUE)
  fwrite(data.table(serial = c("1000003", "1000002"), station = c("Upland", "ST01"), from = c("2019", "2022-06-01"), to = c("", "2023-06-01")), file.path(pd, "config", DEPLOY_SHEET))
  r <- dep_match(dep_clean(read_cfg(file.path(pd, "config", DEPLOY_SHEET)))$rows, d)
  dep_accept_dates(pd, r); x <- read_cfg(file.path(pd, "config", DEPLOY_SHEET))
  check("Accept writes a suggested match's first and last record day into From and To, and leaves a match by dates as it is",
        r$match[1] == "year" && x$from[1] == "2019-06-01" && x$to[1] == "2021-09-01" && x$from[2] == "2022-06-01" && x$to[2] == "2023-06-01") })

cat("set-up tables: declared rules\n")
local({ d <- data.table(serial = c("1", "1", "2", "", "3"), start = c("2024-01-01", "2024-05-01", "bad", "", "2024-01-01"), end = c("2023-01-01", "", "", "", ""),
                        latitude = c("61", "95", "x", "", "61"), mode = c("shift", "zap", "", "", "shift"), notes = "")
  d <- rbind(d, d[5])
  pd <- tempfile("rules"); dir.create(file.path(pd, "config"), recursive = TRUE); fwrite(data.table(serial = c("1", "2")), file.path(pd, "config", "known.csv"))
  x <- table_check(d, table_rules(names(d), list(required = "serial", choices = list(mode = c("shift", "drift")), unique = c("serial", "start"),
                                                 known = list(serial = known_from("config/known.csv", "serial")))), pd)
  has <- function(r, col, txt) any(x$row == r & x$column == col & grepl(txt, x$problem))
  check("dates, numbers and ranges, periods that run backwards, choices, keys used twice, unknown values and repeated rows are found; a blank row is not",
        has(1, "end", "before start") && has(2, "latitude", "outside") && has(3, "start", "not a date") && has(3, "latitude", "not a number") && has(2, "mode", "not one of") &&
        has(6, "serial", "same serial and start") && has(5, "serial", "not a serial this project has") && has(6, "serial", "same as row 5") && !any(x$row == 4))
  res <- data.table(level = "error", area = "Clock corrections", item = "row 1", problem = "own check")
  CONFIG_FILES <<- list(time = list(file = "time_corrections.csv", label = "Clock corrections"))
  fwrite(d, file.path(pd, "config", "time_corrections.csv")); y <- with_declared(res, pd)
  check("the set-up check adds the declared findings, leaving out a row the app's own check already names", nrow(y) > 1 && sum(grepl("row 1", y$item)) == 1)
  rm(CONFIG_FILES, envir = globalenv()) })

cat("set-up tables: the editor\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "editor.R"))
  f <- tempfile(fileext = ".csv"); fwrite(data.table(station = c("A", "B"), start = c("2024-01-01", "2024-02-01"), end = c("", "")), f)
  testServer(ovid_edit_server, args = list(path = reactive(f), reload = reactive(0)), {
    session$flushReact(); n0 <- nrow(data())
    session$setInputs(add = 1); n1 <- nrow(data()); session$setInputs(undo = 1); n2 <- nrow(data())
    check("Undo takes back the last change not yet saved", n1 == n0 + 1 && n2 == n0 && !dirty())
    d <- data(); d$end[1] <- "2023-01-01"; data(d); session$flushReact()
    check("the editor lists what the table's rules find as it is edited", grepl("end is before start", paste(as.character(output$checks), collapse = ""))) }) })

cat("deployment sheet and an app's logger list (one sheet)\n")
local({ pd <- tempfile("ms"); dir.create(file.path(pd, "config"), recursive = TRUE)
  fields <- data.table(field = c("serial", "site", "start", "notes", "depth"), type = c("text", "text", "date", "text", "text"), identifies = c("TRUE", "", "", "", ""))
  old <- data.table(serial = c("111", "222", "444"), site = c("Own site", "", "Far"), start = c("", "2021-06-01", ""), notes = "", depth = c("", "", "2 m"))
  fwrite(old, file.path(pd, "config", "metadata.csv"))
  fwrite(data.table(serial = c("111", "222", "333"), site = c("Plot", "", "New"), station = "", from = c("2020-05-01", "2021-06-01", ""), to = "", notes = c("", "checked", "")),
         file.path(pd, "config", "deployment_sheet.csv"))
  dep <- function(r) data.table(serial = r$serial, site = dep_where(r), start = dep_day(r$.from), notes = r$notes)
  CONFIG_FOLDS <<- list(list(from = "metadata.csv", into = "deployment_sheet.csv", fold = meta_fold(fields, dep))); on.exit(rm(CONFIG_FOLDS, envir = globalenv()))
  if (.Platform$OS.type == "unix") {
    linked <- tempfile("legacy")
    dir.create(linked)
    if (file.symlink(file.path(pd, "config"), file.path(linked, "config"))) {
      refusal <- tryCatch(config_migrate_guarded(linked, "test", pd), error = identity)
      check("Legacy migration refuses a linked raw folder without writing a marker",
            inherits(refusal, "ovid_project_check") && !file.exists(file.path(pd, "config", CFG_MIGRATED)))
    }
  }
  AUDIT$problems <- list()
  done <- config_migrate_guarded(pd, "test")
  sh <- read_cfg(file.path(pd, "config", "deployment_sheet.csv"))
  check("the logger list moves into the deployment sheet once: one row per logger, its own columns kept, the old file left in place",
        identical(done, "metadata.csv") && nrow(sh) == 4 && sh[serial == "111", site] == "Own site" && sh[serial == "444", depth] == "2 m" && file.exists(file.path(pd, "config", "metadata.csv")))
  check("where both gave a value and they differ, the logger list's (typed) is kept and the difference listed",
        any(grepl("111: the deployment sheet gave site 'Plot'", vapply(AUDIT$problems, function(x) x$problem, ""))))
  check("a second read moves nothing again (config/migrated.json)", !length(config_migrate(pd, "test")) && nrow(read_cfg(file.path(pd, "config", "deployment_sheet.csv"))) == 4)
  source(file.path(CORE_DIR, "metasheet_ui.R"), local = TRUE)
  alias <- tempfile("alias")
  dir.create(file.path(alias, "config"), recursive = TRUE)
  fwrite(data.table(`Serial number` = "111"), dep_sheet_path(alias))
  meta_ensure_file(alias, data.table(field = "serial"))
  check("An alias-only change to a sheet heading is saved", identical(names(read_cfg(dep_sheet_path(alias))), "serial"))
  project_guarded <- function(...) stop("a complete sheet should not request a write lock")
  check("Reading a complete sheet needs no project lock",
        meta_ensure_file(pd, data.table(field = "serial")))
  ms <- meta_sheet(pd, fields, deploy = dep)
  check("the sheet as the app reads it: From gives the start, the optional columns come along, only the serial is needed",
        format(ms[serial == "111", start]) == "2020-05-01" && ms[serial == "222", notes] == "checked" && ms[serial == "444", depth] == "2 m" && "333" %in% ms$serial)
  sh[serial == "111", start := "2020-06-01"]; fwrite(sh, file.path(pd, "config", "deployment_sheet.csv"))
  ms <- meta_sheet(pd, fields, deploy = dep, report = FALSE); cf <- attr(ms, "conflicts")
  check("a typed value wins over what From and To give, and the difference is listed; the same date written two ways is no difference",
        format(ms[serial == "111", start]) == "2020-06-01" && nrow(cf) == 1 && cf$field == "start" && cf$sheet == "2020-05-01") })

cat("the deployment sheet: Split here (deployments.R)\n")
local({ d <- data.table(serial = "A1", site = "Bog", station = "", from = "2020-01-01", to = "", latitude = "", longitude = "", notes = "")
  x <- dep_split_rows(d, "A1", "2020-06-01")
  check("a split inside a row ends it the day before and starts a copy of it on the day", nrow(x) == 2 && identical(x$to, c("2020-05-31", "")) && identical(x$from, c("2020-01-01", "2020-06-01")) &&
        all(x$site == "Bog") && grepl("split here", x$notes[2]))
  check("the same split again changes nothing; the sheet's splits are read back", nrow(dep_split_rows(x, "A1", "2020-06-01")) == 2 && identical(dep_splits(x)$at, "2020-06-01"))
  y <- dep_split_rows(d[0], "B2", "2021-03-01", place = list(site = "Fen"))
  check("a logger the sheet does not list gets two rows, before and after the gap, at the app's place for it", nrow(y) == 2 && identical(y$to, c("2021-02-28", "")) && all(y$site == "Fen"))
  source(file.path(CORE_DIR, "grouping.R"), local = TRUE)
  pd <- tempfile("sp"); dir.create(file.path(pd, "config"), recursive = TRUE); fwrite(d, file.path(pd, "config", "deployment_sheet.csv"))
  fwrite(data.table(serial = "A1", at = "2020-06-01", note = ""), file.path(pd, "config", GROUP_SPLIT_FILE))
  r <- group_split_fold()$fold(read_cfg(file.path(pd, "config", GROUP_SPLIT_FILE)), read_cfg(file.path(pd, "config", "deployment_sheet.csv")), pd)
  check("an older version's logger_splits.csv becomes rows of the sheet", nrow(r$rows) == 2 && identical(dep_splits(r$rows)$at, "2020-06-01")) })

cat("runs: the last finished output kept while a run goes\n")
local({ for (.f in c("cache", "manifest")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  APP_NAME <- "Ovid Core // TEST"; say <- function(...) invisible()
  pd <- file.path(tempfile("proj"), "p"); dir.create(file.path(pd, "output", "stations"), recursive = TRUE); dir.create(file.path(pd, "cache"))
  writeLines("old", file.path(pd, "output", "stations", "A.csv")); writeLines("old cache", file.path(pd, "cache", "old.rds"))
  Sys.setFileTime(file.path(pd, "cache", "old.rds"), Sys.time() - 3600)
  cfg <- list(project_dir = pd, raw_dirs = { r <- tempfile("raw"); dir.create(r); r })
  r <- tryCatch(run_project(cfg, function() { writeLines("half", file.path(pd, "output", "stations", "A.csv")); writeLines("new", file.path(pd, "output", "stations", "B.csv"))
    writeLines("new cache", file.path(pd, "cache", "new.rds")); stop("broke part way") }), error = function(e) conditionMessage(e))
  o <- file.path(pd, "output")
  check("a run that fails puts the output back as the last finished run left it",
        identical(r, "broke part way") && readLines(file.path(o, "stations", "A.csv")) == "old" && !file.exists(file.path(o, "stations", "B.csv")) && !dir.exists(file.path(pd, OUTPUT_KEPT)))
  check("... keeps the stopped run's log and says what happened", length(list.files(file.path(o, "logs"), "\\.log$")) == 1 && grepl("put back", run_restored(pd)) && !nzchar(run_incomplete(pd)))
  check("... and drops the cached results it made, keeping the older ones", !file.exists(file.path(pd, "cache", "new.rds")) && file.exists(file.path(pd, "cache", "old.rds")))
  CACHE_INPUT_ONLY <- "sources"; dir.create(file.path(pd, "cache", "sources", "S"), recursive = TRUE)        # an app's input-only cache (RS scans)
  tryCatch(run_project(cfg, function() { writeLines("scan", file.path(pd, "cache", "sources", "S", "exif.rds")); writeLines("step", file.path(pd, "cache", "step.rds")); stop("broke") }), error = function(e) NULL)
  check("... but keeps the cache an app marks as read from its inputs only (RS cache/sources)", file.exists(file.path(pd, "cache", "sources", "S", "exif.rds")) && !file.exists(file.path(pd, "cache", "step.rds")))
  rm(CACHE_INPUT_ONLY)
  run_project(cfg, function() writeLines("new", file.path(pd, "output", "stations", "A.csv")))
  check("a run that finishes keeps its output and removes the copy", readLines(file.path(o, "stations", "A.csv")) == "new" && !dir.exists(file.path(pd, OUTPUT_KEPT)) && !nzchar(run_restored(pd)))
  output_keep(pd); writeLines("half", file.path(o, "stations", "A.csv"))                      # a run whose process was killed
  check("a copy left by a killed run is put back when the app starts", nzchar(output_recover(pd)) && readLines(file.path(o, "stations", "A.csv")) == "new")
  OUTPUT_COPY_MAX <- 0; disk_clones <- function(path) FALSE
  check("no copy is kept of an output too large to copy; the run log says so", grepl("limit for a full copy", output_keep(pd)))
  DISK_MIN <- Inf
  check("a run does not start on a full drive", inherits(tryCatch(run_project(cfg, function() NULL), error = function(e) e), "ovid_project_check"))
  check("the free space of a drive is read", isTRUE(disk_free(pd) > 0))
  check("folders a cloud service syncs are recognised, others are not",
        identical(vapply(c("~/Library/Mobile Documents/com~apple~CloudDocs/raw", "~/Library/CloudStorage/OneDrive-Org/p", "C:/Users/x/Dropbox (Personal)/raw", "/data/raw"), cloud_service, "", USE.NAMES = FALSE),
                  c("iCloud Drive", "OneDrive", "Dropbox", ""))) })

cat("runs: one run at a time (the project lock), with real processes\n")
local({ for (.f in c("cache", "manifest")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  APP_NAME <- "Ovid Core // TEST"; say <- function(...) invisible()
  base <- tempfile("lockt"); dir.create(base); base <- normalizePath(base, winslash = "/")
  rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  # Takes the lock when told to go, keeps it until every process has answered (45 s at most), then releases it. A fixed
  # 3 s was too short on Windows, where R retries a refused rename for 5 s: a second process then found the lock free.
  child <- file.path(base, "child.R")
  writeLines(c("a <- commandArgs(TRUE); suppressMessages(library(data.table)); APP_NAME <- 'Ovid Core // TEST'",
               "for (f in c('util', 'audit', 'cache', 'manifest')) source(file.path(a[1], paste0(f, '.R')))",
               "writeLines('', file.path(a[3], paste0('ready_', Sys.getpid()))); while (!file.exists(file.path(a[3], 'go'))) Sys.sleep(0.01)",
               "lk <- tryCatch(project_lock(list(project_dir = a[2])), error = function(e) NULL)",
               "if (is.null(lk)) { cat('refused\\n', file = file.path(a[3], paste0('out_', Sys.getpid()))); quit(save = 'no') }",
               "cat('enter', format(Sys.time(), '%OS3'), '\\n', file = file.path(a[3], paste0('out_', Sys.getpid())))",
               "t0 <- Sys.time()",
               "answered <- function() length(list.files(a[3], '^out_')) >= as.integer(a[4])",
               "while (!answered() && difftime(Sys.time(), t0, units = 'secs') < 45) Sys.sleep(0.05)",
               "ok <- lock_owned(lk)",
               "project_unlock(lk)",
               "cat('leave', ok, '\\n', file = file.path(a[3], paste0('out_', Sys.getpid())), append = TRUE)"), child)
  race <- function(pd, n = 4) {                       # n processes released at once; returns what each wrote
    sig <- file.path(base, basename(tempfile("sig"))); dir.create(sig)
    for (i in seq_len(n)) system2(rs, c("--vanilla", shQuote(child), shQuote(CORE_DIR), shQuote(pd), shQuote(sig), n), wait = FALSE,
                                  stdout = file.path(sig, paste0("log_", i, ".txt")), stderr = file.path(sig, paste0("err_", i, ".txt")))
    t0 <- Sys.time(); while (length(list.files(sig, "^ready_")) < n && difftime(Sys.time(), t0, units = "secs") < 60) Sys.sleep(0.05)
    writeLines("", file.path(sig, "go"))
    t0 <- Sys.time(); while ((length(list.files(sig, "^out_")) < n || any(vapply(list.files(sig, "^out_", full.names = TRUE), function(f) { x <- readLines(f, warn = FALSE); x[1] != "refused" && length(x) < 2 }, NA))) &&
                             difftime(Sys.time(), t0, units = "secs") < 60) Sys.sleep(0.1)
    out <- vapply(list.files(sig, "^out_", full.names = TRUE), function(f) paste(readLines(f, warn = FALSE), collapse = " | "), "")
    if (length(out) < n) show_child_output(list.files(sig, "^(log|err)_", full.names = TRUE))   # a child that never answered: what it printed
    out }
  said <- function(r, pd) cat("    each process said:", if (length(r)) paste0("[", r, "]") else "(nothing)", "\n    left in the project:", list.files(pd, all.files = TRUE, no.. = TRUE), "\n")
  pd1 <- file.path(base, "p1"); dir.create(pd1); r1 <- race(pd1)
  if (!(length(r1) == 4 && sum(startsWith(r1, "enter")) == 1 && sum(r1 == "refused") == 3)) said(r1, pd1)
  check("four processes asking for a free lock at once: exactly one enters, the others are refused, and the lock is gone after",
        length(r1) == 4 && sum(startsWith(r1, "enter")) == 1 && sum(r1 == "refused") == 3 && grepl("leave TRUE", r1[startsWith(r1, "enter")]) && !dir.exists(file.path(pd1, PROJECT_LOCK)))
  dead <- as.integer(system2(rs, c("--vanilla", "-e", shQuote("cat(Sys.getpid())")), stdout = TRUE))
  pd2 <- file.path(base, "p2"); dir.create(file.path(pd2, PROJECT_LOCK), recursive = TRUE)
  writeLines(c(paste0("pid: ", dead), paste0("host: ", Sys.info()[["nodename"]]), "started: earlier", "token: old"), file.path(pd2, PROJECT_LOCK, "run.txt"))
  r2 <- race(pd2); if (!(length(r2) == 4 && sum(startsWith(r2, "enter")) == 1 && sum(r2 == "refused") == 3)) said(r2, pd2)
  check("four processes taking over a lock whose process has ended: exactly one enters", length(r2) == 4 && sum(startsWith(r2, "enter")) == 1 && sum(r2 == "refused") == 3)
  pd3 <- file.path(base, "p3"); dir.create(pd3)
  a <- project_lock(list(project_dir = pd3))
  Sys.setFileTime(a, Sys.time() - 3 * 86400)
  old <- tryCatch({ project_lock(list(project_dir = pd3)); "taken" }, error = function(e) conditionMessage(e))
  check("a live run keeps its lock however old it is", grepl("Another run is going", old) && lock_owned(a))
  writeLines(c(paste0("pid: ", dead), paste0("host: ", Sys.info()[["nodename"]]), "started: earlier", paste0("token: ", attr(a, "token"))), file.path(a, "run.txt"))
  b <- project_lock(list(project_dir = pd3))                                       # a judged gone (pid ended): b takes over
  check("a former owner's late release never removes the new lock", !isTRUE(project_unlock(a)) && dir.exists(b) && lock_owned(b) && isTRUE(project_unlock(b)) && !dir.exists(b))
  dir.create(file.path(pd3, PROJECT_LOCK)); writeLines(c("pid: 1", "host: some-other-computer", "started: 2026-01-01 10:00:00", "token: x"), file.path(pd3, PROJECT_LOCK, "run.txt"))
  far <- tryCatch({ project_lock(list(project_dir = pd3)); "taken" }, error = function(e) conditionMessage(e))
  writeLines("\x01garbled", file.path(pd3, PROJECT_LOCK, "run.txt"))
  blank <- tryCatch({ project_lock(list(project_dir = pd3)); "taken" }, error = function(e) conditionMessage(e))
  check("a lock from another computer, or one that cannot be read, is not taken over; the message says how to clear it",
        grepl("some-other-computer", far) && grepl("cannot tell", far) && grepl("cannot tell", blank) && dir.exists(file.path(pd3, PROJECT_LOCK)))
  unlink(file.path(pd3, PROJECT_LOCK), recursive = TRUE)
  cfg <- list(project_dir = pd3, raw_dirs = { r <- file.path(base, "raw"); dir.create(r); r })
  check("Linux boot ticks are compared only with boot ticks",
        !pid_reused("ticks-100", "ticks-100") && pid_reused("ticks-100", "ticks-101") &&
          !pid_reused("1000", "ticks-101") && !pid_reused("unknown", "101"))
  local({
    saved_write <- journal_write
    journal_write <- function(pd, run, phase, ...) {
      if (identical(phase, "committed")) stop("simulated full disk")
      saved_write(pd, run, phase, ...)
    }
    environment(run_project) <- environment()
    failure <- tryCatch(run_project(cfg, function() NULL), error = identity)
    check("A failed final journal write releases the lock",
          inherits(failure, "error") && conditionMessage(failure) == "simulated full disk" &&
            !dir.exists(file.path(pd3, PROJECT_LOCK)))
  })
  inside <- logical()
  run_project(cfg, function() inside[["ok"]] <<- lock_owned(structure(file.path(pd3, PROJECT_LOCK), token = lock_read(file.path(pd3, PROJECT_LOCK))$get("token"))))
  e <- tryCatch(run_project(cfg, function() stop("broke")), error = function(e) "error")
  cn <- tryCatch(run_project(cfg, function() signalCondition(structure(class = c("interrupt", "condition"), list(message = "", call = NULL)))), interrupt = function(e) "cancelled")
  check("the lock is held during the run and released after success, an error and a cancel", isTRUE(inside[["ok"]]) && e == "error" && cn == "cancelled" &&
        !dir.exists(file.path(pd3, PROJECT_LOCK)) && !length(grep(PROJECT_LOCK, list.files(pd3, all.files = TRUE), fixed = TRUE))) })

cat("runs: recovery after a process is killed, and failures while keeping or putting back the output\n")
local({ for (.f in c("cache", "manifest")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  APP_NAME <- "Ovid Core // TEST"; say <- function(...) invisible()
  base <- tempfile("recov"); dir.create(base); base <- normalizePath(base, winslash = "/"); raw <- file.path(base, "raw"); dir.create(raw)
  rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  child <- file.path(base, "child.R")                 # one run: changes A.csv, adds B.csv and a cache file, then finishes
  writeLines(c("a <- commandArgs(TRUE); suppressMessages(library(data.table)); APP_NAME <- 'Ovid Core // TEST'; say <- function(...) invisible()",
               "for (f in c('util', 'audit', 'cache', 'manifest')) source(file.path(a[1], paste0(f, '.R')))",
               "run_checkpoint <- function(name) if (identical(name, a[4])) {",
               "  writeLines(name, a[5])",
               "  tools::pskill(Sys.getpid(), if (is.na(tools::SIGKILL)) tools::SIGTERM else tools::SIGKILL)",
               "}",
               "if (identical(a[6], 'recover')) { output_recover(a[2], list(raw_dirs = a[3])); quit(save = 'no') }",
               "run_project(list(project_dir = a[2], raw_dirs = a[3]), function() { o <- file.path(a[2], 'output', 'stations'); dir.create(o, recursive = TRUE, showWarnings = FALSE); dir.create(file.path(a[2], 'cache'), showWarnings = FALSE)",
               "  writeLines('new A', file.path(o, 'A.csv')); writeLines('new B', file.path(o, 'B.csv')); writeLines('new', file.path(a[2], 'cache', 'run.rds'))",
               "  run_checkpoint('processing'); writeLines('new C', file.path(o, 'C.csv')) })"), child)
  mark <- file.path(base, "reached")                  # written by the child at the checkpoint, just before it is killed
  run_child <- function(pd, at = "", what = "run") { unlink(mark); lg <- file.path(base, "child_out.txt"); le <- file.path(base, "child_err.txt")
    st <- system2(rs, c("--vanilla", shQuote(child), shQuote(CORE_DIR), shQuote(pd), shQuote(raw), shQuote(if (nzchar(at)) at else "none"), shQuote(mark), what),
                  stdout = lg, stderr = le)
    ok <- !nzchar(at) || identical(tryCatch(readLines(mark, warn = FALSE)[1], error = function(e) ""), at)   # TRUE: the child reached the point (a launch error is not a crash)
    if (!ok || (!nzchar(at) && !identical(as.integer(st), 0L))) show_child_output(c(lg, le))                 # it never got there, or a full run failed: what it printed
    ok }
  inv <- function(pd) { d <- file.path(pd, "output"); f <- sort(list.files(d, recursive = TRUE, all.files = TRUE)); f <- f[!grepl("^logs/|^\\.run_", f)]
    setNames(unname(tools::md5sum(file.path(d, f))), f) }
  fresh <- function(name) { pd <- file.path(base, name); dir.create(file.path(pd, "output", "stations"), recursive = TRUE); dir.create(file.path(pd, "cache"))
    writeLines("old A", file.path(pd, "output", "stations", "A.csv")); writeLines("old D", file.path(pd, "output", "stations", "D.csv"))
    writeLines("old", file.path(pd, "cache", "old.rds")); Sys.setFileTime(file.path(pd, "cache", "old.rds"), Sys.time() - 3600); pd }
  leftovers <- function(pd) any(file.exists(file.path(pd, c(OUTPUT_KEPT, OUTPUT_STAGING, OUTPUT_FAILED, RUN_JOURNAL, PROJECT_LOCK))))
  done_inv <- { pd0 <- fresh("ref"); run_child(pd0); inv(pd0) }
  check("a run in its own process finishes and leaves no copy, journal or lock", identical(names(done_inv), c("stations/A.csv", "stations/B.csv", "stations/C.csv", "stations/D.csv")) && !leftovers(pd0))
  pd <- fresh("k1"); before <- inv(pd); reached <- run_child(pd, "backup_copy")
  mid <- reached && dir.exists(file.path(pd, OUTPUT_STAGING)) && identical(journal_read(pd)$phase, "backup")
  note <- output_recover(pd)
  check("killed while copying the output: the unverified copy is never used, the output is unchanged and nothing is left behind",
        mid && identical(inv(pd), before) && !leftovers(pd) && !nzchar(note))
  pd <- fresh("k2"); before <- inv(pd); reached <- run_child(pd, "processing")
  mid <- reached && identical(journal_read(pd)$phase, "verified") && readLines(file.path(pd, "output", "stations", "A.csv")) == "new A"
  note <- output_recover(pd)
  check("killed while processing after the copy was verified: the copy is put back (checksums as before), the run's cache dropped, the note says so",
        mid && identical(inv(pd), before) && !leftovers(pd) && grepl("put back", note) && !file.exists(file.path(pd, "cache", "run.rds")) && file.exists(file.path(pd, "cache", "old.rds")) &&
          length(list.files(file.path(pd, "output", "logs"), "\\.log$")) == 1)                          # the stopped run's log is kept
  run_child(pd)
  check("... and the next run then gives what a run with no interruption gives", identical(inv(pd), done_inv) && !leftovers(pd))
  pd <- fresh("k3"); reached <- run_child(pd, "committed")
  mid <- reached && identical(journal_read(pd)$phase, "committed") && dir.exists(file.path(pd, OUTPUT_KEPT))
  note <- output_recover(pd)
  check("killed after the run committed but before the copy was removed: the new output stands and the copy is removed",
        mid && identical(inv(pd), done_inv) && !leftovers(pd) && !nzchar(note))
  for (at in c("restore_1", "restore_2")) {            # the recovery itself killed right after each of its two renames
    pd <- fresh(at); before <- inv(pd); r1 <- run_child(pd, "processing"); r2 <- run_child(pd, at, "recover")
    state <- c(output = dir.exists(file.path(pd, "output")), kept = dir.exists(file.path(pd, OUTPUT_KEPT)), failed = dir.exists(file.path(pd, OUTPUT_FAILED)))
    note <- output_recover(pd, list(raw_dirs = raw)); again <- output_recover(pd, list(raw_dirs = raw))
    logs <- length(list.files(file.path(pd, "output", "logs"), "\\.log$"))
    check(paste0("recovery killed after ", if (at == "restore_1") "moving output/ aside" else "moving the copy into output/", " (", at, "): the next recovery finishes it; ",
                 "a second one has nothing to do; the output is as before, with the stopped run's log"),
          r1 && r2 && state[["failed"]] && (at == "restore_2" || !state[["output"]]) && grepl("put back", note) && !nzchar(again) &&
            identical(inv(pd), before) && logs == 1 && !leftovers(pd))
    run_child(pd)
    check(paste0("... (", at, ") and the next run gives what a run with no interruption gives"), identical(inv(pd), done_inv) && !leftovers(pd)) }
  pd <- fresh("mism"); r1 <- run_child(pd, "processing"); r2 <- run_child(pd, "restore_2", "recover")
  writeLines("old Q", file.path(pd, "output", "stations", "A.csv"))              # the published copy changed, same length
  note <- output_recover(pd, list(raw_dirs = raw)); again <- output_recover(pd, list(raw_dirs = raw))
  rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("a restore killed after its second rename, whose published copy then changed (same length): recovery reports the mismatch, keeps both, does not say put back",
        r1 && r2 && grepl("does not match its record", note) && !grepl("put back as the run before", note) && readLines(file.path(pd, "output", "stations", "A.csv")) == "old Q" &&
          length(rv) == 1 && readLines(file.path(pd, rv, "stations", "A.csv")) == "new A" && !nzchar(again))
  for (ph in c("", "unknown")) {                       # a journal naming this run but no phase, or one it does not know
    pd <- fresh(paste0("phase_", if (nzchar(ph)) ph else "none")); run_child(pd, "processing"); j <- readLines(file.path(pd, RUN_JOURNAL))
    writeLines(if (nzchar(ph)) sub("^phase: .*", paste0("phase: ", ph), j) else grep("^phase:", j, value = TRUE, invert = TRUE), file.path(pd, RUN_JOURNAL))
    n1 <- output_recover(pd, list(raw_dirs = raw)); n2 <- output_recover(pd, list(raw_dirs = raw))
    rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
    check(paste0("a journal with this run's id and ", if (nzchar(ph)) "an unknown phase" else "no phase", ": nothing is put back or removed; both copies survive two recoveries; the note says what to review"),
          grepl("journal", n1) && grepl("Compare them", n1) && readLines(file.path(pd, "output", "stations", "A.csv")) == "new A" &&
            length(rv) == 1 && readLines(file.path(pd, rv, "stations", "A.csv")) == "old A" && !nzchar(n2)) }
  pd <- fresh("logfail"); before <- inv(pd); run_child(pd, "processing"); lg0 <- list.files(file.path(pd, "output", "logs"), full.names = TRUE)
  real_copy <- log_copy; log_copy <- function(from, to) for (k in seq_along(to)) writeLines("cut", to[k])   # a partial copy
  n1 <- output_recover(pd, list(raw_dirs = raw)); lgf <- list.files(file.path(pd, OUTPUT_FAILED, "logs"), full.names = TRUE)
  check("the stopped run's log cannot be copied: the data is put back, the original log stays readable in .output_failed, and the note says clean-up is pending",
        grepl("log could not be copied", n1) && identical(inv(pd)[!grepl("^\\.ovid_kept", names(inv(pd)))], before) && length(lgf) == 1 && !identical(readLines(lgf), "cut"))
  m0 <- unname(tools::md5sum(lgf))
  log_copy <- real_copy; n2 <- output_recover(pd, list(raw_dirs = raw)); n3 <- output_recover(pd, list(raw_dirs = raw))
  check("... once copying works, the full log is in output/logs, .output_failed is gone only then, and a further recovery has nothing to do",
        grepl("put back", n2) && identical(unname(tools::md5sum(file.path(pd, "output", "logs", basename(lgf)))), m0) &&
          !dir.exists(file.path(pd, OUTPUT_FAILED)) && !nzchar(n3) && !leftovers(pd))
  pd <- fresh("logfail_change"); run_child(pd, "processing")                      # a failed log copy, then a same-size change to the restored data, then a retry
  real_copy <- log_copy; log_copy <- function(from, to) invisible()
  n1 <- output_recover(pd, list(raw_dirs = raw)); lgf <- list.files(file.path(pd, OUTPUT_FAILED, "logs"), full.names = TRUE); m0 <- unname(tools::md5sum(lgf))
  log_copy <- real_copy; writeLines("old Q", file.path(pd, "output", "stations", "A.csv"))
  n2 <- output_recover(pd, list(raw_dirs = raw)); n3 <- output_recover(pd, list(raw_dirs = raw))
  rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("log copy failed, then the restored data changed (same size) before the retry: the retry reports a mismatch, keeps both copies and the stopped run's log",
        grepl("log could not be copied", n1) && grepl("does not match its record", n2) && !grepl("put back as the run before", n2) && !nzchar(n3) &&
          readLines(file.path(pd, "output", "stations", "A.csv")) == "old Q" && length(rv) == 1 && readLines(file.path(pd, rv, "stations", "A.csv")) == "new A" &&
          identical(unname(tools::md5sum(file.path(pd, rv, "logs", basename(lgf)))), m0))
  bad_journals <- list(both_vc = function(j) c(j, "phase: committed"), both_cv = function(j) c(sub("^phase: .*", "phase: committed", j), "phase: verified"),
                       two_runs = function(j) c(j, "run: 20200101T000000_1_1"))
  for (nm in names(bad_journals)) {                    # repeated keys: in either order, or two run ids
    pd <- fresh(paste0("dup_", nm)); run_child(pd, "processing"); writeLines(bad_journals[[nm]](readLines(file.path(pd, RUN_JOURNAL))), file.path(pd, RUN_JOURNAL))
    n1 <- output_recover(pd, list(raw_dirs = raw)); n2 <- output_recover(pd, list(raw_dirs = raw))
    rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
    check(paste0("a journal with repeated keys (", nm, "): neither copy is put back or removed, both survive two recoveries, the note says why"),
          grepl("journal", n1) && readLines(file.path(pd, "output", "stations", "A.csv")) == "new A" && length(rv) == 1 &&
            readLines(file.path(pd, rv, "stations", "A.csv")) == "old A" && !nzchar(n2)) }
  pd <- fresh("other_run"); run_child(pd, "processing"); j <- readLines(file.path(pd, RUN_JOURNAL))
  writeLines(sub("^run: .*", "run: 20200101T000000_1_1", sub("^phase: .*", "phase: committed", j)), file.path(pd, RUN_JOURNAL))
  n1 <- output_recover(pd, list(raw_dirs = raw)); rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("a committed journal for another run than the copy's: the copy is not removed (kept for review) and the output stays",
        grepl("belongs to another run", n1) && length(rv) == 1 && readLines(file.path(pd, rv, "stations", "A.csv")) == "old A" &&
          readLines(file.path(pd, "output", "stations", "A.csv")) == "new A")
  pd <- fresh("logrename"); before <- inv(pd); run_child(pd, "processing")       # the log's temporary file written, its rename refused
  real_rename <- file.rename; file.rename <- function(from, to) if (endsWith(to, ".log") && endsWith(from, ".log.part")) FALSE else real_rename(from, to)
  n1 <- output_recover(pd, list(raw_dirs = raw)); part <- list.files(file.path(pd, "output", "logs"), "\\.part$"); lgf <- list.files(file.path(pd, OUTPUT_FAILED, "logs"), full.names = TRUE)
  m0 <- unname(tools::md5sum(lgf)); rm(file.rename)
  n2 <- output_recover(pd, list(raw_dirs = raw)); n3 <- output_recover(pd, list(raw_dirs = raw))
  check("a log rename refused after its temporary file was written: the retry publishes the whole log, removes the temporary file and finishes (no false mismatch)",
        grepl("log could not be copied", n1) && length(part) == 1 && grepl("put back", n2) && !grepl("does not match", n2) && !nzchar(n3) && identical(inv(pd), before) &&
          identical(unname(tools::md5sum(file.path(pd, "output", "logs", basename(lgf)))), m0) && !length(list.files(file.path(pd, "output", "logs"), "\\.part$")) && !leftovers(pd))
  pd <- fresh("priornote"); writeLines("An earlier rollback's note.", file.path(pd, "output", RUN_RESTORED)); before <- inv(pd); run_child(pd, "processing")
  real_copy <- log_copy; log_copy <- function(from, to) invisible()
  n1 <- output_recover(pd, list(raw_dirs = raw)); lgf <- list.files(file.path(pd, OUTPUT_FAILED, "logs"), full.names = TRUE); m0 <- unname(tools::md5sum(lgf))
  log_copy <- real_copy; n2 <- output_recover(pd, list(raw_dirs = raw)); n3 <- output_recover(pd, list(raw_dirs = raw))
  check("a copy holding an earlier rollback's note, then a failed log copy and a retry: data and the whole log survive and recovery finishes",
        grepl("log could not be copied", n1) && grepl("put back", n2) && !nzchar(n3) && identical(inv(pd), before) &&
          identical(unname(tools::md5sum(file.path(pd, "output", "logs", basename(lgf)))), m0) && !leftovers(pd))
  pd <- fresh("killretire"); before <- inv(pd); run_child(pd, "processing"); lgf <- list.files(file.path(pd, "output", "logs"), full.names = TRUE)
  m0 <- unname(tools::md5sum(lgf)); nm <- basename(lgf); reached <- run_child(pd, "restore_3", "recover")
  mid <- reached && !dir.exists(file.path(pd, OUTPUT_FAILED)) && file.exists(file.path(pd, RUN_JOURNAL))
  n1 <- output_recover(pd, list(raw_dirs = raw)); n2 <- output_recover(pd, list(raw_dirs = raw))
  check("recovery killed right after it removed .output_failed (checkpoint reached): the restart finishes; data and log hashes kept; journal and markers gone; then nothing to do",
        mid && grepl("put back", n1) && identical(inv(pd), before) && identical(unname(tools::md5sum(file.path(pd, "output", "logs", nm))), m0) &&
          !any(file.exists(file.path(pd, "output", KEPT_FILES))) && !leftovers(pd) && !nzchar(n2))
  raw2 <- file.path(base, "raw2"); dir.create(raw2, showWarnings = FALSE); rawlog <- file.path(raw2, "sentinel.log.part"); writeLines("raw", rawlog); r0 <- tools::md5sum(rawlog)
  bad_logs <- list(parent = "../../../raw2/sentinel.log", absolute = paste0(raw2, "/sentinel.log"), windows = "..\\..\\..\\raw2\\sentinel.log",
                   count = c("a.log", "b.log"), digest = "a.log")
  for (nm in names(bad_logs)) {                         # a journal whose log record is not one a restore writes
    pd <- fresh(paste0("badlog_", nm)); run_child(pd, "processing"); real_copy <- log_copy; log_copy <- function(from, to) invisible()
    output_recover(pd, list(raw_dirs = raw2)); log_copy <- real_copy
    j <- readLines(file.path(pd, RUN_JOURNAL)); v <- bad_logs[[nm]]
    md5 <- if (nm == "digest") "nothex" else paste(rep(unname(tools::md5sum(rawlog)), if (nm == "count") 1 else length(v)), collapse = "|")
    j <- sub("^logs: .*", paste0("logs: ", paste(v, collapse = "|")), sub("^logs_to: .*", paste0("logs_to: ", paste(v, collapse = "|")), sub("^logs_md5: .*", paste0("logs_md5: ", md5), j)))
    writeLines(j, file.path(pd, RUN_JOURNAL)); n <- output_recover(pd, list(raw_dirs = raw2))
    check(paste0("a journal log record that is not valid (", nm, "): reported, the raw sentinel keeps its bytes, output/ and .output_failed are kept"),
          grepl("not valid", n) && identical(tools::md5sum(rawlog), r0) && dir.exists(file.path(pd, OUTPUT_FAILED)) && file.exists(file.path(pd, "output", "stations", "A.csv"))) }
  pd <- fresh("nologs"); dir.create(file.path(pd, "output", "logs")); writeLines("staging-like", file.path(pd, "output", "logs", ".part")); writeLines("old log", file.path(pd, "output", "logs", "old.log"))
  before <- inv(pd); run_child(pd, "processing"); lg <- list.files(file.path(pd, "output", "logs"), "^2.*\\.log$", full.names = TRUE); unlink(lg)   # the stopped run left no log
  n <- output_recover(pd, list(raw_dirs = raw))
  check("a stopped run with no log: the restore finishes and a backed-up output/logs/.part keeps its bytes", grepl("put back", n) && identical(inv(pd), before))
  pd <- fresh("collide"); dir.create(file.path(pd, "output", "logs")); writeLines("the backed-up old.log", file.path(pd, "output", "logs", "old.log")); before <- inv(pd)
  run_child(pd, "processing"); lg <- list.files(file.path(pd, "output", "logs"), "^2.*\\.log$", full.names = TRUE); file.rename(lg, file.path(pd, "output", "logs", "old.log"))
  m1 <- unname(tools::md5sum(file.path(pd, "output", "logs", "old.log"))); n <- output_recover(pd, list(raw_dirs = raw))
  check("a stopped run's log with the name of a backed-up log: the backed-up one keeps its bytes and the stopped run's is kept beside it",
        grepl("put back", n) && identical(inv(pd), before) && readLines(file.path(pd, "output", "logs", "old.log")) == "the backed-up old.log" &&
          identical(unname(tools::md5sum(file.path(pd, "output", "logs", "old_stopped_run.log"))), m1))
  for (case in c("clean", "changed")) {                 # a copy whose record was made by the earlier version (it listed the status note)
    pd <- fresh(paste0("oldrec_", case)); writeLines("a note", file.path(pd, "output", RUN_RESTORED)); before <- inv(pd); run_child(pd, "processing")
    rf <- file.path(pd, OUTPUT_KEPT, ".ovid_kept_files"); rec <- fread(rf, colClasses = "character", sep = "\t")
    rec <- rbind(rec, data.table(file = RUN_RESTORED, size = "7", hash = digest::digest(file = file.path(pd, OUTPUT_KEPT, RUN_RESTORED), algo = "xxhash64")))[order(file)]
    fwrite(rec, rf, sep = "\t"); if (case == "changed") writeLines("old Z", file.path(pd, OUTPUT_KEPT, "stations", "A.csv"))
    n <- output_recover(pd, list(raw_dirs = raw)); n2 <- output_recover(pd, list(raw_dirs = raw))
    check(paste0("a copy recorded by the earlier version with a status note (", case, "): ", if (case == "clean") "put back, then nothing to do" else "the changed data file is still found"),
          if (case == "clean") grepl("put back", n) && identical(inv(pd), before) && !nzchar(n2) else grepl("does not match its record", n)) }
  pd <- fresh("logs_prev"); dir.create(file.path(pd, "output", "logs")); writeLines("the last finished run's log", file.path(pd, "output", "logs", "prev.log"))
  writeLines("backed-up OLD", file.path(pd, "output", "logs", "old.log")); before <- inv(pd); run_child(pd, "processing")
  new_log <- setdiff(list.files(file.path(pd, "output", "logs"), "\\.log$"), c("prev.log", "old.log")); m_new <- unname(tools::md5sum(file.path(pd, "output", "logs", new_log)))
  writeLines("the stopped run's Old", file.path(pd, "output", "logs", "OLD.log.tmp")); file.rename(file.path(pd, "output", "logs", "OLD.log.tmp"), file.path(pd, "output", "logs", "Old2.log"))
  n <- output_recover(pd, list(raw_dirs = raw)); lgs <- list.files(file.path(pd, "output", "logs"))
  check("logs at restore: an unchanged log from the last finished run is not copied again; the stopped run's own log is published under its name; nothing backed up is replaced",
        grepl("put back", n) && identical(inv(pd), before) && !any(grepl("prev_stopped_run", lgs)) && new_log %in% lgs &&
          identical(unname(tools::md5sum(file.path(pd, "output", "logs", new_log))), m_new) && readLines(file.path(pd, "output", "logs", "old.log")) == "backed-up OLD" && "Old2.log" %in% lgs)
  check("log names are reserved ignoring letter case: OLD.log next to a backed-up old.log gets a name of its own",
        identical(log_targets(c("OLD.log", "x.log", "x.log"), c("logs/old.log", "logs/x.log.part")), c("OLD_stopped_run.log", "x_stopped_run.log", "x_stopped_run_2.log")))
  pd <- fresh("rmfail"); before <- inv(pd); run_child(pd, "processing"); real_rm <- remove_within; k <- 0L
  remove_within <- function(paths, root, ...) { if (any(basename(paths) == OUTPUT_FAILED) && (k <<- k + 1L) == 1L) stop("held open"); real_rm(paths, root, ...) }
  n1 <- output_recover(pd, list(raw_dirs = raw)); mid <- dir.exists(file.path(pd, OUTPUT_FAILED)) && file.exists(file.path(pd, RUN_JOURNAL))
  e <- tryCatch({ run_project(list(project_dir = pd, raw_dirs = raw), function() NULL); "ran" }, error = function(e) conditionMessage(e))
  remove_within <- real_rm; n3 <- output_recover(pd, list(raw_dirs = raw))
  check("removing .output_failed fails once: the note says the output is back and where the stopped run's output is kept; the journal stays; the next start finishes it",
        grepl("could not be removed", n1) && grepl(OUTPUT_FAILED, n1, fixed = TRUE) && mid && e == "ran" && identical(inv(pd)[names(inv(pd)) != "stations/C.csv"], before[names(before) != "stations/C.csv"]) &&
          !leftovers(pd) && !nzchar(n3))
  pd <- file.path(base, "first_kill"); dir.create(pd); reached <- run_child(pd, "processing")
  n <- output_recover(pd, list(raw_dirs = raw)); lg1 <- list.files(file.path(pd, "output", "logs"), "\\.log$")
  partial <- file.exists(file.path(pd, "output", "stations", "A.csv")) && nzchar(run_incomplete(pd))
  run_child(pd)
  check("a first run killed after writing (no earlier output): nothing to put back, the partial output is marked incomplete with its log; the next run finishes",
        reached && partial && length(lg1) == 1 && identical(inv(pd), done_inv[names(done_inv) %in% names(inv(pd))]) && !nzchar(run_incomplete(pd)) && !leftovers(pd))
  pd <- fresh("result"); run_child(pd, "processing"); pend <- run_result(pd)$status
  output_recover(pd, list(raw_dirs = raw)); tryCatch(run_project(list(project_dir = pd, raw_dirs = raw), function() stop("bad file")), error = function(e) NULL); rf <- run_result(pd)
  options(ovid.cancelled = TRUE); tryCatch(run_project(list(project_dir = pd, raw_dirs = raw), function() { options(ovid.cancelled = TRUE); stop("cancelled") }), error = function(e) NULL)
  rc <- run_result(pd); options(ovid.cancelled = NULL)
  p1 <- file.path(base, "result_first"); dir.create(p1); tryCatch(run_project(list(project_dir = p1, raw_dirs = raw), function() { dir.create(file.path(p1, "output", "x"), recursive = TRUE); stop("broke") }), error = function(e) NULL)
  r1 <- run_result(p1); run_child(pd); rok <- run_result(pd)
  check("each run leaves its result with the project: pending recovery, failed (with why and the log), cancelled, an incomplete first run, finished",
        pend == "pending recovery" && rf$status == "failed" && grepl("bad file", rf$note) && file.exists(rf$log) && rc$status == "cancelled" && grepl("put back", rc$note) &&
          r1$status == "failed" && grepl("first run", r1$note) && rok$status == "finished")
  pd <- fresh("leftover"); before <- inv(pd); run_child(pd, "processing"); dir.create(file.path(pd, OUTPUT_FAILED)); writeLines("other", file.path(pd, OUTPUT_FAILED, "x.csv"))
  note <- output_recover(pd, list(raw_dirs = raw)); rv <- grep("output_failed", list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("an unrelated .output_failed left from before is kept for review (never removed) and the output is put back",
        grepl("put back", note) && identical(inv(pd), before) && length(rv) == 1 && startsWith(rv, OUTPUT_REVIEW) && file.exists(file.path(pd, rv, "x.csv")))
  pd <- fresh("corrupt"); run_child(pd, "processing"); kf <- file.path(pd, OUTPUT_KEPT, "stations", "A.csv")
  writeLines("old Z", kf); partial <- inv(pd)                                    # the same size as "old A": only the content hash differs
  note <- output_recover(pd, list(raw_dirs = raw)); rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("a copy changed after it was made (same size, other bytes) is not put back: it is kept for review and the note says so",
        grepl("does not match its record", note) && identical(inv(pd), partial) && length(rv) == 1 && readLines(file.path(pd, rv, "stations", "A.csv")) == "old Z")
  pd <- fresh("extlink"); ext <- file.path(base, "ext_file.csv"); writeLines("ext 1", ext); file.symlink(ext, file.path(pd, "output", "stations", "E.csv")); before <- inv(pd)
  r <- tryCatch({ run_project(list(project_dir = pd, raw_dirs = raw), function() writeLines("ext 2", file.path(pd, "output", "stations", "E.csv"))); "ran" }, error = function(e) conditionMessage(e))
  check("output/ holding a link to a file elsewhere: the run does not start (a copy could not undo a same-size edit through it); the file is unchanged",
        grepl("holds links to files elsewhere", r) && grepl("stations/E.csv", r) && readLines(ext) == "ext 1" && !leftovers(pd))
  pd <- fresh("k4"); before <- inv(pd); run_child(pd, "processing")
  real_rename <- file.rename; n <- 0L
  file.rename <- function(from, to) { if (basename(to) == OUTPUT_FAILED) { n <<- n + 1L; return(FALSE) }; real_rename(from, to) }
  note <- output_recover(pd); kept_ok <- dir.exists(file.path(pd, OUTPUT_KEPT)) && identical(journal_read(pd)$phase, "restoring") && grepl("held open", note)
  rm(file.rename); note2 <- output_recover(pd)
  check("putting back fails (a file held open): both copies stay and say so; the next try puts it back",
        n == 1 && grepl("could not be put back yet", note) && kept_ok && grepl("put back", note2) && identical(inv(pd), before) && !leftovers(pd))
  pd <- fresh("legacy"); dir.create(file.path(pd, OUTPUT_KEPT)); file.copy(file.path(pd, "output", "stations"), file.path(pd, OUTPUT_KEPT), recursive = TRUE)
  writeLines("1700000000", file.path(pd, OUTPUT_KEPT, ".ovid_kept")); writeLines("half", file.path(pd, "output", "stations", "A.csv")); before <- inv(pd)
  note <- output_recover(pd); rv <- grep(OUTPUT_REVIEW, list.files(pd, all.files = TRUE), fixed = TRUE, value = TRUE)
  check("a copy left by an older version (no journal) is not put back: both are kept and the note says what to review",
        identical(inv(pd), before) && length(rv) == 1 && file.exists(file.path(pd, rv, "stations", "A.csv")) && grepl("Compare them", note) && !leftovers(pd))
  pd <- fresh("startup"); dir.create(file.path(pd, OUTPUT_KEPT)); writeLines("1700000000", file.path(pd, OUTPUT_KEPT, ".ovid_kept"))
  arch <- file.path(base, "archive"); dir.create(arch); writeLines("sentinel", file.path(arch, ".run_restored")); writeLines("x", file.path(arch, "keep.csv"))
  h <- function() tools::md5sum(sort(list.files(arch, all.files = TRUE, full.names = TRUE)))
  unlink(file.path(pd, "output"), recursive = TRUE); file.symlink(arch, file.path(pd, "output")); h0 <- h()
  app_protect_dirs <- function(cfg) arch                                          # an app's own protected folders (RS saved sources)
  note <- output_recover(pd, list(raw_dirs = raw))
  check("recovery when the app starts checks the project against the app's protected folders first: output/ linked into one is refused, nothing changed",
        grepl("was not put back", note) && grepl("raw folder", note) && identical(h(), h0) && dir.exists(file.path(pd, OUTPUT_KEPT)))
  rm(app_protect_dirs); note <- output_recover(pd, list(raw_dirs = arch))
  check("... the same through the raw folders the app passes (recovery after a failed background job)", grepl("was not put back", note) && identical(h(), h0))
  rtree <- function(d) { f <- sort(list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE, full.names = TRUE)); c(f, unname(tools::md5sum(f[!dir.exists(f)]))) }
  raw2 <- file.path(base, "raw2"); dir.create(raw2, showWarnings = FALSE); writeLines("keep", file.path(raw2, "a.csv"))
  inner <- file.path(raw2, "proj"); dir.create(file.path(inner, "output", "stations"), recursive = TRUE); writeLines("old A", file.path(inner, "output", "stations", "A.csv"))
  file.copy(file.path(inner, "output"), file.path(base, "tmpcopy"), recursive = TRUE); dir.create(file.path(inner, OUTPUT_KEPT))
  writeLines("1700000000", file.path(inner, OUTPUT_KEPT, ".ovid_kept")); t0 <- rtree(raw2)
  note <- output_recover(inner, list(raw_dirs = raw2))
  check("start-up recovery of a project inside a raw folder refuses before writing anything there (no lock, no marker); the copies stay",
        grepl("was not put back", note) && identical(rtree(raw2), t0))
  pd <- fresh("danglingmark"); run_child(pd, "processing"); unlink(file.path(pd, PROJECT_MARK)); file.symlink(file.path(raw2, "nothere.txt"), file.path(pd, PROJECT_MARK))
  t0 <- rtree(raw2); k0 <- rtree(file.path(pd, OUTPUT_KEPT))
  note <- output_recover(pd, list(raw_dirs = raw2))
  if (!grepl("was not put back", note) || file.exists(file.path(raw2, "nothere.txt")))
    cat("    recovery said:", note, "\n    marker is a link:", is_link(file.path(pd, PROJECT_MARK)), " links found:", names(path_links(pd)), "\n    raw folder holds:", list.files(raw2, all.files = TRUE, no.. = TRUE), "\n")
  check("start-up recovery with .ovid_project linked to a missing file in a raw folder refuses; nothing is made in the raw folder; the copies stay",
        grepl("was not put back", note) && identical(rtree(raw2), t0) && !file.exists(file.path(raw2, "nothere.txt")) && identical(rtree(file.path(pd, OUTPUT_KEPT)), k0))
  rawcsv <- file.path(raw2, "a.csv"); extf <- file.path(base, "ext_hard.csv"); file.link(rawcsv, extf); h0 <- tools::md5sum(rawcsv)
  pd <- fresh("parthl"); file.symlink(extf, file.path(pd, paste0(RUN_JOURNAL, ".part")))
  r <- tryCatch({ run_project(list(project_dir = pd, raw_dirs = raw2), function() NULL); "ran" }, error = function(e) conditionMessage(e))
  check("a project file linked to an outside file that is a hard link of a raw CSV (.ovid_run.part): the run stops before the raw CSV changes",
        grepl("shares its data", r) && identical(tools::md5sum(rawcsv), h0) && readLines(rawcsv) == "keep")
  try_run <- function(pd) tryCatch({ run_project(list(project_dir = pd, raw_dirs = raw), function() writeLines("changed", file.path(pd, "output", "stations", "A.csv"))); "ran" },
                                   error = function(e) conditionMessage(e))
  pd <- fresh("toobig"); before <- inv(pd)
  r <- local({ OUTPUT_COPY_MAX <- 0; disk_clones <- function(path) FALSE; environment(output_keep) <- environment(); environment(run_project) <- environment(); environment(try_run) <- environment(); try_run(pd) })
  check("output over the full-copy limit on a drive that cannot clone: the run does not start; the message gives the size, the limit and a move to a cloning drive (not free space)",
        grepl("did not start", r) && grepl("the output is 0 MB", r) && grepl("limit for a full copy is 0 MB, whatever the free space", r) && grepl("APFS", r) &&
          !grepl("Free space", r) && identical(inv(pd), before) && !leftovers(pd))
  pd <- fresh("lowspace"); before <- inv(pd)
  r <- local({ disk_clones <- function(path) FALSE; disk_free <- function(path) 6e8; dir_bytes <- function(d) 1.5e8   # 150 MB: under the limit
    environment(output_keep) <- environment(); environment(disk_check) <- environment(); environment(run_project) <- environment(); environment(try_run) <- environment(); try_run(pd) })
  check("too little free space for a full copy (under the size limit): the run does not start; the message gives what is needed and free, and says to free space",
        grepl("(150 MB) needs 800 MB free", r, fixed = TRUE) && grepl("600 MB is free", r) && grepl("Free space on the drive", r) && !grepl("limit for a full copy", r) && identical(inv(pd), before) && !leftovers(pd))
  pd <- fresh("copyfail"); before <- inv(pd)
  r <- local({ system2 <- function(cmd, ...) if (identical(cmd, "cp")) 1L else base::system2(cmd, ...); file.copy <- function(...) FALSE
    environment(output_keep) <- environment(); environment(run_project) <- environment(); environment(try_run) <- environment(); try_run(pd) })
  check("the copy fails (a locked or full destination): the run does not start and the output is unchanged",
        grepl("could not be copied", r) && identical(inv(pd), before) && !leftovers(pd))
  pd <- file.path(base, "first"); dir.create(pd)
  e <- tryCatch(run_project(list(project_dir = pd, raw_dirs = raw), function() { dir.create(file.path(pd, "output", "stations"), recursive = TRUE)
    writeLines("half", file.path(pd, "output", "stations", "A.csv")); stop("broke") }), error = function(e) "failed")
  check("a first run that fails leaves its partial output marked incomplete, and no copy or journal", e == "failed" && nzchar(run_incomplete(pd)) && !leftovers(pd))
  check("... and the next run starts and finishes", try_run(pd) == "ran" && !nzchar(run_incomplete(pd)))
  pd <- fresh("cfg"); dir.create(file.path(pd, "config")); writeLines("a,b", file.path(pd, "config", "precip_gauges.csv"))
  tryCatch(run_project(list(project_dir = pd, raw_dirs = raw), function() { writeLines(c("a,b", "1,2"), file.path(pd, "config", "precip_gauges.csv")); stop("broke") }), error = function(e) NULL)
  check("set-up tables a stopped run changed are named in the note (kept, not put back)", grepl("precip_gauges.csv", run_restored(pd)) && length(readLines(file.path(pd, "config", "precip_gauges.csv"))) == 2) })

cat("runs: raw folders are never written, through links or otherwise\n")
local({ for (.f in c("cache", "manifest")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  APP_NAME <- "Ovid Core // TEST"; say <- function(...) invisible()
  base <- tempfile("rawb"); dir.create(file.path(base, "raw", "logger"), recursive = TRUE); base <- normalizePath(base); raw <- file.path(base, "raw")
  for (i in 1:3) writeLines(paste("record", i), file.path(raw, "logger", paste0("f", i, ".dat")))
  inv <- function() { f <- sort(list.files(raw, recursive = TRUE, all.files = TRUE, full.names = TRUE)); setNames(unname(tools::md5sum(f)), f) }
  before <- inv(); k <- 0L
  proj <- function(prep) { k <<- k + 1L; pd <- file.path(base, paste0("p", k)); dir.create(pd); prep(pd); pd }
  blocked <- function(pd, extra = NULL) {             # a run that would empty output/, cache/ and config/: stopped before it starts
    e <- tryCatch(run_project(list(project_dir = pd, raw_dirs = raw), function() { for (d in c("output", "cache", "config", extra)) unlink(list.files(file.path(pd, d), full.names = TRUE, recursive = TRUE))
      writeLines("x", file.path(pd, "output", "stations", "new.csv")) }), error = function(e) e)
    inherits(e, "ovid_project_check") && identical(inv(), before) && grepl("raw folder|cannot be found", conditionMessage(e)) }
  sym <- function(to, at) { dir.create(dirname(at), recursive = TRUE, showWarnings = FALSE); file.symlink(to, at) }
  if (.Platform$OS.type != "windows") {
    check("project/output linked to the raw folder: the run does not start and the raw files are byte for byte the same",
          blocked(proj(function(p) sym(raw, file.path(p, "output")))))
    check("... nor with output/stations linked into the raw folder (nested link)", blocked(proj(function(p) sym(file.path(raw, "logger"), file.path(p, "output", "stations")))))
    check("... nor with cache/, config/ or the kept copy (.output_before_run) linked into it",
          blocked(proj(function(p) { dir.create(file.path(p, "output", "stations"), recursive = TRUE); sym(raw, file.path(p, "cache")) })) &&
          blocked(proj(function(p) { dir.create(file.path(p, "output", "stations"), recursive = TRUE); sym(file.path(raw, "logger"), file.path(p, "config")) })) &&
          blocked(proj(function(p) { dir.create(file.path(p, "output", "stations"), recursive = TRUE); sym(raw, file.path(p, OUTPUT_KEPT)) })))
    check("... nor through a chain of links, a link around the raw folder, or a link inside a linked folder elsewhere",
          blocked(proj(function(p) { sym(raw, file.path(base, paste0("hop", k))); sym(file.path(base, paste0("hop", k)), file.path(p, "output", "stations")) })) &&
          blocked(proj(function(p) sym(base, file.path(p, "output", "stations")))) &&
          blocked(proj(function(p) { ext <- file.path(base, paste0("ext", k)); sym(raw, file.path(ext, "deep")); sym(ext, file.path(p, "output", "stations")) })))
    e <- NULL; pd <- proj(function(p) sym(file.path(base, "gone_drive", "out"), file.path(p, "output", "stations")))
    check("... nor with a link that cannot be resolved (fails closed, naming the link and its target)", blocked(pd) &&
          grepl("output/stations is a link whose target cannot be found", conditionMessage(tryCatch(project_check(list(project_dir = pd, raw_dirs = raw)), error = function(e) e))))
    pd <- proj(function(p) sym(file.path(raw, "logger"), file.path(p, "output", "stations")))
    m <- conditionMessage(tryCatch(project_check(list(project_dir = pd, raw_dirs = raw)), error = function(e) e))
    check("the message names the link, where it resolves and the raw folder", grepl("output/stations is a link to", m) && grepl("inside the raw folder", m))
    real <- proj(function(p) sym(file.path(raw, "logger"), file.path(p, "output", "stations"))); lnk <- file.path(base, paste0("projlink", k)); file.symlink(real, lnk)
    check("a project folder set through a link is scanned at its real place: a nested output/stations link into raw stops the run", blocked(lnk))
    chain <- proj(function(p) { prev <- p; for (i in 1:9) { nx <- file.path(base, paste0("deep", k, "_", i)); dir.create(nx); file.symlink(nx, file.path(prev, "next")); prev <- nx } })
    m <- conditionMessage(tryCatch(project_check(list(project_dir = chain, raw_dirs = raw)), error = function(e) e))
    check("links leading to linked folders deeper than the limit stop the run, naming where", grepl("more than 8 deep", m) && grepl("deep", m) && identical(inv(), before))
    pd <- proj(function(p) { sym(raw, file.path(base, "rawlink")); NULL })
    m <- conditionMessage(tryCatch(project_check(list(project_dir = file.path(base, "rawlink", "proj"), raw_dirs = raw)), error = function(e) e))
    check("a project folder reached through a link into the raw folder is refused, with the path as set and where it resolves", grepl("rawlink/proj (resolves to", m, fixed = TRUE))
    od <- proj(function(p) { dir.create(file.path(p, "output", "stations"), recursive = TRUE); sym(file.path(raw, "logger"), file.path(p, "output", "plots")) })
    old <- options(ovid.raw_dirs = raw); on.exit(options(old), add = TRUE)
    e1 <- tryCatch(outputs_prune(file.path(od, "output"), "plots", character()), error = function(e) e)
    e3 <- tryCatch(cache_prune(file.path(od, "output", "plots"), character()), error = function(e) e)   # outside a run: refused too
    e2 <- tryCatch(remove_within(file.path(od, "output", "plots/"), od, recursive = TRUE), error = function(e) e)
    check("removals are checked where they happen: pruning, a trailing / and cache pruning through a link stop and leave the raw files",
          inherits(e1, "ovid_project_check") && inherits(e3, "ovid_project_check") && identical(inv(), before) &&
          (inherits(e2, "ovid_project_check") || (!file.exists(file.path(od, "output", "plots")) && identical(inv(), before))))
    options(old)
  }
  if (.Platform$OS.type == "windows") {
    check("a Windows junction from output/stations into the raw folder: the run does not start",
          blocked(proj(function(p) { dir.create(file.path(p, "output"), recursive = TRUE); Sys.junction(file.path(raw, "logger"), file.path(p, "output", "stations")) })))
  }
  pd <- proj(function(p) { dir.create(file.path(p, "output", "stations"), recursive = TRUE)
    for (n in c("A", "B", "old")) writeLines(n, file.path(p, "output", "stations", paste0(n, ".csv")))
    if (.Platform$OS.type != "windows") sym(file.path(base, "elsewhere"), file.path(p, "reports")) })
  dir.create(file.path(base, "elsewhere"), showWarnings = FALSE)
  run_project(list(project_dir = pd, raw_dirs = raw), function() { dir.create(file.path(pd, "output", "plots")); dir.create(file.path(pd, "cache", "read"), recursive = TRUE)
    outputs_prune(file.path(pd, "output"), "stations", c("stations/A.csv", "stations/B.csv")) })
  check("a normal project still creates its folders and prunes outputs that are no longer made; a link elsewhere is allowed",
        dir.exists(file.path(pd, "output", "plots")) && dir.exists(file.path(pd, "cache", "read")) &&
          identical(sort(list.files(file.path(pd, "output", "stations"))), c("A.csv", "B.csv")) && identical(inv(), before)) })

cat("automatic corrections: the list\n")
local({ source(file.path(CORE_DIR, "corrections.R"), local = TRUE)
  pd <- tempfile("corr"); dir.create(file.path(pd, "config"), recursive = TRUE); fwrite(data.table(pattern = c("a", "b")), file.path(pd, "config", "qc_rules.csv"))
  L <- list(list(id = "stray", does = "removes", setting = "drop_stray", panel = TRUE, what = "x"), list(id = "codes", does = "removes", setting = "", what = "x"),
            list(id = "alt", does = "changes", setting = "alt", on = function(cfg) identical(cfg$alt, "undo"), what = "x"),
            list(id = "qc", does = "removes", table = "qc_rules.csv", what = "x"), list(id = "man", does = "removes", table = "manual_removals.csv", what = "x"))
  cfg <- list(project_dir = pd, drop_stray = TRUE, alt = "keep"); t <- corrections_table(cfg, L)
  check("each correction's state: on, always, off by a setting that is not TRUE/FALSE, and by its table with its rows",
        identical(t$state, c("on", "always", "off", "by table, 2 rows", "by table, none")))
  check("a switch on the list reaches the run's settings; a setting not saved keeps its default",
        isFALSE(corrections_cfg(cfg, list(drop_stray = FALSE), L)$drop_stray) && isTRUE(corrections_cfg(cfg, list(), L)$drop_stray))
  L2 <- list(list(id = "clock", does = "removes", setting = "drop_clock", panel = TRUE, what = "x"),
             list(id = "pick", does = "changes", setting = "prefer", panel = TRUE, choices = c("Newest" = "newest", "Oldest" = "oldest"), what = "x"))
  check("a switch the settings do not have is on; a setting with choices shows the one chosen and reaches the run as it is",
        identical(corrections_table(list(), L2)$state, c("on", "Newest")) && corrections_cfg(list(), list(prefer = "oldest"), L2)$prefer == "oldest" &&
        identical(corrections_table(list(prefer = "oldest"), L2)$state[2], "Oldest"))
  l <- corrections_log(cfg, L)
  check("the run log lists them by state", any(grepl("on: stray", l)) && any(grepl("always: codes", l)) && any(grepl("off: alt", l)) && any(grepl("qc \\(2 rows\\)", l))) })

cat("projects: new, settings kept per project, delete to the Trash\n")
local({ for (.f in c("cache", "manifest", "projects")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  APP_NAME <- "Ovid Core // TEST"; options(ovid.trash_dir = file.path(tempdir(), "trash")); on.exit(options(ovid.trash_dir = NULL))
  root <- tempfile("projs"); main <- file.path(root, "main"); dir.create(file.path(main, "config"), recursive = TRUE); dir.create(file.path(main, "output", "audit"), recursive = TRUE)
  writeLines("app: TEST", file.path(main, PROJECT_MARK)); fwrite(data.table(station = "A"), file.path(main, "config", "stations.csv")); writeLines("x", file.path(main, "output", "audit", "a.csv"))
  q <- project_new(file.path(root, "new"), "Field season", copy_from = main, settings = list(raw_dirs = "/data/raw", min_year = 2001, project_dir = main))
  s <- project_settings_read(q)
  check("a new project has its name, the set-up tables it was given, no raw folders and the other settings",
        project_name(q) == "Field season" && file.exists(file.path(q, "config", "stations.csv")) && !length(s$raw_dirs) && s$min_year == 2001 && path_norm(s$project_dir) == path_norm(q))
  check("a folder holding other things, or another app's project, is not made a project",
        { dir.create(o <- file.path(root, "other")); writeLines("x", file.path(o, "notes.txt")); inherits(tryCatch(project_new(o), error = function(e) e), "ovid_project_check") } &&
        { writeLines("app: GT", file.path(root, "other", PROJECT_MARK)); unlink(file.path(o, "notes.txt")); inherits(tryCatch(project_new(o), error = function(e) e), "ovid_project_check") })
  check("the projects used, the open one first, each once", identical(projects_known(list(project_dir = main, projects = c(q, main, q))), c(main, q)))
  pl <- project_delete_plan(main, "outputs")
  check("deleting outputs takes output and cache only", identical(basename(pl$items), "output") && pl$why == "")
  writeLines("mine", file.path(main, "thesis.docx"))
  check("a project folder holding things Ovid did not make is not deleted whole", nzchar(project_delete_plan(main, "project")$why))
  project_delete(main, "outputs")
  check("outputs go to the Trash; the set-up stays", !dir.exists(file.path(main, "output")) && file.exists(file.path(main, "config", "stations.csv")) &&
        length(list.files(getOption("ovid.trash_dir"))) == 1)
  project_delete(q, "project"); check("a whole project goes to the Trash", !dir.exists(q))
  dir.create(file.path(main, ".ovid_lock")); writeLines(c(paste0("pid: ", Sys.getpid()), paste0("host: ", Sys.info()[["nodename"]])), file.path(main, ".ovid_lock", "run.txt"))
  check("nothing is deleted while a run holds the project", grepl("run is going", project_delete_plan(main, "outputs")$why))
  unlink(file.path(main, ".ovid_lock"), recursive = TRUE)
  arch <- file.path(root, "archive"); dir.create(arch); writeLines("raw", file.path(arch, "logger.dat")); inv <- function() { f <- sort(list.files(arch, recursive = TRUE, full.names = TRUE)); c(f, tools::md5sum(f)) }
  a0 <- inv(); trash_n <- function() length(list.files(getOption("ovid.trash_dir")))
  for (lnk in c("output", "cache")) { pr <- file.path(root, paste0("del_", lnk)); dir.create(file.path(pr, "config"), recursive = TRUE); writeLines("app: TEST", file.path(pr, PROJECT_MARK))
    file.symlink(arch, file.path(pr, lnk)); n0 <- trash_n(); pl <- project_delete_plan(pr, "outputs")
    e <- tryCatch(project_delete(pr, "outputs", expect = pl$sig), error = function(e) e)
    check(paste0("Delete outputs with ", lnk, "/ linked to a raw archive: the plan says it is a link and nothing is deleted; the archive keeps its files and bytes"),
          grepl("is a link", pl$why) && inherits(e, "ovid_project_check") && identical(inv(), a0) && trash_n() == n0 && file.exists(file.path(arch, "logger.dat"))) }
  pr <- file.path(root, "del_changed"); dir.create(file.path(pr, "output"), recursive = TRUE); writeLines("app: TEST", file.path(pr, PROJECT_MARK)); writeLines("x", file.path(pr, "output", "a.csv"))
  pl <- project_delete_plan(pr, "outputs"); ok_before <- !nzchar(pl$why)
  file.rename(file.path(pr, "output"), file.path(pr, "output_old")); file.symlink(arch, file.path(pr, "output")); n0 <- trash_n()   # changed after the dialog opened
  e <- tryCatch(project_delete(pr, "outputs", expect = pl$sig), error = function(e) e)
  check("a link put in place after the dialog opened: the deletion under the lock sees it and deletes nothing", ok_before && inherits(e, "ovid_project_check") && identical(inv(), a0) && trash_n() == n0)
  link_unlink(file.path(pr, "output")); file.rename(file.path(pr, "output_old"), file.path(pr, "output")); pl <- project_delete_plan(pr, "outputs")
  pr2 <- file.path(root, "del_swap"); dir.create(file.path(pr2, "output"), recursive = TRUE); writeLines("app: TEST", file.path(pr2, PROJECT_MARK)); pl2 <- project_delete_plan(pr2, "outputs")
  unlink(file.path(pr2, "output"), recursive = TRUE); dir.create(file.path(pr2, "output")); e2 <- tryCatch(project_delete(pr2, "outputs", expect = pl2$sig), error = function(e) e)
  project_delete(pr, "outputs", expect = pl$sig)
  ps <- file.path(root, "set_linked"); dir.create(ps); writeLines("app: TEST", file.path(ps, PROJECT_MARK)); ra <- file.path(root, "set_raw"); dir.create(ra); writeLines("raw", file.path(ra, "x.csv"))
  file.symlink(ra, file.path(ps, "config")); r0 <- c(sort(list.files(ra, all.files = TRUE, no.. = TRUE)), tools::md5sum(file.path(ra, "x.csv")))
  e <- tryCatch(project_settings_save(ps, list(raw_dirs = ra, min_year = 2001)), error = function(e) e)
  check("project settings with config/ linked into a raw folder: refused, nothing written there (no temporary file either)",
        inherits(e, "ovid_project_check") && identical(c(sort(list.files(ra, all.files = TRUE, no.. = TRUE)), tools::md5sum(file.path(ra, "x.csv"))), r0))
  ok <- project_settings_save(main, modifyList(project_settings_read(main), list(min_year = 1999))); check("... and saved in a safe project", isTRUE(ok) && project_settings_read(main)$min_year == 1999)
  tz <- file.path(root, "ts_proj"); dir.create(file.path(tz, "output", "audit"), recursive = TRUE); dir.create(file.path(tz, "config")); writeLines("app: TEST", file.path(tz, PROJECT_MARK))
  rw <- file.path(root, "ts_raw"); dir.create(rw); writeLines("secret raw record", file.path(rw, "station.csv")); file.symlink(file.path(rw, "station.csv"), file.path(tz, "output", "audit", "problems.csv"))
  writeLines("a,b", file.path(tz, "output", "audit", "run_manifest.csv")); r0 <- tools::md5sum(file.path(rw, "station.csv"))
  zf <- file.path(root, "ts.zip"); ref <- troubleshooting_zip(tz, zf); ux <- file.path(root, "ts_unzip"); utils::unzip(zf, exdir = ux)
  zt <- paste(unlist(lapply(list.files(ux, recursive = TRUE, full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")
  check("a troubleshooting zip leaves out an audit file linked to a raw file (named under Left out); the rest is in; the raw file is unchanged",
        !grepl("secret raw record", zt, fixed = TRUE) && grepl("problems.csv (it leads outside the project folder", zt, fixed = TRUE) &&
          file.exists(file.path(ux, ref, "audit", "run_manifest.csv")) && identical(tools::md5sum(file.path(rw, "station.csv")), r0))
  ti <- troubleshooting_inventory(tz)
  check("the troubleshooting inventory lists the files the zip holds and what it leaves out", "audit/run_manifest.csv" %in% ti$files$file && !"audit/problems.csv" %in% ti$files$file &&
        any(grepl("problems.csv", ti$left_out)))
  check("a folder replaced after the dialog opened is not deleted; an unchanged plan is", inherits(e2, "ovid_project_check") && grepl("changed after", conditionMessage(e2)) && !dir.exists(file.path(pr, "output"))) })

cat("renaming a site in every set-up table\n")
local({ source(file.path(CORE_DIR, "rename.R"), local = TRUE)
  pd <- tempfile("ren"); dir.create(file.path(pd, "config"), recursive = TRUE); cf <- function(f) file.path(pd, "config", f)
  fwrite(data.table(site = c("Plot 1", "Plot 2"), notes = ""), cf("sites.csv"))
  fwrite(data.table(serial = c("1", "2", "3"), site = c("plot 1 ", "Plot 2", "Plot 1")), cf("sensors.csv"))
  fwrite(data.table(pattern = c("a", "b", "c"), applies_to = c("Plot 1|Plot 2", "site:Plot 1", "Plot 10")), cf("qc_rules.csv"))
  spec <- list(site = list(label = "Site", main = c("sites.csv", "site"), cols = list(c("sensors.csv", "site"), c("missing.csv", "site")), lists = list(c("qc_rules.csv", "applies_to"))))
  pl <- rename_plan(pd, "site", "Plot 1", "North plot", spec)
  check("the preview finds the name in each table (ignoring case and spaces at the ends) and in lists of names, and not in a longer name",
        nrow(pl) == 5 && identical(sort(unique(pl$file)), c("qc_rules.csv", "sensors.csv", "sites.csv")) && !"Plot 10" %in% pl$before &&
        identical(pl[file == "qc_rules.csv", after], c("North plot|Plot 2", "site:North plot")))
  b <- rename_apply(pd, pl, "test")
  check("renaming changes every cell, keeps the tables before in config/history, and Undo puts them back",
        identical(fread(cf("sensors.csv"))$site, c("North plot", "Plot 2", "North plot")) && length(list.files(file.path(pd, "config", "history"), "__.*\\.csv$")) == 3 &&
        { rename_undo(pd, b); identical(trimws(fread(cf("sensors.csv"), colClasses = "character")$site), c("plot 1", "Plot 2", "Plot 1")) })
  nm <- rename_names(pd, "site", spec); check("the names to pick from, each once", identical(nm, c("Plot 1", "Plot 2"))); if (!identical(nm, c("Plot 1", "Plot 2"))) print(nm) })

cat("review decisions: one file for Needs you, read by the runs (config.R)\n")
local({ source(file.path(CORE_DIR, "cache.R"), local = TRUE); source(file.path(CORE_DIR, "rename.R"), local = TRUE)
  pd <- tempfile("rev"); dir.create(file.path(pd, "config"), recursive = TRUE); dir.create(file.path(pd, "output", "audit"), recursive = TRUE)
  fl <- data.table(site = c("Bog", "Bog", "Fen"), parameter = c("depth_m", "temp_c", "depth_m"), start = c("2024-01-01 00:00:00", "2024-02-01 06:00:00", "2024-01-01 00:00:00"),
                   end = c("2024-01-01 06:00:00", "2024-02-01 07:00:00", "2024-01-02 00:00:00"), records = 3L, check = c("spike", "freezing", "spike"), rule_id = "x", qc_code = 2L, app = "T", run_id = "1")
  check("a review id is the same for a time read back as a time, as text, or as a midnight that lost its 00:00:00",
        identical(wb_queue_id("Bog", "depth_m", as.POSIXct("2024-01-01", tz = "UTC"), "2024-01-01 06:00", "spike"), wb_queue_id("Bog", "depth_m", "2024-01-01", "2024-01-01 06:00:00", "spike")) &&
        identical(wb_queue_id("Bog", "depth_m", "2024-01-01 00:00:00", "2024-01-01 06:00:00", "spike"), substr(hash_of("Bog|depth_m|2024-01-01 00:00:00|2024-01-01 06:00:00|spike"), 1, 16)))
  rp <- review_path(pd); old <- substr(hash_of("Fen|depth_m|2024-01-01|2024-01-02|spike"), 1, 16)      # an id an earlier version wrote
  review_write(rp, character(), data.table(id = c(wb_queue_id("Bog", "depth_m", fl$start[1], fl$end[1], "spike"), old), decision = c("not a problem", "not a problem"), note = "", author = "", at = ""))
  a <- review_accept(fl, review_read(rp), "site")
  check("a run marks the flags decided not a problem as accepted (an older id too), and flags.csv still ends with rule_id, qc_code, app, run_id",
        identical(a$accepted, c(TRUE, FALSE, TRUE)) && identical(tail(names(a), 4), c("rule_id", "qc_code", "app", "run_id")) && nrow(review_open(fl, review_read(rp), "site")) == 1)
  d <- data.table(TIMESTAMP = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:8, flag_depth_m = c("spike", "spike;freezing", rep("", 7)))
  u <- review_unmark(copy(d), a[accepted & site == "Bog"])
  check("an accepted flag leaves the values' flag column, other checks stay", identical(u$flag_depth_m[1:2], c("", "freezing")))
  fwrite(a, file.path(pd, "output", "audit", "flags.csv")); fwrite(data.table(site = "Bog"), file.path(pd, "config", "sites.csv"))
  fwrite(data.table(target = c("Bog", "Fen"), parameter = "", from = "", to = "", action = "remove"), file.path(pd, "config", "period_corrections.csv"))
  fwrite(data.table(name = "Bog", shown = "FALSE"), file.path(pd, "config", "display.csv"))
  spec <- list(site = list(label = "Site", main = c("sites.csv", "site"), cols = list(), lists = list()))
  pl <- rename_plan(pd, "site", "Bog", "Bog North", spec); rename_apply(pd, pl, "test")
  check("a rename changes the period corrections' target, what shows, and carries the review decision to the new name",
        identical(read_cfg(file.path(pd, "config", "period_corrections.csv"))$target, c("Bog North", "Fen")) && read_cfg(file.path(pd, "config", "display.csv"))$name == "Bog North" &&
        wb_queue_id("Bog North", "depth_m", fl$start[1], fl$end[1], "spike") %in% review_read(rp)$id) })

cat("Needs you: the one review list (flow.R)\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "cache.R"), local = TRUE)
  for (.f in c("periods", "shell", "flow")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  fl <- data.table(site = c("Bog", "Bog", "Bog", "Fen"), parameter = "depth_m", start = c("2024-01-01 00:00:00", "2024-01-01 03:00:00", "2024-03-01 00:00:00", "2024-01-01 00:00:00"),
                   end = c("2024-01-01 01:00:00", "2024-01-01 04:00:00", "2024-03-01 01:00:00", "2024-01-01 01:00:00"), records = c(2, 3, 1, 4), check = "spike", detail = "a jump",
                   logger_id = c("A1", "A1", "A1", "B2"))
  it <- review_flag_items(fl, "site", keep = "logger_id")
  check("flags of one place and check a few hours apart are one item, with every flag's review id", nrow(it) == 3 && it[where == "Bog" & records == 5, start] == "2024-01-01 00:00:00" &&
        identical(strsplit(it[records == 5, qids], " ")[[1]], wb_queue_id(c("Bog", "Bog"), "depth_m", fl$start[1:2], fl$end[1:2], "spike")) && it[where == "Fen", logger_id] == "B2")
  d <- data.table(id = strsplit(it[records == 5, qids], " ")[[1]][1], decision = "not a problem")
  check("an item is decided only when every one of its flags is", all(is.na(review_item_decision(it, d))) &&
        identical(review_item_decision(it, rbind(d, data.table(id = strsplit(it[records == 5, qids], " ")[[1]][2], decision = "not a problem")))[it$records == 5], "not a problem"))
  check("Remove and Correct write a row of the corrections over a period over the item's stretch", identical(names(review_period_row(it[1], "offset", 0.1)), PERIOD_COLS) &&
        review_period_row(it[where == "Bog" & records == 5], "remove")$to == "2024-01-01 04:00:00")
  pd <- tempfile("rl"); dir.create(file.path(pd, "config"), recursive = TRUE); rp <- review_path(pd)
  its <- rbind(it, data.table(kind = "moved", where = "A1", what = "Looks like it was moved", serial = "A1", at = "2024-02-01 00:00"),
                 data.table(kind = "note", where = "3", what = "files could not be read", go = "Files"), fill = TRUE)
  testServer(review_list_server, args = list(items = reactive(NULL), file = reactive(rp)), {
    session$setInputs(only = TRUE); h <- tryCatch(paste(as.character(output$list$html), collapse = ""), error = function(e) conditionMessage(e))
    check("an empty list says nothing waits for you, not an error", grepl("Nothing waits for you", h, fixed = TRUE)) })
  split_to <- NULL
  testServer(review_list_server, args = list(items = reactive(its), file = reactive(rp), split = function(s, a) split_to <<- c(s, a)), {
    session$setInputs(only = TRUE); id1 <- rows()[kind == "flag" & records == 5, id]
    check("the list holds the flags, the moves and the run's findings", nrow(open_items()) == 5)
    h <- paste(as.character(output$list$html), collapse = "")
    check("... each with its own actions: Keep, Remove, Correct and Not a problem; Split here; the page that settles a finding",
          all(vapply(c("Keep", "Remove\u2026", "Not a problem", "Split here", "data-ovid-go=\"Files\""), grepl, NA, h, fixed = TRUE)) && !grepl("Correct\u2026", h, fixed = TRUE))
    session$setInputs(act = list(id = id1, a = "keep"))
    check("Keep writes every flag of the item to review_decisions.csv and the item leaves the open list",
          all(strsplit(its[records == 5, qids], " ")[[1]] %in% review_read(rp)[decision == REVIEW_KEEP, id]) && nrow(open_items()) == 4)
    session$setInputs(only = FALSE)
    check("unticking Only what needs a look shows a decided item, with Undo", grepl("Undo", paste(as.character(output$list$html), collapse = ""), fixed = TRUE))
    session$setInputs(only = TRUE, act = list(id = id1, a = "undo"))
    check("Undo takes the decision back", nrow(review_read(rp)) == 0 && nrow(open_items()) == 5)
    session$setInputs(act = list(id = rows()[kind == "moved", id], a = "split"))
    check("Split here splits the logger at the suggested time", identical(split_to, c("A1", "2024-02-01 00:00")))
    session$setInputs(act = list(id = id1, a = "ok")); session$setInputs(reason = "", author = "AB"); session$setInputs(ok_go = 1)
    check("Not a problem needs a reason", nrow(review_read(rp)) == 0)
    session$setInputs(reason = "a frog on the sensor"); session$setInputs(ok_go = 2)
    check("... and with one the flags are accepted, the reason kept", all(review_read(rp)$decision == "not a problem") && all(grepl("frog", review_read(rp)$note))) }) })

cat("report options: titles, file names, sections and shared axes\n")
local({ source(file.path(CORE_DIR, "report_options.R"), local = TRUE)
  o <- report_opts(list(title = "{name} ground temperature, {from} to {to}", file = "{name}_report", author = "Field team", sections = c("qc"), axis = "bogus"))
  check("titles and file names take the name and dates; blank means the app's own; an unknown axis choice is the same scale",
        report_title(o, "x", name = "Plot 1", from = "2020-01-01", to = "2021-01-01") == "Plot 1 ground temperature, 2020-01-01 to 2021-01-01" &&
        report_title(report_opts(), "Default", name = "P") == "Default" && report_file(o, "x", name = "Plot 1") == safe_name("Plot 1_report") && o$axis == "same" &&
        grepl("Prepared by Field team", report_subtitle(o, "base")))
  check("sections: only those chosen; none chosen means none; no choice at all means every one",
        report_wants(o, "qc") && !report_wants(o, "info") && !report_wants(report_opts(list(sections = character())), "qc") && report_wants(report_opts(), "anything"))
  x <- setnames(data.table(unit = c("A", "A", "B", "B"), k = "t", value = c(0, 10, 5, 7)), "k", "key")
  s1 <- axis_limits(x, "same", pad = 0); s2 <- axis_limits(x, "span", pad = 0)
  check("the same scale spans every site; the same span keeps each site's middle with the widest range; free gives none",
        all(s1$lo == 0 & s1$hi == 10) && isTRUE(all.equal(s2[unit == "B", c(lo, hi)], c(1, 11))) && is.null(axis_limits(x, "free"))) })

cat("calibration options\n")
local({
  ct <- data.table(app = "X", value = c("a", "m"), label = c("A", "M"), unit = "", default_number = c("1.26", "auto"), default_source = c("Lit 1972", "Manual"),
                   scotty_number = c("0.69", ""), scotty_source = c("Scotty 2015", ""), allowed = c("", "auto;none"), notes = "")
  d0 <- calibration_default(ct)
  check("the starter table has one default row per value", identical(d0$value, c("a", "m")) && all(d0$choice == "default") && all(d0$applies_to == "*"))
  check("with no rows, or only default rows, the catalogue default is used", calib_get(NULL, ct, "a")$number == 1.26 && calib_get(d0, ct, "a", "S1")$choice == "default")
  cal <- rbind(d0, data.table(app = "X", value = c("a", "a", "a", "m", "m"), applies_to = c("*", "S1", "S2", "*", "S3"), choice = c("scotty_creek", "custom", "custom", "scotty_creek", "custom"),
                              number = c("", "0.8", "0.9", "", "off"), source = c("", "my plot", "", "", "x"), notes = ""))
  check("a scotty_creek row takes the published value and source", identical(calib_get(cal, ct, "a", "S9")[c("number", "choice", "source")], list(number = 0.69, choice = "scotty_creek", source = "Scotty 2015")))
  check("a site's custom row wins over *", calib_get(cal, ct, "a", "S1")$number == 0.8)
  g2 <- calib_get(cal, ct, "a", "S2")
  check("a custom row without a source is still used (a source is encouraged, not required)", g2$choice == "custom" && g2$number == 0.9 && g2$source == "no source given" && !nzchar(g2$note))
  g3 <- calib_get(cal, ct, "m", "S3")
  check("a value outside the allowed list, or scotty_creek where none is published, falls back to the default", g3$value == "auto" && g3$choice == "default" && grepl("not one of", g3$note))
  check("calib_by gives one value per name", identical(calib_by(cal, ct, "a", c("S1", "S9")), c(S1 = 0.8, S9 = 0.69)))
})

cat("\n.hobo records read directly (hobo.R)\n")
local({ source(file.path(CORE_DIR, "hobo.R"), local = TRUE)
  tlv <- function(tag, v) c(as.raw(0x88), as.raw(tag), as.raw(length(v)), v)
  f32 <- function(x) writeBin(x, raw(), size = 4, endian = "big")
  cal <- c(0.826, 0.00346, 0.001584, 2.8e-5, 2.65e-9, 3.87e-7)
  hdr <- c(charToRaw("HOBO"), tlv(0x05, charToRaw("HOBO U20-001-04 Water Level")), tlv(0x06, charToRaw("10279609")),
           tlv(0x07, as.raw(c(20, 21, 8, 27, 10, 19, 53, 0))), tlv(0x08, as.raw(c(0, 0, 7, 8))),
           tlv(0x22, as.raw(c(1, 0, 0, 16, 40, 187, 219, 57, 0, 178, 39))), tlv(0x31, f32(cal)))
  bits <- function(v, n) rev(as.integer(intToBits(v))[1:n])
  rec <- c(bits(9305, 14), bits(742, 10))                            # 2.41 C, 15.81 psi
  ev <- function(type, secs, n) c(rep(1L, 14), bits(type, 4), bits(n, 4), if (n) bits(secs, 4 * n))
  st <- c(rep(rec, 6), ev(1, 5, 1), ev(6, 0, 0), ev(0, 34, 2), rep(rec, 6), ev(3, 63, 2), rec, rep(1L, 40))   # 6 records, a download, 6 more, stopped, old memory
  put <- function(h, st) { st <- c(st, rep(1L, (-length(st)) %% 8)); pad <- 4L * ((length(h) + 5L) %/% 4L) - length(h)   # 0xff to the first 4-byte boundary 2+ bytes on
    f <- tempfile(fileext = ".hobo"); writeBin(c(h, as.raw(rep(0xff, pad)), packBits(as.integer(matrix(st, 8)[8:1, ]), "raw")), f); f }
  f <- put(hdr, st)
  d <- hobo_decode(f)
  check("a U20 .hobo is read as a bit stream: launch + start delay + i x interval, events (14 one bits, type, length, seconds) skipped and take no slot, stopped ends it",
        nrow(d) == 12 && identical(format(d$TIMESTAMP[1], "%Y-%m-%d %H:%M"), "2021-08-27 23:00") && identical(format(d$TIMESTAMP[12], "%Y-%m-%d %H:%M"), "2021-08-28 04:30") && !attr(d, "stopped"))
  check("its temperature and pressure follow the logger's calibration (Steinhart-Hart; psi to kPa)",
        abs(d$temp_c[2] - 2.4099) < 0.001 && abs(d$pres_kpa[2] / HOBO_PSI_KPA - 15.81) < 0.05 && attr(d, "serial") == "10279609")
  # the file's clock (hobo_clock): an interval of 0, and a launch time left over from an earlier launch
  clock_file <- function(year, interval, copy, utc = c(40, 187, 219, 57), hour = 10, again = 0, stream = st)        # UTC launch 2021-08-27 17:19:53
    hobo_decode(put(c(charToRaw("HOBO"), tlv(0x05, charToRaw("HOBO U20-001-04 Water Level")), tlv(0x06, charToRaw("10279609")), tlv(0x07, as.raw(c(20, year, 8, 27, hour, 19, 53, 0))),
           tlv(0x08, as.raw(c(0, 0, interval))), tlv(0x22, as.raw(c(1, again, 0, 16, utc, 0, 178, 39, copy))), tlv(0x14, charToRaw("GMT-07:00")), tlv(0x31, f32(cal))), stream))
  span <- function(d) format(d$TIMESTAMP[c(1, nrow(d))], "%Y-%m-%d %H:%M")
  z <- clock_file(21, c(0, 0), c(14, 16)); n <- clock_file(21, c(7, 8), c(7, 8))
  check("an interval of 0 is taken from the launch record (one hour), and said; a file with an interval keeps its own and says nothing",
        identical(span(z), c("2021-08-27 23:00", "2021-08-28 10:00")) && attr(z, "interval_s") == 3600 && grepl("3600 s", attr(z, "clock_note")) &&
          identical(span(n), c("2021-08-27 23:00", "2021-08-28 04:30")) && is.null(attr(n, "clock_note")))
  s <- clock_file(20, c(7, 8), c(7, 8))
  check("a launch time left over from an earlier launch gives way to the UTC one, on the clock of the zone the file states, and is said",
        identical(span(s), span(n)) && attr(s, "utc_offset_h") == -7 && grepl("2020-08-27 10:19", attr(s, "clock_note")))
  a <- clock_file(21, c(7, 8), c(7, 8), hour = 6, again = 2)                         # launched at 06:19, and again at 10:19
  check("a logger launched twice in one day: the mark in the launch record tells, though the two launch times are only hours apart",
        identical(span(a), span(n)) && attr(a, "utc_offset_h") == -7 && grepl("2021-08-27 06:19", attr(a, "clock_note")))
  e <- clock_file(20, c(7, 8), c(7, 8), again = 2, stream = c(rep(1L, 64), st[43:length(st)]))
  check("a file saved after a launch, before its first record, holds none: the erased start ends it, and the previous deployment's memory after it is not read as its own",
        !is.null(e) && nrow(e) == 0 && !attr(e, "stopped") && grepl("earlier launch", attr(e, "clock_note")))
  o <- clock_file(21, c(7, 8), c(7, 8), utc = c(0, 0, 0, 0))
  check("a UTC launch time that was never set is not used", identical(span(o), span(n)) && is.na(attr(o, "utc_offset_h")) && is.null(attr(o, "clock_note")))
  writeBin(charToRaw("not a hobo file"), f); check("a file that is not a .hobo, or another model, gives NULL (its CSV export is needed)", is.null(hobo_decode(f)))
  # a real U20 file with events mid-file (a download: coupler attached and detached, host connected), then stopped, against its
  # HOBOware export (serial neutralized): events skipped bit for bit, every record and value as HOBOware gives it, old memory left out
  ef <- file.path(CORE_DIR, "tests", "data", "hobo_events__10000007.hobo"); e <- hobo_decode(ef)
  x <- fread(file.path(CORE_DIR, "tests", "data", "hobo_events__10000007.csv"), skip = 1, header = TRUE, select = 1:4, col.names = c("n", "time", "psi", "degF"))[!is.na(psi)]
  check("a .hobo with seven events mid-file and a stop: all 1,498 records, every pressure and temperature as HOBOware exports them, on its 30-minute grid",
        nrow(e) == nrow(x) && nrow(x) == 1498L && max(abs(e$pres_kpa / HOBO_PSI_KPA - x$psi)) < 2e-4 && max(abs(e$temp_c * 1.8 + 32 - x$degF)) < 2e-3 &&
        all(diff(as.numeric(e$TIMESTAMP)) == 1800) && !attr(e, "stopped"))
  # a real U20 file against its HOBOware export (WLR's sample): the launch record (packed apart) and the last record (end mark in bit 0)
  hs <- file.path(dirname(CORE_DIR), "WLR", "tests", "samples", "hobo_decoded__10000006.hobo")
  if (file.exists(hs)) { r <- hobo_decode(hs)
    check("a real U20 .hobo: first and last pressure as HOBOware exports them (14.3473 psi = 98.92 kPa, 16.1953 psi = 111.66 kPa), all 1,564 records",
          nrow(r) == 1564L && abs(r$pres_kpa[1] - 14.3473 * HOBO_PSI_KPA) < 0.01 && abs(r$pres_kpa[nrow(r)] - 16.1953 * HOBO_PSI_KPA) < 0.01) }
  # other models (hobo_decode_more): the same stream, another record; the event mark is as many one bits as the first field
  mk <- function(model, on, types, st, extra = list()) {
    ch <- unlist(lapply(seq_along(on), function(i) c(tlv(0x0b, as.raw(on[i])), tlv(0x0c, as.raw(types[i])))))
    h <- c(charToRaw("HOBO"), tlv(0x05, charToRaw(model)), tlv(0x06, charToRaw("10000008")), tlv(0x07, as.raw(c(20, 22, 8, 19, 12, 0, 0, 0))),
           tlv(0x08, as.raw(c(0, 0, 7, 8))), unlist(extra), ch)
    st <- c(st, rep(1L, (-length(st)) %% 8)); pad <- 4L * ((length(h) + 5L) %/% 4L) - length(h)   # 0xff to the first 4-byte boundary 2+ bytes on
    f <- tempfile(fileext = ".hobo"); writeBin(c(h, as.raw(rep(0xff, pad)), packBits(as.integer(matrix(st, 8)[8:1, ]), "raw")), f); f }
  evn <- function(w, type, secs, n) c(rep(1L, w), bits(type, 4), bits(n, 4), if (n) bits(secs, 4 * n))
  tf <- mk("HOBO UTBI-001 TidbiT Temp", c(1, 0), c(0, 0), c(bits(2528, 12), evn(12, 0, 0, 0), bits(2517, 12), bits(2499, 12), evn(12, 3, 1, 1), bits(2000, 12)))
  t <- hobo_decode_more(tf)
  check("a TidbiT .hobo: 12-bit thermistor counts as HOBOware gives them (13.497, 13.762, 14.194 C), events (12 one bits) take no slot, stopped ends it",
        nrow(t) == 3L && max(abs(t$temp_c - c(13.497, 13.762, 14.194))) < 0.002 && identical(format(t$TIMESTAMP[3], "%Y-%m-%d %H:%M"), "2022-08-19 13:00"))
  uf <- mk("HOBO U12-008 4-Ch Ext Out/Ind", c(1, 1, 1, 1, 1), c(0x95, 0x95, 0x95, 0x95, 0), c(rep(c(bits(2644, 12), bits(2569, 12), bits(2684, 12), bits(3056, 12), bits(140, 8)), 2)))
  u <- hobo_decode_more(uf)
  check("a U12-008 .hobo: four 12-bit probe counts a record (10.687, 12.509, 9.706, 0.051 C), then 8 bits of battery when the fifth channel is on",
        nrow(u) == 2L && max(abs(unlist(u[1, -1]) - c(10.687, 12.509, 9.706, 0.051))) < 0.002)
  bf <- mk("HOBO U12-008 4-Ch Ext Out/Ind", c(1, 1, 1, 1), c(0x95, 0x95, 0x95, 0x95), c(evn(12, 2, 249825, 5), rep(c(bits(2644, 12), bits(2569, 12), bits(2684, 12), bits(3056, 12)), 2)))
  bs <- hobo_decode_more(bf)
  check("a U12-008 started by button: the Started event at the head of the stream (its one bits are not padding) sets the first time, launch + 249,825 s",
        nrow(bs) == 2L && identical(format(bs$TIMESTAMP, "%Y-%m-%d %H:%M:%S"), c("2022-08-22 09:23:45", "2022-08-22 09:53:45")) && abs(bs[[2]][1] - 10.687) < 0.0006)
  cal24 <- list(c(-0.052096907, 0.071018413, 2.855952e-07, 5.800527e-11, -5.686593e-15, 1.435364e-19, 0, 3.17, -0.1047, 29162),
                c(-1.81072855, 0.372236222, 4.395435e-06, 1.193569e-10, -2.231218e-14, 6.197125e-19, 0, 3.17, -0.1047, 30122), c(-9.553174, 0.012658064, 0))
  cf <- mk("HOBO U24-001 Conductivity", c(1, 1, 1, 0), c(0, 0, 0, 0), c(bits(735, 16), bits(131, 16), bits(908, 12), evn(16, 0, 0, 0), bits(804, 16), bits(144, 16), bits(873, 12)),
           extra = lapply(cal24, function(x) tlv(0x31, f32(x))))
  w <- hobo_decode_more(cf)
  check("a U24-001 .hobo: 16-bit low and full range and a 12-bit temperature count; conductivity from the file's calibration with its temperature term (53.9, 48.5 uS/cm at 1.94 C)",
        nrow(w) == 2L && abs(w$ec_low_us[1] - 53.9) < 0.06 && abs(w$ec_full_us[1] - 48.5) < 0.06 && abs(w$temp_c[1] - 1.94) < 0.006 && abs(w$ec_low_us[2] - 59.0) < 0.06)
  check("hobo_decode leaves these models to hobo_decode_more (a U20 reader returns NULL), and hobo_decode_more leaves the U20 to hobo_decode",
        is.null(hobo_decode(tf)) && is.null(hobo_decode_more(ef)))
})


cat("reader samples: times compared to the millisecond (testkit.R)\n")
local({ source(file.path(CORE_DIR, "testkit.R"), local = TRUE)
  x <- data.table(t = as.POSIXct("2024-09-21 18:15:29", tz = "UTC"), v = 1); y <- copy(x)[, t := t + 18]
  check("an 18 s shift in a time column is a different result (all.equal alone let it pass)", isTRUE(all.equal(x, y, check.attributes = FALSE)) && !sample_times_same(x, y))
  check("the same times, nested in a list, and a 0.4 ms difference, are the same", sample_times_same(list(meta = list(a = 1), d = x), list(meta = list(a = 1), d = copy(x))) &&
        sample_times_same(x, copy(x)[, t := t + 4e-4]))
})

cat("corrections over a period (periods.R)\n")
local({ source(file.path(CORE_DIR, "periods.R"), local = TRUE)
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  fwrite(data.table(target = c("A", "", "A", "A", "A", "B", "A", "A", "A"), parameter = c("x", "x", "x", "x", "y", "x", "x", "x", "x"),
    from = c("2020-01-01 02:00", "2020-01-01 05:00", "2020-01-01", "2020-01-01 08:00", "2020-01-01", "2020-01-01", "2020-01-01", "nonsense", "2020-01-01"),
    to = c("2020-01-01 03:00", "2020-01-01 06:00", "", "2020-01-01 09:00", "2020-01-01", "2020-01-01", "2020-01-01", "", "2020-01-01"),
    action = c("Remove data", "interpolate", "Offset", "Linear drift", "flag", "scale", "offset", "remove", "explode"),
    value = c("", "", "1", "2", "", "10", "5", "", ""), on = c("on", "on", "on", "on", "on", "on", "off", "on", "on"), note = "", author = "", added = ""), f)
  r <- period_read(f)
  check("rows switched off are kept out; a bad date or an unknown action is a problem, not a stop", nrow(r$rows) == 6 && identical(r$bad$row, c(8L, 9L)))
  dt <- data.table(TIMESTAMP = t("2020-01-01") + 3600 * (0:10), x = as.numeric(0:10), y = 1)
  o <- period_apply(dt, r$rows, keys = "A")
  check("remove blanks the period; offset adds; the target limits a row to its record (B's scale is not applied)",
        all(is.na(o$dt$x[3:4])) && o$dt$x[1] == 1 && o$dt$x[11] == 11)
  check("fill by interpolation is a straight line in time between the values either side (applied in the list's order)", isTRUE(all.equal(o$dt$x[6:7], c(6, 7))))
  check("linear drift grows from none at from to the whole value at to", isTRUE(all.equal(o$dt$x[9:10], c(9, 12))))
  check("flag keeps the values and returns them for the app to flag; the log counts each correction", !is.null(o$flagged) && nrow(o$flagged) == 11 && all(o$dt$y == 1) && nrow(o$log) == 5)
  o2 <- period_apply(dt, r$rows, keys = "A", only = "y")
  check("a run in steps applies a row only to the step's columns", isTRUE(all.equal(o2$dt$x, dt$x)))
  check("period_for keeps the rows that can touch a record (blank target, or one of its names)", nrow(period_for(r$rows, c("a"))) == 5)
  g <- tempfile(fileext = ".csv"); on.exit(unlink(g), add = TRUE)
  fwrite(data.table(target = c("A|B", "*", "L2", "A"), parameter = "x", from = "", to = "", action = c("offset", "scale", "offset", "remove"), value = c("1", "2", "100", ""),
                    on = "on", note = "", author = "", added = "", output = c("", "", "", ""), stream = ""), g)
  r2 <- period_read(g, skip = "remove"); o3 <- period_apply(data.table(TIMESTAMP = t("2020-01-01") + 0:1, x = c(1, 1), lg = c("L1", "L2")), r2$rows, keys = "B", by = "lg")
  check("a target lists names with |, * is every record; by: a row for one logger changes only its records; skipped actions stay out",
        nrow(r2$rows) == 3 && "stream" %in% names(r2$rows) && identical(o3$dt$x, c(4, 104)))
  r3 <- period_read_rows(data.table(target = "", parameter = "x", from = "", to = "", action = "scale", value = "2", on = "on", note = "", author = "", added = "", output = "x2"))
  o4 <- period_apply(data.table(TIMESTAMP = t("2020-01-01"), x = 3), r3$rows)
  check("an output column takes the corrected values and the column itself is left as it was", o4$dt$x == 3 && o4$dt$x2 == 6)
  own <- period_own_rows(g, "remove")
  check("the rows an app applies itself come as written, with their row in the file", nrow(own) == 1 && own$row == 4L && own$target == "A")
})

cat("the Workbench sheet holds values only (sheet.R)\n")
local({ sj <- paste(readLines(file.path(CORE_DIR, "www", "sheet.js"), warn = FALSE), collapse = "\n"); sr <- paste(readLines(file.path(CORE_DIR, "sheet.R"), warn = FALSE), collapse = "\n")
  check("no formula parser and nothing kept in config/formulas: a value typed with = stays text",
        !grepl("evalF|isF\\(|formulas:", sj) && !grepl("sheet_formula", sr) && !grepl("formulas", paste(readLines(file.path(CORE_DIR, "projects.R"), warn = FALSE), collapse = "\n")))
})

cat("the project folder when none is set (util.R)\n")
local({ d <- ovid_default_project("CS"); repo <- tempfile("repo_"); dir.create(file.path(repo, ".git"), recursive = TRUE)
  check("no project folder: ~/Projects/Ovid/Projects/<app>/project", identical(ovid_project_dir("", "CS", repo), d) && identical(ovid_project_dir(NA, "CS", repo), d))
  check("\"/\" and the home folder are never used as the project folder", identical(ovid_project_dir("/", "CS", repo), d) && identical(ovid_project_dir("~", "CS", repo), d))
  check("a folder inside the app's own git repository is not used", identical(ovid_project_dir(file.path(repo, "sub", "proj"), "CS", repo), d))
  check("a folder the user sets wins", identical(ovid_project_dir("~/elsewhere/my project", "CS", repo), "~/elsewhere/my project"))
  check("the repository is found from any folder inside it", identical(ovid_repo_root(file.path(repo, "a", "b")), norm_any(repo)))
  unlink(repo, recursive = TRUE) })
local({ r <- tempfile("projects_"); dir.create(file.path(r, "ERT"), recursive = TRUE)
  check("a renamed app: a former name reads as the current one (ERT is GS); others unchanged", identical(ovid_app_name(c("ERT", "GS", "CS")), c("GS", "GS", "CS")))
  check("a renamed app keeps its former projects folder until one with the new name exists",
        identical(ovid_projects_home("GS", r), file.path(r, "ERT")) && identical(ovid_projects_home("CS", r), file.path(r, "CS")) &&
        { dir.create(file.path(r, "GS")); identical(ovid_projects_home("GS", r), file.path(r, "GS")) })
  unlink(r, recursive = TRUE) })


cat("numbers written as text (convert.R num_cells)\n")
local({ unread_take()
  v <- num_cells(c("1.5", " 2 ", "", NA, "NAN", "-INF", "null", "12,5", "abc"))
  u <- unread_take()
  check("numbers are read; blanks and missing-value words quietly give NA (INF stays infinite, as before)", identical(v[1:2], c(1.5, 2)) && all(is.na(v[c(3:5, 7:9)])) && identical(v[6], -Inf))
  check("cells that are not numbers are counted, with the first as an example", u$n == 2L && identical(u$example, "12,5"))
  r <- list(meta = list(serial = "X")); num_cells(c("1", "?")); r <- unread_mark(r)
  check("the count goes on the reader's result and is reset", identical(r$meta$unreadable, 1L) && identical(r$meta$unreadable_example, "?") && unread_take()$n == 0L)
  r2 <- unread_mark(list(meta = list(serial = "Y")))
  check("a file with no such cells has no count", is.null(r2$meta$unreadable))
  n0 <- length(AUDIT$problems); unread_report(r$meta, "a.csv")
  check("the file is named on the problem list", length(AUDIT$problems) == n0 + 1L && grepl("1 value(s) are not numbers", AUDIT$problems[[n0 + 1L]]$problem, fixed = TRUE)) })

cat("the logger list grouped (grouping.R)\n")
local({ source(file.path(CORE_DIR, "grouping.R"), local = TRUE)
  f <- data.table(serial = c("A", "A", "A", "A", "B"), file = c("a1", "a2", "a3", "a4", "b1"), first = c("2020-01-01", "2020-03-01", "2020-06-01", "2020-06-01 12:00", "2020-01-01"),
                  last = c("2020-02-28", "2020-04-15", "2020-08-01", "2020-08-01", "2020-12-31"))
  check("by serial number: one row per logger, all its files", identical(group_index(f, "serial")$n, c(4L, 1L)))
  check("by download: the files of a serial that end the same day are one download (split downloads joined)", nrow(group_index(f, "download")) == 4 && max(group_index(f, "download")$n) == 2)
  check("by raw file: a row per file", nrow(group_index(f, "file")) == 5)
  dep <- data.table(serial = "A", from = c("2020-01-01", "2020-05-20"), to = c("2020-04-30", ""), name = c("Bog", "Fen"))
  g <- group_index(f, "deployment", dep)
  check("by deployment: a redeployed serial is cut at its deployment rows, each stay named by its site", nrow(g[serial == "A"]) == 2 && all(grepl("Bog|Fen", g[serial == "A"]$label)))
  sg <- group_split_suggestions(f)
  check("a long gap in a serial's record is a suggested split (Looks like it was moved)", nrow(sg) == 1 && sg$serial == "A" && grepl("^2020-06-01", sg$at) && grepl("Split here", sg$what))
  check("an accepted split cuts the serial when it has no deployment rows, and is no longer suggested",
        nrow(group_index(f, "deployment", splits = data.table(serial = "A", at = "2020-06-01"))[serial == "A"]) == 2 && !nrow(group_split_suggestions(f, data.table(serial = "A", at = "2020-06-01"))))
  nodates <- data.table(serial = "C", file = "c1", first = "", last = "")
  w <- NULL; gi <- withCallingHandlers(group_index(nodates, "serial"), warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") })
  check("a logger with no dates is listed with no first and last, without a warning", nrow(gi) == 1 && is.na(gi$first) && is.na(gi$last) && is.null(w))
  check("a list with no loggers still has the key column", identical(names(group_index(nodates[0], "serial"))[1], "key"))
  pd <- tempfile("gbproj"); dir.create(file.path(pd, "config"), recursive = TRUE); group_by_write(pd, "download")
  check("the choice is kept per project (config/view.json); serial number when none is kept", identical(group_by_read(pd), "download") && identical(group_by_read(tempfile()), "serial"))
})

cat("projects: rename and duplicate (projects.R)\n")
local({ for (.f in c("cache", "manifest", "projects")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE); APP_NAME <- "Ovid Core // TEST"
  root <- tempfile("dp"); dir.create(root); a <- file.path(root, "Alpha"); project_new(a, "Alpha"); b <- file.path(root, "Beta"); project_new(b, "Beta")
  writeLines("x,y\n1,2", file.path(a, "config", "qc_rules.csv")); dir.create(file.path(a, "output")); writeLines("out", file.path(a, "output", "o.csv"))
  check("a project name: not empty, no / \\ or :, not one already used", nzchar(project_name_problem("", c(a, b))) && nzchar(project_name_problem("a/b")) && nzchar(project_name_problem("a:b")) &&
        nzchar(project_name_problem("Beta", c(a, b), a)) && !nzchar(project_name_problem("Gamma", c(a, b), a)))
  r <- project_rename(a, "Alpha 2", c(a, b))
  check("outside the projects folder a rename changes the name shown, not the folder", identical(path_norm(r), path_norm(a)) && identical(project_name(a), "Alpha 2"))
  e <- tryCatch(project_rename(a, "Beta", c(a, b)), error = function(e) conditionMessage(e)); check("a rename to a name in use is refused, saying why", grepl("already", e))
  d <- project_duplicate(a, "Copy", c(a, b), dest = file.path(root, "Copy"))
  check("a duplicate has the set-up tables, not the outputs", file.exists(file.path(d, "config", "qc_rules.csv")) && !dir.exists(file.path(d, "output")) && identical(project_name(d), "Copy"))
  h0 <- Sys.getenv("HOME"); h <- tempfile("home"); dir.create(h); Sys.setenv(HOME = h); on.exit(Sys.setenv(HOME = h0), add = TRUE)
  p <- file.path(projects_root(), "Old"); dir.create(dirname(p), recursive = TRUE); project_new(p, "Old"); r <- project_rename(p, "New name", p)
  check("the open project is listed when the saved settings have no folder yet (first start, automatic folder); a saved one is kept",
        identical(projects_known(projects_with_open(list(), list(project_dir = "/x/Untitled"))), "/x/Untitled") &&
        identical(projects_with_open(list(project_dir = "/a"), list(project_dir = "/b"))$project_dir, "/a") && !length(projects_known(projects_with_open(list(), list()))))
  check("in the projects folder a rename renames the folder too", dir.exists(r) && basename(r) == "New name" && !dir.exists(p) && identical(project_name(r), "New name"))
  Sys.setenv(HOME = h0); unlink(c(root, h), recursive = TRUE) })

cat("projects: settings of an older version, and opening a project's settings (projects.R)\n")
local({ for (.f in c("cache", "manifest", "projects")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  check("an old FSL folder (fsl_dir) becomes the logger programs folder when that is empty, and never overwrites it",
        identical(project_settings_upgrade(list(fsl_dir = "~/fsl", prog_dir = ""))$prog_dir, "~/fsl") && identical(project_settings_upgrade(list(fsl_dir = "~/fsl", prog_dir = "~/p"))$prog_dir, "~/p"))
  pd <- tempfile("old"); dir.create(file.path(pd, "config"), recursive = TRUE); writeLines('{"fsl_dir": "~/fsl"}', file.path(pd, "config", "project_settings.json"))
  check("... also when the project's settings are read", identical(project_settings_read(pd)$prog_dir, "~/fsl"))
  cfg <- project_apply_settings(list(project_dir = "/a", viewer_title = "Old", base_offset_h = -7, raw_dirs = "x"),
                                list(project_dir = "/b", viewer_title = "", base_offset_h = -6, flight_gap_min = 5, projects = list("/a"), ui = "workbench"), "/b")
  check("opening a project takes all its settings (a blank one keeps the app's), not only its folder",
        cfg$project_dir == "/b" && cfg$base_offset_h == -6 && cfg$flight_gap_min == 5 && cfg$viewer_title == "Old" && is.null(cfg$projects) && is.null(cfg$ui)) })

cat("configuration import: replace or add rows (config.R)\n")
local({ CONFIG_FILES <<- list(t = list(file = "t.csv", cols = c("k", "v"))); pd <- tempfile("cf"); dir.create(file.path(pd, "config"), recursive = TRUE)
  fwrite(data.table(k = c("a", "b"), v = c("1", "2")), file.path(pd, "config", "t.csv")); new <- data.table(k = "a", v = "9")
  check("an import replaces a table, or adds its rows (merge); there is no third mode", nrow(config_after("t", new, pd)$after) == 1 && nrow(config_after("t", new, pd, "merge")$after) == 3 &&
        !"by" %in% names(formals(apply_config_import)) && !exists("config_update"))
  rm(CONFIG_FILES, envir = globalenv()) })

cat("settings as plain JSON (util.R, projects.R)\n")
local({
  for (.f in c("cache", "manifest", "projects")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  root <- tempfile("st")
  dir.create(root)
  x <- list(
    raw_dirs = c("/a", "/b"), skip_tables = character(), project_dir = "/p", base_offset_h = -7,
    unzoned_offset_h = NA_real_, incremental = TRUE, typed = list(site = c("North", "South")),
    report_opts = list(title = "", sections = character())
  )
  f <- file.path(root, "app_settings.json")
  settings_save(f, x)
  y <- settings_read(f)
  check("settings are saved as JSON that reads back the same (folders, empty lists, numbers, missing, true/false)",
        identical(y$raw_dirs, x$raw_dirs) && identical(y$skip_tables, character()) && identical(y$base_offset_h, -7) &&
          is.na(y$unzoned_offset_h) && isTRUE(y$incremental) && identical(y$typed$site, c("North", "South")) &&
          identical(y$report_opts$sections, character()) &&
          isTRUE(jsonlite::validate(paste(readLines(f), collapse = "\n"))))
  g <- file.path(root, "old", "app_settings.json")
  dir.create(dirname(g))
  saveRDS(list(project_dir = "/old", colour_scheme = "Nord"), sub("json$", "rds", g))
  z1 <- settings_read(g)
  settings_save(g, list(colour_scheme = "Ovid"))
  z2 <- jsonlite::read_json(g)
  check("settings an older version saved (.rds) are read, and the next save writes them all to the .json",
        identical(z1$project_dir, "/old") && identical(z2$project_dir, "/old") && identical(z2$colour_scheme, "Ovid"))
  pd <- file.path(root, "proj")
  dir.create(pd)
  project_settings_save(pd, list(raw_dirs = "/r", depth_positive = "down", ui = "workbench"))
  check("a project's own settings are kept as JSON in config/, without the app-wide ones",
        file.exists(file.path(pd, "config", "project_settings.json")) &&
          identical(project_settings_read(pd)$depth_positive, "down") && is.null(project_settings_read(pd)$ui))
  unlink(root, recursive = TRUE)
})

# the Workbench tables: filters, sorting and fill down in the sheet; sort, filter, resize and reorder in the data grid
if (requireNamespace("V8", quietly = TRUE)) local({
  js_of <- function(f, nm) { for (x in parse(file.path(CORE_DIR, f))) if (is.call(x) && identical(as.character(x[[2]]), nm)) return(eval(x[[3]])); "" }
  sj <- js_of("sheet.R", "SHEET_JS"); fn <- function(n) regmatches(sj, regexpr(paste0("function ", n, "\\(.*?\n  function"), sj))
  cx <- V8::v8(); cx$eval(sub("\n  function$", "", fn("isNum"))); cx$eval(sub("\n  function$", "", fn("ftest"))); cx$eval(sub("\n  function$", "", fn("fmtv")))
  f <- function(q, v) cx$call("ftest", q, v)
  check("a sheet filter reads >, <=, a..b, =, != and plain text", f(">5", "6") && !f(">5", "5") && f("<=0", "-1") && f("1..3", "2") && !f("1..3", "4") && f("=2", "2.0") && f("!=0", "1") && f("bar", "Baro") && !f(">5", "abc"))
  check("a number format shows the decimals asked for and leaves text alone", cx$call("fmtv", list(fmt = list(`0` = "2")), 0, "3.14159") == "3.14" && cx$call("fmtv", list(fmt = list(`0` = "2")), 0, "all") == "all")
  check("the sheet has fill down (Cmd/Ctrl+D, undoable), Replace all, Export, row height and saved widths",
        all(vapply(c("function fillDown", "function replaceAll", "function exportCsv", "'rh'", "ovid.sheet.", "k.toLowerCase() === 'd'", "ds-frow", "ds-rsz"), grepl, NA, sj, fixed = TRUE)))
  cx$eval(sub("\n  function$", "", fn("badCh")))
  check("a sheet column with set choices takes them in any case and marks anything else; blanks and free text are left alone",
        !cx$call("badCh", list(ch = list("shallow", "deep")), "Deep") && cx$call("badCh", list(ch = list("shallow", "deep")), "medium") &&
        !cx$call("badCh", list(ch = list("shallow", "deep")), "") && !cx$call("badCh", list(l = "notes"), "anything") &&
        grepl("nBad(T) > 0) return", sj, fixed = TRUE))
  if (requireNamespace("shiny", quietly = TRUE)) local({ e <- new.env(); for (x in parse(file.path(CORE_DIR, "sheet.R"))) if (is.call(x) && as.character(x[[2]]) %in% c("sheet_choices")) eval(x, e)
    CONFIG_FILES <- list(s = list(file = "sites.csv", rules = list(choices = list(profile = c("shallow", "deep", NA), missing = "x")))); environment(e$sheet_choices) <- environment()
    check("the sheet takes a column's choices from the app's table rules, only for columns the table has", identical(e$sheet_choices("sites.csv", c("site", "profile")), list(profile = c("shallow", "deep"))) &&
          identical(e$sheet_choices("other.csv", "profile"), list())) })
  wj <- js_of("workbench.R", "WB_JS")
  check("the data grid sorts, filters, resizes, autofits and reorders, and the chart/table bar is kept per app",
        all(vapply(c("'.wb-sort'", "'.wb-gfilt'", "'.wb-rsz'", "'dragstart', '.wb-grip'", "'.wb-split'", "ovid.grid.", "chart_h"), grepl, NA, wj, fixed = TRUE)))
  if (requireNamespace("shiny", quietly = TRUE)) { suppressMessages(library(shiny)); e <- new.env(); for (x in parse(file.path(CORE_DIR, "workbench.R"))) if (is.call(x) && identical(x[[1]], as.name("<-")) && as.character(x[[2]]) %in% c("wb_grid", "wb_unit_html")) eval(x, e)
    g <- tryCatch(as.character(e$wb_grid(c("a", "b"), c("x", "y"), list(c("1", "2"), c("3", "4")), list(c("", ""), c("", "")), "s")), error = function(err) conditionMessage(err))
  check("every Workbench script parses (grid, chart, sheet)", all(vapply(c("WB_JS", "WB_CHART_JS", "WB_XY_JS"), function(n) { v <- js_of("workbench.R", n); nzchar(v) && isTRUE(tryCatch({ V8::v8()$eval(paste0("(function(){ return function(){", v, "}; })")); TRUE }, error = function(e) FALSE)) }, NA)) &&
        isTRUE(tryCatch({ V8::v8()$eval(paste0("(function(){ return function(){", sj, "}; })")); TRUE }, error = function(e) FALSE)))
  check("the grid shows or hides columns, sets decimals, wraps, and sums the selection; the sheet wraps and keeps its filter row under the heading",
        all(vapply(c("'hidden'", "'fmt'", "function fmtCell", "'wrap'", "function stats", "'count ' + n"), grepl, NA, wj, fixed = TRUE)) &&
        all(vapply(c("'wrap'", "ds-wrap", "x.style.top = hh.offsetHeight"), grepl, NA, sj, fixed = TRUE)))
    check("each grid heading has a sort, a filter, a resize edge and a grip", lengths(regmatches(g, gregexpr("wb-gfilt", g))) == 2 && lengths(regmatches(g, gregexpr("wb-sort", g))) == 2 && lengths(regmatches(g, gregexpr("wb-rsz", g))) == 2 && lengths(regmatches(g, gregexpr("wb-grip", g))) == 2 && grepl('class="gf" data-c="2"', g, fixed = TRUE)) } })

cat("conversions (convert.R)\n")
local({
  # reference eastings/northings (WGS84 UTM), one per hemisphere and side of the central meridian: from PROJ, the first from an
  # independent Krüger-series computation (Karney 2011)
  ref <- data.table(lat = c(60.1031, 45.0, -33.8688), lon = c(-120.1082, -75.5, 151.2093), zone = c(10, 18, 56),
                    e = c(660761.422, 460592.351, 334368.634), n = c(6666411.462, 4983071.988, 6250948.345))
  u <- base::t(vapply(seq_len(nrow(ref)), function(i) ll_to_utm(ref$lon[i], ref$lat[i], ref$zone[i])[1, ], c(easting = 0, northing = 0)))
  check("lat/lon to UTM matches PROJ within 5 cm (Snyder 1987 series)", all(abs(u[, "easting"] - ref$e) < 0.05) && all(abs(u[, "northing"] - ref$n) < 0.05))
  check("lat/lon to UTM picks the standard zone when none is given", abs(ll_to_utm(-120.1082, 60.1031)[1, "easting"] - 660761.422) < 0.05)
  b <- base::t(vapply(seq_len(nrow(ref)), function(i) utm_to_ll(ref$e[i], ref$n[i], paste0(ref$zone[i], if (ref$lat[i] < 0) "S" else "N"))[1, ], c(lat = 0, lon = 0)))
  check("UTM back to lat/lon lands within 1e-6 degrees (about 0.1 m)", all(abs(b[, "lat"] - ref$lat) < 1e-6) && all(abs(b[, "lon"] - ref$lon) < 1e-6))
  four <- utm_to_ll(c(660000, 661000, 661000, 660000), c(6666000, 6666000, 6667000, 6667000), 10)
  check("UTM to lat/lon converts every point of a vector with one zone", nrow(four) == 4 && four[3, "lat"] > four[1, "lat"] && four[2, "lon"] > four[1, "lon"])
  check("UTM to lat/lon with no zone is an error, not a guess", inherits(tryCatch(utm_to_ll(660761, 6666411, NA), error = function(e) e), "error"))
  check("degrees-minutes-seconds and decimal degrees are read", isTRUE(all.equal(dms_to_dd(c("60 06 11 N", "120\u00b0 06.5' W", "-120.1082", "60,5", "x")),
        c(60 + 6 / 60 + 11 / 3600, -(120 + 6.5 / 60), -120.1082, 60.5, NA))))
  check("decimal degrees are written as degrees-minutes-seconds and read back", abs(dms_to_dd(dd_to_dms(-120.1082, "lon")) + 120.1082) < 1e-4 &&
        grepl("W$", dd_to_dms(-120.1082, "lon")))
  check("bad coordinates give NA: minutes or seconds of 60 or more, beyond 180 degrees; a leading S reads as south",
        isTRUE(all.equal(dms_to_dd(c("60 61 0", "60 6 75", "200", "S 33 52")), c(NA, NA, NA, -(33 + 52 / 60)))))
  check("seconds that round to 60 carry into the minute", identical(dd_to_dms(59.99999999), "60° 0' 0.0\" N"))
  check("a point outside UTM's range (above 84 N) gives NA, not a number", all(is.na(ll_to_utm(0, 85))))
  check("a UTM zone outside 1 to 60 is an error", inherits(tryCatch(utm_to_ll(500000, 1, 99), error = function(e) e), "error"))
  ref_s <- utm_to_ll(334368.634, 6250948.345, "56S")
  check("a southern zone written as 56S gives the southern point", abs(ref_s[1, "lat"] + 33.8688) < 1e-6 && abs(ref_s[1, "lon"] - 151.2093) < 1e-6)
  check("units: psi, inHg, mbar to kPa; feet to metres; degF and K to degC (NIST SP 811)",
        isTRUE(all.equal(c(convert_unit(1, "psi", "kPa"), convert_unit(1, "inches Hg", "kPa"), convert_unit(1013.25, "mbar", "kPa"),
                           convert_unit(1, "ft", "m"), convert_unit(212, "deg F", "C"), convert_unit(273.15, "K", "degC")),
                         c(6.894757, 3.386389, 101.325, 0.3048, 100, 0))))
  check("converting between two kinds of unit is an error", inherits(tryCatch(convert_unit(1, "kPa", "m"), error = function(e) e), "error"))
  check("time zone labels: UTC, UTC-7, UTC+5:30", identical(c(zone_text(0), zone_text(-7), zone_text(5.5)), c("UTC", "UTC-7", "UTC+5:30")))
})

cat("errors are reported, not hidden (audit.R)\n")
local({ audit_reset(); a <- try_or(stop("no such file"), "fallback", "config/x.csv"); b <- try_or(1 + 1, NULL, "sum")
  p <- problems_since(0)
  check("try_or gives the default on an error and puts it on the problem list with where and why",
        identical(a, "fallback") && nrow(p) == 1 && p$where == "config/x.csv" && p$problem == "no such file")
  check("try_or gives the value when nothing fails, and adds no problem", identical(b, 2) && length(AUDIT$problems) == 1)
  check("problems_since gives only the problems after the first n", nrow(problems_since(1)) == 0 && nrow(problems_since(0)) == 1) })

cat("reader sample tests: accepted and reference values (testkit.R)\n")
local({ source(file.path(CORE_DIR, "testkit.R"), local = TRUE)
  d <- tempfile("samples"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  writeLines(c("time,v", "2024-01-02 03:04:05,1.5", "2024-01-02 04:04:05,2.5"), file.path(d, "fake__a.csv"))
  rd <- function(p, k) { x <- fread(p); x[, time := as.POSIXct(time, tz = "UTC")]; list(meta = list(kind = k), data = x) }
  r <- check_reader_samples(d, rd, update = FALSE)
  check("a new sample has its expected result saved but is not accepted", is.na(r$matches_expected) && !r$accepted && is.na(r$reference_ok) &&
        file.exists(file.path(d, "expected", "fake__a.csv.rds")))
  accept_sample(d, "fake__a.csv", "tester", "looked at it"); r <- check_reader_samples(d, rd, update = FALSE)
  a <- fread(file.path(d, "accepted.csv"), colClasses = "character")
  check("after accept_sample the sample is accepted, with who, today and the md5", isTRUE(r$matches_expected) && r$accepted && nrow(a) == 1 &&
        a$checked_by == "tester" && a$checked_on == format(Sys.Date()) && identical(names(a), c("file", "expected_md5", "checked_by", "checked_on", "note")))
  r <- check_reader_samples(d, rd, update = TRUE)
  check("saving an unchanged result again keeps it accepted", isTRUE(r$matches_expected) && r$accepted)
  saveRDS(list(changed = TRUE), file.path(d, "expected", "fake__a.csv.rds"), version = 2); r <- check_reader_samples(d, rd, update = FALSE)
  check("an expected result changed after it was accepted is no longer accepted", !r$accepted && isFALSE(r$matches_expected))
  rd2 <- function(p, k) { x <- rd(p, k); x$data$v <- x$data$v * 2; x }; r <- check_reader_samples(d, rd2, update = TRUE)
  check("a result saved again after a reader change is not accepted until checked", is.na(r$matches_expected) && !r$accepted)
  r <- check_reader_samples(d, rd, update = TRUE)
  ref <- function(...) fwrite(data.table(file = "fake__a.csv", ...), file.path(d, "reference.csv"))
  ref(what = c("rows", "first_time", "last_time", "col:v@2"), value = c("2", "2024-01-02 03:04:05", "2024-01-02 04:04:05", "2.5000000001"), source = "raw file")
  check("reference values that match give reference_ok TRUE (times as text, numbers within 1e-6)", isTRUE(check_reader_samples(d, rd, update = FALSE)$reference_ok))
  ref(what = c("rows", "col:v@2"), value = c("2", "2.6"), source = "raw file")
  check("a wrong reference value gives reference_ok FALSE", isFALSE(check_reader_samples(d, rd, update = FALSE)$reference_ok))
  ref(what = "col:nope@1", value = "1", source = "raw file")
  check("a reference to a column the reader does not make gives reference_ok FALSE", isFALSE(check_reader_samples(d, rd, update = FALSE)$reference_ok)) })

cat("one click, one download (shell.R)\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "shell.R"), local = TRUE)
  sent <- character(); made <- 0L
  srv <- function(input, output, session) {
    session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
    output$dl <- downloadHandler(function() "x.csv", function(file) { made <<- made + 1L; writeLines("a", file) })
    observeEvent(input$go, once_done("go")) }
  testServer(srv, { f <- output$dl; session$setInputs(go = 1)
    check("the download is made once per request, and the window is told when it is made", file.exists(f) && made == 1L && "ovid-dl-done" %in% sent)
    check("a d-once button is turned back on when its action ends", "ovid-once-done" %in% sent) }) })

cat("the Convert page (convert_page.R)\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "convert_page.R"), local = TRUE)
  txt <- function(o) gsub("&#39;", "'", gsub("&quot;", "\"", as.character(o$html)))
  testServer(convert_server, {
    session$setInputs(cv_value = 1, cv_from = "psi", cv_to = "kPa")
    check("1 psi to kPa is 6.894757", grepl("1 psi = 6.894757 kPa", txt(output$cv_unit_out), fixed = TRUE))
    session$setInputs(cv_to = "m")
    check("two kinds of unit give the message", grepl("Pick two units of the same kind", txt(output$cv_unit_out)))
    session$setInputs(cv_mode = "ll2utm", cv_lat = "60.1031", cv_lon = "-120.1082")
    o <- txt(output$cv_coord_out)
    check("lat/long to UTM: 60.1031, -120.1082 is zone 10N E 660761.42 N 6666411.46, with both forms",
          grepl("Zone 10N", o) && grepl("E 660761.42", o) && grepl("N 6666411.46", o) && grepl("Decimal", o) && grepl("DMS", o))
    session$setInputs(cv_mode = "utm2ll", cv_zone = "10N", cv_e = 660761.42, cv_n = 6666411.46)
    check("UTM to lat/long comes back to 60.103100, -120.108200", grepl("60.103100, -120.108200", txt(output$cv_coord_out), fixed = TRUE))
    session$setInputs(cv_mode = "dms", cv_lat = "60 6 11 N", cv_lon = "120 6 29.5 W")
    o <- txt(output$cv_coord_out)
    check("DMS typed in shows decimal and DMS", grepl("60.103056, -120.108194", o, fixed = TRUE) && grepl("60° 6' 11.0\" N", o, fixed = TRUE))
    session$setInputs(cv_lat = "95")
    check("latitude 95 gives the range message", grepl("Latitude must be within", txt(output$cv_coord_out)))
    session$setInputs(cv_mode = "utm2ll", cv_zone = "99")
    check("zone 99 gives the zone message", grepl("Type a zone \\(1 to 60\\), easting and northing", txt(output$cv_coord_out)))
  }) })
cat("\nthe shared time-series plot (tsview.R)\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "tsview.R"), local = TRUE)
  sent <- list(); s <- list(sendCustomMessage = function(type, msg) sent[[length(sent) + 1]] <<- msg)
  t <- as.POSIXct("2022-01-01", tz = "UTC") + 1800 * 0:9
  ts_view_send(s, "p", t, list(list(name = "a", v = 1:10), list(name = "b", v = 11:20)), same_scale = TRUE)
  ts_view_send(s, "p", t, list(list(name = "a", v = 1:10)), focus = t[5])
  check("same_scale reaches the browser, and is off unless asked for", isTRUE(sent[[1]]$same) && identical(sent[[2]]$same, FALSE))
  check("a focus time is sent as seconds", identical(sent[[2]]$focus, as.numeric(t[5])))
  j <- paste(readLines(file.path(CORE_DIR, "www", "tsview.js"), warn = FALSE), collapse = "\n")
  check("the plot reports the selected stretch as <id>_sel and opens the same data at a new focus",
        grepl("Shiny.setInputValue(this.id + '_sel'", j, fixed = TRUE) && grepl("else if (m.focus != null)", j, fixed = TRUE) && grepl("if (d.same)", j, fixed = TRUE))
  check("drag on the plot selects, the time axis and Space move, and Back returns to the last view (plot standards A11)",
        grepl("!SPACE && !this.onAxis(this.pos(e))", j, fixed = TRUE) && grepl("P.near = function", j, fixed = TRUE) &&
        grepl("data-tsv-go=\"selzoom\"", j, fixed = TRUE) && grepl("P.goBack = function", j, fixed = TRUE))
  ts_view_send(s, "p", t, list(list(name = "a", v = 1:10)), events = data.frame(t = t[3], label = "Field visit", note = "tape 0.51 m"),
               sources = data.frame(from = t[c(6, 1)], label = c("Logger B", "Logger A")), title = "Level", site = "Site", file = "wlr_Site_level")
  m <- sent[[length(sent)]]
  check("events, sources and the save names reach the browser, sources in time order",
        identical(m$events[[1]]$label, "Field visit") && identical(m$events[[1]]$t, as.numeric(t[3])) &&
        identical(vapply(m$sources, `[[`, "", "label"), c("Logger A", "Logger B")) && identical(m$file, "wlr_Site_level"))
  check("the plot draws events, shares one cursor, saves images at 85 mm, 180 mm and slide size and saves its data, and has keys (standards A10, A11)",
        grepl("P.saveImage = function", j, fixed = TRUE) && grepl("'85': {w: 340", j, fixed = TRUE) && grepl("P.saveData = function", j, fixed = TRUE) &&
        grepl("function cursor(src, t)", j, fixed = TRUE) && grepl("P.key = function", j, fixed = TRUE) && grepl("d.events || []", j, fixed = TRUE))
  # edits from the plot (WLR and GT Explore): panels shared by several series, dots, shaded spans, page actions, Done with Undo
  ts_view_send(s, "p", t, list(list(name = "0.05 m", key = "0.05", v = 1:10, panel = "all", col = "#d08770", plab = "Temperature, every depth",
                                    dots = list(list(t = t[c(4, 2)], v = c(9, 8), kind = "removed"), list(t = numeric(), v = numeric(), kind = "flagged"))),
                               list(name = "0.5 m", key = "0.5", v = 11:20, panel = "all")),
               spans = data.frame(t0 = t[2], t1 = t[3], label = "out of the water"),
               actions = list(list(id = "box", label = "Remove the points in the band", band = TRUE)), ask = list(choices = c("retrieval", "other")))
  m <- sent[[length(sent)]]
  check("series name their panel and colour; dots go in time order and empty ones are dropped; spans, actions and the form reach the browser",
        identical(m$series[[1]]$panel, "all") && identical(m$series[[1]]$col, "#d08770") && length(m$series[[1]]$dots) == 1L &&
        identical(as.numeric(m$series[[1]]$dots[[1]]$t), as.numeric(t[c(2, 4)])) && identical(as.numeric(m$series[[1]]$dots[[1]]$v), c(8, 9)) &&
        identical(m$spans[[1]]$label, "out of the water") && identical(m$actions[[1]]$id, "box") && identical(m$ask$choices, c("retrieval", "other")))
  ss <- list(sendCustomMessage = function(type, msg) sent[[length(sent) + 1]] <<- c(type = type, msg), userData = new.env())
  ts_view_done(ss, "p", "Removal added."); d1 <- sent[[length(sent)]]
  ss$userData$ovid_undo <- list(at = Sys.time(), file = "manual_removals.csv", fn = function() TRUE); ts_view_done(ss, "p", "Removal added."); d2 <- sent[[length(sent)]]
  check("Done offers Undo only while the set-up table kept the version before", identical(d1$type, "tsv-done") && identical(d1$undo, FALSE) && isTRUE(d2$undo))
  check("the plot narrows a selection to a value band on a panel's value axis and sends page actions as <id>_act, with Undo as <id>_undo",
        grepl("P.bandDrag = function", j, fixed = TRUE) && grepl("Shiny.setInputValue(this.id + '_act'", j, fixed = TRUE) && grepl("el.id + '_undo'", j, fixed = TRUE) &&
        grepl("m.pn = pn", j, fixed = TRUE) && grepl("d.spans.forEach", j, fixed = TRUE)) })

if (requireNamespace("DT", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "table.R"), local = TRUE)   # the core table (plot and table standards A9)
  fmt_ts <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"); ovid_colnames <- function(n) n
  d <- data.frame(time = as.POSIXct("2024-07-01", tz = "UTC") + 1800 * 0:2, level = c(0.5, NA, 0.7), status = c("ok", "flagged", "ok"))
  w <- ovid_dt(d, limits = list(level = c(max = 0.65), nothere = c(min = 0)))
  o <- w$x$options$ovid
  check("ovid_dt tells the browser each column's kind, the values to tick and the quality limits",
        identical(unlist(o$types), c("time", "num", "chr")) && identical(unlist(o$levels$status), c("flagged", "ok")) &&
        identical(names(o$limits), "level") && identical(o$limits$level$max, 0.65))
  check("half-hourly times are shown without seconds", identical(w$x$data$time[1], "2024-07-01 00:00"))
  check("values, blocks and rows are selected the ovid way unless the page picks rows",
        isTRUE(o$cells) && identical(w$x$selection$mode, "none") && grepl("d-cells", w$x$container) &&
        isFALSE(ovid_dt(d, selection = "single")$x$options$ovid$cells))
  j <- paste(readLines(file.path(CORE_DIR, "www", "table.js"), warn = FALSE), collapse = "\n")
  check("a header click never sorts: the column button sorts and filters, and widths and hidden columns are kept",
        grepl("th.off('click.DT keypress.DT selectstart.DT')", j, fixed = TRUE) && grepl("data-o=\"desc\"", j, fixed = TRUE) &&
        grepl("'ovid-tbl:'", j, fixed = TRUE) && grepl("T.view.hid", j, fixed = TRUE)) })

cat("corrections applied (applied.R)\n")
local({ for (.f in c("periods", "corrections", "applied")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  pd <- tempfile("applied_"); on.exit(unlink(pd, recursive = TRUE)); ad <- file.path(pd, "output", "audit"); dir.create(ad, recursive = TRUE); dir.create(file.path(pd, "config"))
  fwrite(data.table(target = c("A", "B", "C"), parameter = c("temp", "temp", ""), from = c("2024-06-02", "2023-09-21", "2024-04-10"), to = c("2024-06-05", "2024-09-21", "2024-05-01"),
                    action = c("remove", "offset", "flag"), value = c("", "0.12", ""), on = c("", "", "off"), note = c("out of hole", "", ""), author = "", added = ""), file.path(pd, "config", PERIOD_FILE))
  dir.create(file.path(ad, "detail")); audit_reset(file.path(ad, "detail")); AUDIT$run_id <- "20261010T031200"
  audit_add("period", "period_offset", "values", 40L, reason = paste0("Offset 0.12 from a to b (row 2 of ", PERIOD_FILE, ")"))
  audit_add("qc", "manual", "values", 4L, reason = paste0("out of hole (row 1 of ", PERIOD_FILE, ")"))   # a removal applied with the quality rules
  audit_add("qc", "range_max", "values", 7L, reason = "above the limit"); audit_add("stitch", "stray_record", "row", 3L, reason = "out of order")
  audit_flush("t"); fwrite(rbindlist(AUDIT$index), file.path(ad, "audit_index.csv"))
  fwrite(data.table(check = c("spike", "spike"), records = c(2, 3), detail = c("", "")), file.path(ad, "flags.csv"))
  corr <- list(list(id = "stray_records", rules = "stray_record", does = "removes", setting = "drop_stray_records", what = "Records out of time order are removed."),
               list(id = "gap_fill", does = "fills", setting = "fill_gaps", default = FALSE, what = "Short gaps are filled."),
               list(id = "zone", does = "changes", setting = "", what = "Time stamps are moved to the base zone."),
               list(id = "depths", does = "fills", unit = "sensors", setting = "", what = "Sensors with no depth are given one."))
  a <- applied_write(list(project_dir = pd), corr, counts = list(zone = 12, depths = 2))
  g <- function(k) a[group == k]
  check("a correction that is on is listed with the values its audit rules removed; one that is off is not",
        nrow(g("On by default")) == 3 && g("On by default")$n[1] == 3 && g("On by default")$item[1] == "Records out of time order are removed")
  check("a correction with no audit rule takes the count the pipeline gives it", g("On by default")$n[2] == 12)
  check("a count in another unit says so and stays out of the totals", g("On by default")$n[3] == 2 && g("On by default")$does[3] == "sensors filled")
  check("period rows that are on are listed with what they did, by row, whatever rule wrote the lines; a row the run wrote nothing for counts 0",
        nrow(g("Corrections over a period")) == 2 && g("Corrections over a period")$item[2] == "B temp: Offset 0.12, 2023-09-21 to 2024-09-21" &&
        g("Corrections over a period")$n[2] == 40 && g("Corrections over a period")$n[1] == 4 && g("Corrections over a period")$detail[1] == "row 1: out of hole")
  check("quality rules: removals from the audit index, flags from flags.csv",
        identical(g("Quality rules and checks")$item, c("Range max", "Spike")) && identical(g("Quality rules and checks")$n, c(7, 5)))
  check("totals: corrections listed, values removed (offsets are not removals), changed and flagged",
        identical(sapply(c("corrections", "removed", "changed", "flagged"), function(k) applied_total(a, k), USE.NAMES = FALSE), c(7, 14, 52, 5)))
  check("the list is written to the audit folder and copied into an export", file.exists(file.path(ad, APPLIED_FILE)) &&
        isTRUE(applied_export(pd, pd)) && nrow(applied_read(pd)) == nrow(a))
  fwrite(data.table(target = c("A", "B", "D"), parameter = "temp", from = "", to = "", action = "remove", value = "", on = c("off", "off", ""), note = "", author = "", added = ""), file.path(pd, "config", PERIOD_FILE))
  check("a period row the run wrote nothing for counts 0", applied_write(list(project_dir = pd), corr)[group == "Corrections over a period", n] == 0) })

local({   # yes/no columns, the dataset card and NetCDF import (14 Oct)
  check("yes/no spellings are read in any case; other text is not Yes or No",
        identical(yesno_value(c("YES", "n", "True", "0", "on", "maybe", "")), c(TRUE, FALSE, TRUE, FALSE, TRUE, NA, NA)))
  d <- data.frame(enabled = c("yes", "FALSE", "", "x"), notes = "a", stringsAsFactors = FALSE)
  check("yes/no columns show as Yes/No and are written TRUE/FALSE; blanks and other text stay",
        identical(yesno_as(d, "any.csv")$enabled, c("Yes", "No", "", "x")) && identical(yesno_as(yesno_as(d, "any.csv"), "any.csv", shown = FALSE)$enabled, c("TRUE", "FALSE", "", "x")))
  check("a yes/no cell with other text is an error", any(table_check(d, table_rules(names(d)))$problem == "'x' is not Yes or No"))
  for (.f in c("qc", "standards")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  check("processing levels follow the stage of correction (L0 raw to L4 derived)",
        identical(c(proc_level(4L), proc_level(c(0L, 7L)), proc_level(c(0L, 2L)), proc_level(c(0L, 2L), reviewed = TRUE), proc_level(c(0L, 5L)),
                    proc_level(c(0L, 6L)), proc_level(0L, approved = TRUE), proc_level(0L, derived = TRUE)), c("L0", "L1A", "L1B", "L2", "L2", "L3", "L3", "L4")) &&
        proc_level_label("L1B") == "L1B flagged (provisional)" && proc_level_label("L0") == "L0 raw")
  pd <- tempfile("ovid_ds_"); dir.create(pd)
  dataset_save(pd, list(title = "Peat plateau study", creator = "M", license = "CC-BY-4.0", institution = ""))
  a <- acdd_atts("t", "What the file holds.", "id", project_dir = pd)
  check("the dataset card goes into the NetCDF attributes; blank fields are left out",
        identical(a$project, "Peat plateau study") && identical(a$creator_name, "M") && identical(a$license, "CC-BY-4.0") && is.null(a$institution) && identical(a$summary, "What the file holds."))
  if (requireNamespace("ncdf4", quietly = TRUE)) {
    f <- tempfile(fileext = ".nc"); t <- as.numeric(as.POSIXct("2026-06-01", tz = "UTC")) + c(0, 1800, 3600)
    nc_write(f, c(time = 3L, name_strlen = 64L), c(list(
        list(name = "time", dims = "time", data = t, atts = list(standard_name = "time", units = "seconds since 1970-01-01 00:00:00", axis = "T")),
        list(name = "air_temp", dims = "time", data = c(1.5, NA, 2.5), atts = list(units = "degC", standard_name = "air_temperature")),
        list(name = "air_temp_qc", dims = "time", data = nc_byte(c(1, 9, 3)), atts = cf_qc_atts("air_temp"))),
      nc_station_vars("A / Table1", 60.1, -121.3)), acdd_atts("t", "s", "id", t, 60.1, -121.3, project_dir = pd))
    x <- nc_import(f)
    check("an exported NetCDF file reads back: station, UTC times, values, gaps, QC codes, units and the file's attributes",
          nrow(x) == 3 && x$station[1] == "A / Table1" && format(x$time[2], "%H:%M", tz = "UTC") == "00:30" && is.na(x$value[2]) && x$value[3] == 2.5 &&
          identical(x$qc[c(1, 3)], c(1L, 3L)) && x$units[1] == "degC" && identical(attr(x, "atts")$license, "CC-BY-4.0"))
  } })

local({   # not deployed: the time between a place's deployments (deployments.R absent_spans)
  t <- as.POSIXct(c("2024-06-01", "2024-09-14", "2024-10-02", "2025-09-10", "2025-08-01"), tz = "UTC")
  g <- absent_spans(t[c(3, 1)], t[c(4, 2)], c("B", "A"))
  check("the gap between two deployments is one absent span, in time order, named by both loggers",
        nrow(g) == 1 && g$t0 == as.numeric(t[2]) && g$t1 == as.numeric(t[3]) && g$kind == "absent" && grepl("(18 days), between A and B", g$label, fixed = TRUE))
  check("overlapping or single deployments leave no span", !nrow(absent_spans(t[c(1, 5)], t[c(4, 4)])) && !nrow(absent_spans(t[1], t[2]))) })

cat("say(): one, in core\n")
local({ source(file.path(CORE_DIR, "cache.R"), local = TRUE)
  repo <- dirname(CORE_DIR)
  own <- unlist(lapply(c("CS", "WLR", "GT", "GS", "RS"), function(a) if ("say" %in% core_shadows(app_code_files(file.path(repo, a)))) a))
  check("no app defines its own say() (each uses core's, with its LOG and SAY_STEPS)", !length(own))
  lg <- new.env(); lg$lines <- character()
  out <- capture.output(say("[2/6] ", "reading", log = lg, steps = 6), say("plain", log = NULL, steps = 0))
  check("say() prints, adds the message to the log it is given, and with steps but no Shiny session moves nothing",
        identical(lg$lines, "[2/6] reading") && length(out) == 2 && grepl("plain", out[2], fixed = TRUE))
  had <- exists("LOG", envir = globalenv(), inherits = FALSE)
  out <- capture.output(say("no log"))
  assign("LOG", lg, envir = globalenv())
  capture.output(say("app log"))
  if (!had) rm("LOG", envir = globalenv())
  check("by default say() writes to the app's LOG when there is one, and only prints when there is none",
        !had && identical(out, "no log") && identical(lg$lines, c("[2/6] reading", "app log"))) })

cat("clock corrections (time_corrections.R), shared by CS, WLR and GT\n")
local({ for (.f in c("timestamps", "time_corrections")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  say <- function(...) invisible(); audit_reset()
  t0 <- as.POSIXct("2025-06-01 00:00", tz = "UTC")
  one <- function() data.table(logger_id = "123", TIMESTAMP = t0 + 0:10 * 3600, source_file = rep(c("a.csv", "b.csv"), c(5, 6)))
  wlr <- data.table(serial = "123", start = "2025-06-01 02:00", end = "2025-06-01 04:00", shift_minutes = "30", reason = "fast", author = "t", mode = "")
  gt <- wlr[, .(serial, start, end, shift_minutes, reason)]
  cs <- data.table(logger_id = "123", table = "", source_file = "", start = wlr$start, end = wlr$end, action = "shift", shift_minutes = "30", reason = "fast", author = "t")
  w <- apply_time_corrections(one(), wlr, 1L, dedupe = TRUE); g <- apply_time_corrections(one(), gt, 1L, audit = FALSE); c1 <- apply_time_corrections(one(), cs)
  check("the same correction moves the same records the same way, whatever the app's table columns",
        identical(sort(w$TIMESTAMP), sort(g$TIMESTAMP)) && identical(g$TIMESTAMP, c1$TIMESTAMP) && attr(g, "shifted") == 3L && g$TIMESTAMP[3] == t0 + 2.5 * 3600)
  dr <- apply_time_corrections(one(), wlr[, `:=`(start = "2025-06-01 00:00", end = "2025-06-01 10:00", shift_minutes = "-10", mode = "drift")], 1L)
  check("a drift is spread over the span: none at its start, all of it at its end",
        dr$TIMESTAMP[1] == t0 && dr$TIMESTAMP[11] == t0 + 10 * 3600 - 600 && dr$TIMESTAMP[6] == t0 + 5 * 3600 - 300)
  cl <- apply_time_corrections(one(), data.table(serial = "123", start = "2025-06-01 02:00", end = "2025-06-01 02:00", shift_minutes = "60", reason = ""), 1L, dedupe = TRUE)
  check("with dedupe a record moved onto another's time is dropped and the rest are in time order", nrow(cl) == 10 && !is.unsorted(cl$TIMESTAMP))
  long <- one()[rep(1:11, each = 2)]
  check("without dedupe two channels at one time both stay (GT's long table)", nrow(apply_time_corrections(long, gt, 1L, audit = FALSE)) == 22)
  rm1 <- apply_time_corrections(one(), cs[, `:=`(action = "remove", source_file = "a.csv")])
  check("action remove drops the records, and a source_file limits the row to that file", nrow(rm1) == 8 && !any(rm1$TIMESTAMP %in% (t0 + 2:4 * 3600)))
  np <- length(AUDIT$problems)
  bad <- apply_time_corrections(one(), cs[, `:=`(action = "shift", source_file = "", shift_minutes = "x")])
  bad2 <- apply_time_corrections(one(), cs[, `:=`(shift_minutes = "30", start = "June-ish")])
  check("a row whose minutes or dates are not readable is listed as a problem and moves nothing",
        length(AUDIT$problems) == np + 2 && identical(bad$TIMESTAMP, one()$TIMESTAMP) && identical(bad2$TIMESTAMP, one()$TIMESTAMP))
  a <- audit_table()
  check("a shift is audited per raw file, as a change of TIMESTAMP (not as records dropped)",
        nrow(a[rule == "clock_fix_shifted" & level == "change" & column == "TIMESTAMP"]) >= 2 && nrow(a[rule == "clock_fix_drift"]) == 2) })

cat("HOBOware CSV records and events (logger_files.R), shared by WLR and GT\n")
local({ source(file.path(CORE_DIR, "logger_files.R"), local = TRUE)
  repo <- dirname(CORE_DIR)
  one <- function(f) { a <- read_lines_any(f); a <- a[nzchar(trim(a))]                      # GT reads lines this way
    b <- strsplit(gsub("\r", "", rawToChar(readBin(f, "raw", file.size(f))), fixed = TRUE), "\n", fixed = TRUE)[[1]]   # WLR keeps the bytes as they are
    ra <- hobo_csv_rows(a, hobo_csv_head(a)); rb <- hobo_csv_rows(b, hobo_csv_head(b)); h <- hobo_csv_head(a)
    da <- fread(text = ra$lines, header = FALSE, sep = h$sep, colClasses = "character", fill = TRUE, na.strings = NULL)
    db <- fread(text = rb$lines, header = FALSE, sep = h$sep, colClasses = "character", fill = TRUE, na.strings = c("", "NA"))
    ev <- which(seq_along(h$header) > h$dcol & !grepl("^(Temp|Abs Pres)", h$header)); ts <- parse_dt(da[[h$dcol]])
    list(same_rows = identical(fix_enc(ra$lines), fix_enc(rb$lines)) && is.null(ra$header_change), n = length(ra$lines),
         ea = hobo_csv_events(da, ev, ts, h$header), eb = hobo_csv_events(db, ev, ts, h$header), cut = ends_cut(f)) }
  w <- one(file.path(repo, "WLR", "tests", "samples", "hobo_csv__10000005_SiteA_2024.csv"))
  g <- one(file.path(repo, "GT", "tests", "samples", "hobo_csv__1000004_SiteA20240921.csv"))
  check("WLR's and GT's HOBO samples give the same record lines whichever way the app reads the file",
        w$same_rows && g$same_rows && w$n > 0 && g$n > 0)
  check("... and the same events, named without the logger's serial", identical(w$ea, w$eb) && nrow(w$ea) > 0 && !any(grepl("S/N", w$ea$event)) &&
          identical(g$ea, g$eb))
  check("neither sample ends inside a row", !w$cut && !g$cut)
  j <- c("\"Plot Title: X\"", "\"#\",\"Date Time, GMT-07:00\",\"Temp, \u00b0C\"", "1,09/27/23 03:00:00 PM,1.5", "", "\"#\",\"Date Time, GMT-07:00\",\"Temp, \u00b0C\"",
         "2,09/27/23 03:30:00 PM,1.6", "\"#\",\"Date Time, GMT-07:00\",\"RH, %\"", "3,09/27/23 04:00:00 PM,80", "4,09/27/23 04:30:00 PM,81")
  r <- hobo_csv_rows(j, hobo_csv_head(j))
  check("a blank line and a repeated heading are left out; a heading with other columns ends the records and is reported",
        length(r$lines) == 2 && identical(r$header_change, list(line = 7L, rows = 2L)))
  check("... or, when the app asks, the rows after it are kept",
        length(hobo_csv_rows(j, hobo_csv_head(j), stop_at_change = FALSE)$lines) == 4)
  cf <- tempfile(fileext = ".csv"); writeBin(charToRaw("a,b\n1,2"), cf)
  check("a file that ends inside a row is found", ends_cut(cf) && !nrow(hobo_csv_events(data.table(), integer(), NULL, character()))) })

cat("a set-up table that cannot be read is reported, not taken as empty (CONTRIBUTING rule 13)\n")
local({ for (.f in c("periods", "corrections")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  say <- function(...) invisible()
  bad <- file.path(tempfile("cfg"), "period_corrections.csv"); dir.create(bad, recursive = TRUE)   # a folder where the table should be: read_cfg() fails
  n0 <- length(AUDIT$problems)
  r <- period_read(bad)
  pr <- rbindlist(AUDIT$problems[-seq_len(n0)])
  check("period corrections that cannot be read: none applied, and the table is named on the problem list",
        !nrow(r$rows) && nrow(pr) >= 1 && any(pr$where == "period_corrections.csv"))
  n1 <- length(AUDIT$problems)
  lg <- corrections_log(list(), list(list(id = "x", what = "x", on = function(cfg) stop("no such setting"))))
  check("a correction whose on/off test fails is listed as off and the failure is on the problem list",
        length(AUDIT$problems) > n1) })


# Item 4 colours: every colour an app draws comes from its palette (app_palette(), core/theme.R), except the named
# scientific scales and fixed values listed here with their reason. A quoted hex colour or rgba() anywhere else fails.
local({ source(file.path(CORE_DIR, "theme.R"), local = TRUE)
  n <- nord_palette()
  check("nord_palette() gives WLR's Nord roles from OVID_SCHEMES$Nord", n$bg == "#2E3440" && n$fg == "#ECEFF4" && n$deep == "#5E81AC" &&
        n$orange == "#D08770" && n$bg_hard == "#242933" && n$gray == "#7B88A1" && identical(n$frost, n$accent))
  check("col_rgba() writes a colour at an opacity", col_rgba("#1F1F28", 0.85) == "rgba(31,31,40,0.85)")
  allowed <- c(
    "GS/R/plots.R" = "c(\"#2c7bb6\", \"#abd9e9\"", "GS/R/views.R" = "Spectral = c(", "GS/pages/fct_stack.R" = "c(\"#2c7bb6\", \"#abd9e9\"",   # Spectral, Viridis
    "GS/pages/fct_stack.R" = "#2166ac", "GS/pages/fct_workbench.R" = "#2166ac",                        # RdBu change in resistivity
    "GS/pages/fct_workbench.R" = "ELECTRODE_COL", "GS/R/gpr.R" = "GPR_SCALES",                         # Spectral ends; Grey, Blue-white-red
    "GS/R/maps.R" = "MAP_LABEL_COL <-",                                                                # white on satellite imagery (M)
    "GS/pages/mod_gpr_map.R" = "line = list(color = \"#ffffff\"")                                     # cursor on the radargram image
  apps <- file.path(dirname(CORE_DIR), c("CS", "WLR", "GT", "GS", "RS"))
  files <- unlist(lapply(apps, list.files, pattern = "[.]R$", recursive = TRUE, full.names = TRUE))
  files <- files[!grepl("/tests/", files)]
  bad <- character()
  for (f in files) { rel <- sub(paste0("^", dirname(CORE_DIR), "/"), "", f); ln <- readLines(f, warn = FALSE)
    hit <- grep("\"#[0-9A-Fa-f]{6}\"|\"rgba\\([0-9]", ln)
    ok <- vapply(hit, function(i) any(vapply(allowed[names(allowed) == rel], function(a) grepl(a, ln[i], fixed = TRUE), TRUE)) ||
                                    grepl("\"rgba(0,0,0,0)\"", ln[i], fixed = TRUE), TRUE)
    bad <- c(bad, sprintf("%s:%d", rel, hit[!ok])) }
  if (length(bad)) cat("    colours outside the palette:", paste(bad, collapse = ", "), "\n")
  check("apps draw no hex or rgba colour outside their palette, except the named scientific scales", !length(bad)) })

cat("finding the core\n")
local({
  root <- dirname(CORE_DIR)
  apps <- c("CS", "WLR", "GT", "GS", "RS")
  files <- c(file.path(root, apps, "launcher", "run_app.R"),
             file.path(root, apps, paste0(tolower(apps), "_pipeline.R")))
  core_line <- function(f) paste(grep("CORE_DIR <- local", readLines(f, warn = FALSE), value = TRUE), collapse = "")
  look <- vapply(files, core_line, "")
  check("every launcher and pipeline looks for the core in OVID_CORE, core/ and ../core only, never on the Desktop",
        all(nzchar(look)) && !any(grepl("Desktop", look)) && all(grepl("OVID_CORE", look)))
  all_lines <- unlist(lapply(files, readLines, warn = FALSE))
  check("the not-found message says to keep the app beside core/ rather than naming a Desktop folder",
        !any(grepl("~/Desktop/Ovid([^_]|$)", all_lines)))
})

cat("default folders\n")
local({
  root <- dirname(CORE_DIR)
  defaults <- function(app) { f <- file.path(root, app, paste0(tolower(app), "_pipeline.R"))
    grep("(raw_dirs|metadata_dir|project_dir)\\s*(=|<-)", readLines(f, warn = FALSE), value = TRUE) }
  look <- unlist(lapply(c("CS", "WLR", "GT", "GS", "RS"), defaults)); dirs <- unlist(regmatches(look, gregexpr('"~/[^"]*"', look)))
  check("every app's default folders are under ~/Projects/Ovid/Projects", length(dirs) >= 5 && all(startsWith(dirs, '"~/Projects/Ovid/Projects/')))   # 5: GT has no default metadata folder (none unless set)
  check("projects go in ~/Projects/Ovid/Projects/<app> when none is set", identical(ovid_projects_home("RS"), "~/Projects/Ovid/Projects/RS"))
})

cat("the Precipitation switch (tsview.js)\n")
local({ js <- paste(readLines(file.path(CORE_DIR, "www", "tsview.js"), warn = FALSE), collapse = "\n")
  check("the Precipitation switch is hidden when no plot has precipitation to draw (it showed On and drew nothing)",
        grepl("data-tsv-opt=\"bars\"", js, fixed = TRUE) && grepl("l.hidden = !anyBars", js, fixed = TRUE)) })

cat("records stamped at the end of their interval in the chart's daily to annual views (tsview.js, stamp_end)\n")
if (requireNamespace("V8", quietly = TRUE) && requireNamespace("shiny", quietly = TRUE)) local({
  suppressMessages(library(shiny))
  source(file.path(CORE_DIR, "tsview.R"), local = TRUE)
  js <- paste(readLines(file.path(CORE_DIR, "www", "tsview.js"), warn = FALSE), collapse = "\n")
  part <- function(rx) regmatches(js, regexpr(rx, js, perl = TRUE))
  cx <- V8::v8()
  cx$eval("var DAY = 86400, O = {};")
  cx$eval(part("var MIN = [^;]*;"))
  cx$eval(part("(?s)function bkey\\(.*?(?=\n\n  function Plot\\()"))
  # what the chart draws for a series at one setting of the view bar
  view <- function(agg, t, v, stamp_end) {
    cx$assign("s", list(t = as.numeric(t), v = v))
    cx$eval(sprintf("O.agg = '%s'; var r = agg({step: 1800, d: {stamp_end: %s}}, s, 'v');", agg, tolower(stamp_end)))
    cx$get("r")
  }
  midnight <- as.numeric(as.POSIXct("2022-12-31", tz = "UTC"))
  t <- midnight + 1800 * (1:96)                                          # 31 December 00:30 to 2 January 00:00
  v <- rep(c(1, 3), each = 48)
  days <- view("daily", t, v, TRUE)
  check("two full days of half hours are two full days, the record stamped 00:00 with the day that just ended",
        identical(as.numeric(days$t), midnight + 43200 + c(0, 86400)) && identical(as.numeric(days$v), c(1, 3)) &&
          all(days$ok))
  check("the month and the year end with it too",
        identical(as.numeric(view("monthly", t, v, TRUE)$v), c(1, 3)) &&
          identical(as.numeric(view("annual", t, v, TRUE)$v), c(1, 3)))
  plain <- view("daily", t, v, FALSE)
  check("without the rule (WLR and GT) a record counts for the date it shows, as before",
        length(plain$t) == 3 && identical(plain$ok, c(TRUE, TRUE, FALSE)) &&
          isTRUE(all.equal(plain$v, c(1, 142 / 48, 3))))
  check("the hourly view is the same with and without the rule",
        identical(view("hourly", t, v, TRUE), view("hourly", t, v, FALSE)))

  # the first and last day of the view, as its heading, its caption and its file names give them
  cx$eval("var P = {};")
  cx$eval(part("(?s)P\\.days = function.*?\n  };"))
  days_of <- function(from, to, first, stamp_end) {
    cx$eval(sprintf("P.d = {stamp_end: %s};", tolower(stamp_end)))
    cx$eval(sprintf("P.win = function(){ return [%f, %f]; };", from, to))
    cx$eval(sprintf("P.rng = function(){ return [%f, %f]; };", first, to))
    format(as.POSIXct(cx$get("P.days()"), origin = "1970-01-01", tz = "UTC"), "%d %b")
  }
  day <- 86400
  check("a view that ends with the record stamped 00:00 ends with the day before",
        identical(days_of(midnight + 1800, midnight + 2 * day, midnight + 1800, TRUE), c("31 Dec", "01 Jan")))
  check("so a daily table is headed by the days it describes, and a week chosen in the bar by seven days",
        identical(days_of(midnight + day, midnight + 3 * day, midnight + day, TRUE), c("31 Dec", "02 Jan")) &&
          identical(days_of(midnight, midnight + 7 * day, midnight - 30 * day, TRUE), c("31 Dec", "06 Jan")))
  check("without the rule the dates are those of the records",
        identical(days_of(midnight + day, midnight + 3 * day, midnight + day, FALSE), c("01 Jan", "03 Jan")))
  check("the heading, the caption and the file names take their dates from there",
        lengths(regmatches(js, gregexpr("this.days()", js, fixed = TRUE))) == 3 &&
          !grepl("fd(v0)", js, fixed = TRUE) && !grepl("ft(w[0]).slice", js, fixed = TRUE))

  sent <- NULL
  session <- list(sendCustomMessage = function(type, msg) sent <<- msg)
  utc <- as.POSIXct(t, origin = "1970-01-01", tz = "UTC")
  ts_view_send(session, "p", utc, list(list(name = "a", v = v)), stamp_end = TRUE)
  on <- sent$stamp_end
  ts_view_send(session, "p", utc, list(list(name = "a", v = v)))
  check("the page says when its records are stamped so; off unless it does",
        isTRUE(on) && identical(sent$stamp_end, FALSE))
  TSV_MAX_POINTS <- 200                                    # so 288 ten-minute records are sent as half-hour totals
  ten <- as.POSIXct(midnight + 600 * (1:288), origin = "1970-01-01", tz = "UTC")
  ts_view_send(session, "p", ten, list(list(name = "rain", v = rep(c(1, 0), each = 144), sum = TRUE)), stamp_end = TRUE)
  half <- sent$series[[1]]
  check("records too many to send are put in their day before they are sent, and the browser does not move them again",
        sent$binned && identical(sent$stamp_end, FALSE) && length(half$t) == 96 &&
          identical(as.numeric(tapply(half$v, floor(half$t / 86400), sum)), c(144, 0)))
})

cat("the tabs layout: one bar, pages on the left (shell.R)\n")
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); for (.f in c("theme", "shell", "flow")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  h <- as.character(ovid_page("CS", olive_crt_palette(), layout = "tabs", settings = "Settings", strip = span("strip"), strip_on = c("Explore", "Home"),
    ovid_stage(1, "Set up"), ovid_tool("Project", n = 1), ovid_stage(2, "Assess"), ovid_tool("Plot", value = "Explore"),
    "More", ovid_tool("Home"), ovid_tool("Settings", rail = FALSE)))
  n <- function(p) lengths(regmatches(h, gregexpr(p, h)))
  check("the stages are buttons on the top bar, the first lit by the script", n("class=\"d-stage-btn\"") == 2 && grepl("aria-label=\"Stages\"", h))
  check("each stage lists its pages on the left, only the first shown; the pages after More are folded at the bottom",
        n("class=\"d-pg-grp\"") == 2 && n("d-pg-grp\" data-stage=\"2\"[^>]*hidden") == 1 && grepl("<details class=\"d-pg-more\">", h) && n("class=\"d-rail-link") == 3)
  check("the page links keep data-ovid-go (the click-through, Go to and links in pages use it)", all(sapply(c("Project", "Explore", "Home"), function(v) grepl(sprintf("d-rail-link[^>]*data-ovid-go=\"%s\"", v), h))))
  check("Go to is on the bar and its box is outside it; the strip waits for the pages that use it", grepl("class=\"d-goto\"", h) && grepl("class=\"d-goto-pal\" hidden", h) &&
        grepl("class=\"d-strip\" hidden data-pages=\"Explore|Home\"", h, fixed = TRUE))
  check("the Explanations switch and the troubleshooting zip move from the bar to Settings", n("id=\"d_explain\"") == 1 && n("id=\"ovid_troubleshoot\"") == 1 && grepl("d-shell-set", h))
  check("each stage button carries its name as a tooltip (a narrow bar shows the numbers only)", n("class=\"d-stage-btn\"[^>]*title=\"(Set up|Assess)\"") == 2 && n("class=\"d-stg-t\"") == 2) })

cat("the top bar never overflows (shell.css, applied.R, shell.js)\n")
local({ rd <- function(f) paste(readLines(file.path(CORE_DIR, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  css <- rd("www/shell.css"); js <- rd("www/shell.js"); ap <- rd("applied.R")
  check("the bar's controls keep their size; the right side may shrink; the corrections chip gives way first, then the run state",
        grepl(".d-top-right>*{flex:none}", css, fixed = TRUE) && grepl(".d-top>.d-top-right{flex:0 1 auto;min-width:0}", css, fixed = TRUE) &&
        grepl(".d-top-right>.d-applied-out{flex:0 1000 auto", css, fixed = TRUE) && grepl(".d-top-right>.d-run-st{flex:0 1 auto", css, fixed = TRUE))
  check("the chip is cut with an ellipsis, then shown in its short form (numbers only), with the full text in its tooltip",
        grepl("text-overflow:ellipsis", ap, fixed = TRUE) && grepl(".d-applied.d-short .w{display:none}", ap, fixed = TRUE) &&
        grepl("Corrections applied in the last run: %s corrections, %s removed, %s flagged", ap, fixed = TRUE) &&
        grepl("class = \"d-applied-out\"", ap, fixed = TRUE) && grepl("function fitBar()", js, fixed = TRUE) && grepl("classList.add('d-short')", js, fixed = TRUE)) })

cat("the ovid launcher (launcher_app/logic.R)\n")
local({ source(file.path(CORE_DIR, "launcher_app", "logic.R"), local = TRUE)
  fake <- function() { alive <- TRUE; spawned <<- spawned + 1L; list(is_alive = function() alive, kill = function() alive <<- FALSE) }
  spawned <- 0L; spawn <- function(cmd, args, wd, env, log) fake()
  st <- lr_new(tempdir())
  check("the five apps are listed in order, each with a name and a line on what it does",
        identical(st$apps$key, c("CS", "WLR", "GT", "GS", "RS")) && all(nzchar(st$apps$name)) && all(nzchar(st$apps$what)))
  r1 <- lr_start(st, "GT", 8123L, spawn); r2 <- lr_start(st, "GT", 8124L, spawn)
  check("starting an app that is already starting or running opens it again and starts nothing", r1 == "started" && r2 == "already" && spawned == 1L &&
        st$rec$GT$port == 8123L && st$rec$GT$url == "http://127.0.0.1:8123/")
  lr_poll(st, answers = function(u) TRUE)
  check("an app whose page answers is running, and is counted as running", st$rec$GT$state == "running" && identical(lr_running(st), "GT"))
  lr_stop(st, "GT")
  check("Stop ends its process and marks it stopped; starting it again starts a new process",
        st$rec$GT$state == "stopped" && !length(lr_running(st)) && lr_start(st, "GT", 8125L, spawn) == "started" && spawned == 2L)
  log <- tempfile(fileext = ".log"); writeLines(c("Loading required package: shiny", "Error in library(ncdf4) : there is no package called \u2018ncdf4\u2019"), log)
  st$rec$WLR <- list(state = "starting", proc = list(is_alive = function() FALSE, kill = function() NULL), port = 1L, url = "", log = log, error = "")
  lr_poll(st, answers = function(u) FALSE)
  check("an app whose process ends before its page answers has failed, with one plain sentence from its log",
        st$rec$WLR$state == "failed" && identical(st$rec$WLR$error, "It needs the package ncdf4, which is not installed."))
  writeLines("Error: cannot open the project folder (not found)", log)
  check("any other error is shown as its own sentence", identical(lr_reason(log), "Cannot open the project folder (not found)."))
  cmd <- lr_command(st, "RS", 8200L)
  check("an app is started from its own folder with the core and <APP>_LOCAL set, on 127.0.0.1 and the port given",
        endsWith(cmd$wd, "/RS") && grepl("port = 8200L", cmd$args[2], fixed = TRUE) && grepl("127.0.0.1", cmd$args[2], fixed = TRUE) &&
        identical(unname(cmd$env[["RS_LOCAL"]]), "1") && endsWith(cmd$env[["OVID_CORE"]], "/core"))
  check("on Windows the app is started with Rscript.exe, elsewhere with Rscript, both from this R",
        basename(lr_command(st, "CS", 8201L, windows = TRUE)$cmd) == "Rscript.exe" && basename(lr_command(st, "CS", 8201L, windows = FALSE)$cmd) == "Rscript" &&
        dirname(lr_command(st, "CS", 8201L, windows = TRUE)$cmd) == R.home("bin"))
  how <- ""; st$rec$CS <- list(state = "running", proc = list(is_alive = function() TRUE, kill = function() how <<- "kill", kill_tree = function() how <<- "tree"), port = 1L, url = "", log = "", error = "")
  lr_stop(st, "CS"); t1 <- how
  how <- ""; st$rec$CS <- list(state = "running", proc = list(is_alive = function() TRUE, kill = function() how <<- "kill"), port = 1L, url = "", log = "", error = "")
  lr_stop(st, "CS")
  check("Stop ends the whole process tree where it can (Windows: Rscript.exe and its Rterm.exe), else the process", t1 == "tree" && how == "kill")
  bat <- file.path(dirname(CORE_DIR), "Open ovid.bat"); cmdf <- file.path(dirname(CORE_DIR), "Open ovid.command")
  b <- if (file.exists(bat)) readLines(bat, warn = FALSE) else ""; m <- if (file.exists(cmdf)) readLines(cmdf, warn = FALSE) else ""
  check("both entry scripts prefer runtime/ beside them, keep its library apart, and start core/launcher_app/start.R; Windows then looks in the registry and Program Files",
        any(grepl("runtime\\R\\bin\\x64\\Rscript.exe", b, fixed = TRUE)) && any(grepl("R_LIBS_USER", b)) && any(grepl("HKLM\\SOFTWARE\\R-core", b, fixed = TRUE)) &&
        any(grepl("start.R", b, fixed = TRUE)) && any(grepl("runtime/R/bin/Rscript", m, fixed = TRUE)) && any(grepl("R_LIBS_USER", m)) && any(grepl("start.R", m, fixed = TRUE)))
  la <- paste(readLines(file.path(CORE_DIR, "launcher_app", "app.R"), warn = FALSE), collapse = "\n")
  check("the app's tab opens on the click itself (a browser blocks a tab opened seconds later), shows a waiting page, then the app or why it failed; a link opens it if the tab was blocked",
        grepl("document.addEventListener('click', function(e){ var b = e.target.closest && e.target.closest('[data-open]'); if (b) ovidTab(b.dataset.open); }, true)", la, fixed = TRUE) &&
        grepl("`data-open` = k", la, fixed = TRUE) && grepl("`data-k` = k", la, fixed = TRUE) && grepl("if (ovidOurs(w)) w.location.replace(m.url)", la, fixed = TRUE) &&
        grepl('sendCustomMessage("ovid-fail"', la, fixed = TRUE) && grepl('tags$a(class = "hint", href = r$url', la, fixed = TRUE))
  top <- tempfile("ovid"); apps <- file.path(top, "Ovid_Apps"); hub <- file.path(top, "_hub", "guides")
  dir.create(file.path(apps, "docs"), recursive = TRUE); g0 <- lr_guides(apps)
  file.create(file.path(apps, "docs", "overview.html")); g1 <- lr_guides(apps)
  dir.create(hub, recursive = TRUE); file.create(file.path(hub, "index.html")); g2 <- lr_guides(apps)
  check("Guides opens the hub's page of all guides, else the apps' overview; without either there is no button",
        g0 == "" && endsWith(g1, "/docs/overview.html") && endsWith(g2, "/_hub/guides/index.html") &&
        grepl("span(if (nzchar(lr_guides(ROOT)))", la, fixed = TRUE) &&
        grepl("observeEvent(input$guides, utils::browseURL(lr_guides(ROOT)))", la, fixed = TRUE)) })

cat("files with a space in their path (fread)\n")
local({ files <- list.files(CORE_DIR, "\\.R$", full.names = TRUE); bare <- unlist(lapply(files, function(f) { x <- readLines(f, warn = FALSE)
    x[grepl("fread\\((?!\\s*(file|text|cmd|input)\\s*=)", x, perl = TRUE) & !grepl("^\\s*#", x)] }))
  d <- file.path(tempfile("ovid sp"), "my project"); dir.create(file.path(d, "output", "audit"), recursive = TRUE)
  out <- capture.output(r <- tryCatch(fread(file = file.path(d, "output", "audit", "run_history.csv")), error = function(e) "missing"), type = "message")
  check("every read of a file names it as file=, so a missing file whose path has a space is never run as a shell command",
        !length(bare) && identical(r, "missing") && !any(grepl("system command", out))) })

cat("projects and runs (projects.R, runner.R)\n")
local({ pj <- paste(readLines(file.path(CORE_DIR, "projects.R"), warn = FALSE), collapse = "\n"); rn <- paste(readLines(file.path(CORE_DIR, "runner.R"), warn = FALSE), collapse = "\n")
  check("no new project is made while a run is going (its outputs would land in the project left), and a cancelled run that had to be ended is not called a crash",
        grepl('if (run_busy()) return(ovid_field_error("new_dir"', pj, fixed = TRUE) && grepl('"was cancelled", rec, fixed = TRUE)', rn, fixed = TRUE)) })

cat("Simple edit: who goes in the change log (simple.R)\n")
local({ sm <- paste(readLines(file.path(CORE_DIR, "simple.R"), warn = FALSE), collapse = "\n")
  check("a save with no initials typed records the computer's user in the change log, not a blank", grepl('if (!nzchar(w %||% "")) w <- Sys.getenv("USER"', sm, fixed = TRUE)) })

cat("req() on a row count (all apps)\n")
local({ root <- dirname(CORE_DIR); fs <- c(list.files(CORE_DIR, "[.]R$", full.names = TRUE),
    unlist(lapply(c("RS", "GS", "WLR", "CS", "GT"), function(a) list.files(file.path(root, a, c("pages", "simple", "workbench")), "[.]R$", full.names = TRUE))))
  bad <- unlist(lapply(fs, function(f) grep("req\\(nrow\\([^()]*\\)\\)", readLines(f, warn = FALSE), value = TRUE)))
  check("no req(nrow(x)): Shiny takes 0 as a value, so it never stopped on an empty table (WLR Survey history failed: 'site' not found)", !length(bad)) })

cat("deployment check (metasheet_ui.R)\n")
local({ m <- paste(readLines(file.path(CORE_DIR, "metasheet_ui.R"), warn = FALSE), collapse = "\n")
  check("Accept the suggested matches with no rows yet says so (match, a column it lacked, was read as the base function)",
        grepl('r <- if ("match" %in% names(r)) r[match %in% DEP_SUGGESTED] else r[0]', m, fixed = TRUE)) })

cat("the run's progress box (runner.R)\n")
local({ r <- paste(readLines(file.path(CORE_DIR, "runner.R"), warn = FALSE), collapse = "\n"); j <- paste(readLines(file.path(CORE_DIR, "www", "runner.js"), warn = FALSE), collapse = "\n")
  check("the progress box is drawn once per run and its clock, bar and lines change in place, so it does not blink while a scan runs",
        !grepl("renderUI({ invalidateLater(700)", r, fixed = TRUE) && grepl('session$sendCustomMessage("ovid-run", run_state(j))', r, fixed = TRUE) &&
        grepl("Shiny.addCustomMessageHandler('ovid-run', run)", j, fixed = TRUE)) })

cat("click-through tests read only the test project (uitest.R)\n")
local({ u <- paste(readLines(file.path(CORE_DIR, "uitest.R"), warn = FALSE), collapse = "\n")
  check("the app runs from a copy of its folder with no saved settings of its own, so the folders its user saved are never read or changed",
        grepl('if (!grepl("^app_settings", f)) file.symlink', u, fixed = TRUE) && grepl('file.path(run_dir, "app_settings.json")', u, fixed = TRUE) && grepl("wd = run_dir", u, fixed = TRUE)) })

cat("the package lockfile (build/renv.lock)\n")
local({ root <- dirname(CORE_DIR); lock <- file.path(root, "build", "renv.lock")
  if (!file.exists(lock)) { check("build/renv.lock exists", FALSE); return() }
  pinned <- names(jsonlite::read_json(lock)$Packages)
  fs <- list.files(file.path(root, c("core", "CS", "WLR", "GT", "GS", "RS")), "\\.R$", recursive = TRUE, full.names = TRUE)
  fs <- fs[!grepl("/(docs|build|library)/", fs)]
  txt <- vapply(fs, function(f) paste(sub("#[^\"']*$", "", sub("^\\s*#.*$", "", readLines(f, warn = FALSE))), collapse = "\n"), "")   # comments left out
  nq <- gsub("(?s)\"(\\\\.|[^\"\\\\])*\"|'(\\\\.|[^'\\\\])*'", "\"\"", txt, perl = TRUE)     # x:: inside a string (CSS ::after, help text) is not a call
  used <- unique(c(unlist(regmatches(txt, gregexpr("(?<=library\\(|require\\(|requireNamespace\\()[\"']?[A-Za-z][A-Za-z0-9.]*", txt, perl = TRUE))),
                   unlist(regmatches(nq, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=::)", nq, perl = TRUE)))))
  used <- gsub("[\"']", "", used)
  used <- setdiff(used, c(rownames(utils::installed.packages(priority = "base")), "writexl", "pkg", "p", "x", "nm"))   # writexl: optional, used when present
  miss <- setdiff(used, pinned)
  if (length(miss)) cat("    not in build/renv.lock:", paste(miss, collapse = ", "), "\n")
  check("every package the apps and the core use is pinned in build/renv.lock (refresh: Rscript build/make_lockfile.R)", !length(miss))
  la <- paste(readLines(file.path(CORE_DIR, "launcher.R"), warn = FALSE), collapse = "\n"); wf <- file.path(root, ".github", "workflows", "tests.yml")
  check("build/renv.lock is the one lockfile: the launcher and the GitHub tests read it, and there is none at the top",
        grepl('file.path(dirname(app_dir), "build", "renv.lock")', la, fixed = TRUE) && !file.exists(file.path(root, "renv.lock")) &&
        (!file.exists(wf) || (grepl('lockfile = "build/renv.lock"', paste(readLines(wf, warn = FALSE), collapse = "\n"), fixed = TRUE)))) })

cat("stage times in the run log\n")
local({ STAGES$at <- NULL; stage_mark("not a stage"); stage_mark("[1/2] reading"); Sys.sleep(0.05); stage_mark("[2/2] writing"); st <- stage_times(); STAGES$at <- NULL
  check("each [k/N] message starts a stage and others do not; each is listed with its seconds and share of the run",
        length(st) == 2 && grepl("^  \\[1/2\\] reading +[0-9.]+ s +[0-9]+%$", st[1]) && grepl("[2/2] writing", st[2], fixed = TRUE)) })
cat("clock faults: the faster in_sequence() and reset test give what the loops gave\n")
local({ e <- new.env(); source(file.path(CORE_DIR, "timestamps.R"), local = e)
  # the versions before 2026-10-30, kept here only to compare against
  seq0 <- function(x) { n <- length(x); if (n < 3) return(rep(TRUE, n))
    tails <- numeric(0); tidx <- integer(0); prev <- integer(n)
    for (i in seq_len(n)) { k <- findInterval(x[i], tails) + 1L; prev[i] <- if (k > 1L) tidx[k - 1L] else 0L; tails[k] <- x[i]; tidx[k] <- i }
    keep <- logical(n); i <- tidx[length(tidx)]; while (i > 0L) { keep[i] <- TRUE; i <- prev[i] }; keep }
  e0 <- new.env(); source(file.path(CORE_DIR, "timestamps.R"), local = e0); e0$in_sequence <- seq0
  e0$clock_faults <- function(t, ord = seq_along(t), lo = -Inf, hi = Inf, stray = TRUE) {
    rows <- data.table(ord = ord, TIMESTAMP = t)[order(ord)]
    rows[, bad := is.na(TIMESTAMP) | TIMESTAMP < lo | TIMESTAMP > hi]
    rows[, stray := FALSE]; if (isTRUE(stray)) rows[bad == FALSE, stray := stray_records(TIMESTAMP, ord = ord)]
    x <- as.numeric(rows$TIMESTAMP); ok <- !rows$bad & !rows$stray; reset <- rep(FALSE, nrow(rows)); cm <- -Inf
    for (i in which(ok)) { if (x[i] < cm - 86400) reset[i] <- TRUE else if (x[i] > cm) cm <- x[i] }
    rows[, reset := reset]
    keep <- ok & !reset; tk <- ifelse(keep, x, Inf)
    later_min <- c(rev(cummin(rev(tk)))[-1], Inf)
    rows[, resync := keep & x >= later_min]
    rows[] }
  environment(e0$clock_faults) <- e0
  set.seed(42); g <- 1.6e9 + 1800 * (0:2999)
  cases <- list(sorted = g, ties = rep(g[1:100], each = 3), short = g[1:2], three = g[c(3, 1, 2)], none = numeric(0),
                shuffled = sample(g[1:500]), strays = replace(g, sample(3000, 40), 1.6e9 + runif(40, 0, 5.4e6)),
                reset = c(g[1:1000], 9.47e8 + 1800 * (0:999), g[1001:2000]), resync = c(g[1:1500], g[1400:3000]),
                bad = replace(g, c(5, 50, 500), c(NA, 9e8, 4e9)), back_hour = c(g[1:200], g[150:400] - 3600))
  same <- vapply(names(cases), function(k) { x <- cases[[k]]; tt <- as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
    identical(e$in_sequence(x[!is.na(x)]), seq0(x[!is.na(x)])) &&
      identical(e$clock_faults(tt, lo = as.POSIXct("2000-01-01", tz = "UTC"), hi = as.POSIXct("2030-01-01", tz = "UTC")), e0$clock_faults(tt, lo = as.POSIXct("2000-01-01", tz = "UTC"), hi = as.POSIXct("2030-01-01", tz = "UTC"))) &&
      identical(e$clock_faults(tt, ord = rev(seq_along(tt)), stray = FALSE), e0$clock_faults(tt, ord = rev(seq_along(tt)), stray = FALSE)) }, NA)
  if (!all(same)) cat("  differ:", names(cases)[!same], "\n")
  check("in_sequence() and clock_faults() give the same rows, flags and order as before on sorted, shuffled, stray, reset, resync and bad times", all(same) && !identical(body(e0$clock_faults), body(e$clock_faults)) && !identical(e0$stray_records(cases$strays), logical(3000)))
  check("the cases do find each kind of fault", { f <- e$clock_faults(as.POSIXct(cases$reset, origin = "1970-01-01", tz = "UTC"), lo = as.POSIXct("1990-01-01", tz = "UTC"))
    s <- e$clock_faults(as.POSIXct(cases$strays, origin = "1970-01-01", tz = "UTC")); r <- e$clock_faults(as.POSIXct(cases$resync, origin = "1970-01-01", tz = "UTC"))
    any(f$reset) && any(s$stray) && any(r$resync) })
})

cat("step_of: counting without a factor gives what table() gave\n")
local({ old <- function(t) { d <- diff(sort(as.numeric(unique(t)))); if (!length(d)) return(NA_real_)    # before 2026-10-30
    as.numeric(names(sort(table(d), decreasing = TRUE))[1]) }
  set.seed(11); cases <- list(numeric(0), 5, c(1, 1), c(NA, 3, 7), c(0, 60, 120, 240, 300), as.POSIXct("2020-01-01", tz = "UTC") + c(0:300 * 1800, 1e6 + 0:300 * 600),
    1.6e9 + cumsum(c(0, 0.1 + 1e-12, 0.1, 0.1 - 1e-12)))                                       # a tie (the smaller step wins); steps that print alike
  for (i in 1:500) cases[[length(cases) + 1L]] <- 1.6e9 + cumsum(sample(sample(c(1, 60, 300, 600, 1800, 3600, 0.5, 1/3), sample(1:6, 1)), sample(2:40, 1), TRUE))
  check("step_of() gives the step table() gave, ties and steps that print alike included", all(vapply(cases, function(x) identical(old(x), step_of(x)), NA)) &&
        step_of(c(0, 60, 120, 240, 300)) == 60) })
cat("par_map without forking (the Windows way, forced here)\n")
local({ z <- 3; f <- function(x) if (x == 7) stop("bad file") else x * z
  a <- par_map(as.list(1:40), f, workers = 4)                                      # forked here (macOS, Linux)
  ow <- options(ovid.par_psock = TRUE); on.exit({ options(ow); par_stop() })
  b <- par_map(as.list(1:40), f, workers = 4); g <- par_fun(function(x) x + z)
  check("par_map in R processes of its own gives what forking gives, an error item returned as its condition; FUN takes only the values it names",
        identical(lapply(a[-7], identity), lapply(b[-7], identity)) && inherits(b[[7]], "error") && identical(sort(ls(environment(g))), "z") && !is.null(PAR$cl)) })
# Muted and subtle text (rail labels, top bar, row numbers, Simple's step numbers) readable in every scheme (shell.R tokens).
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "theme.R"), local = TRUE); source(file.path(CORE_DIR, "shell.R"), local = TRUE)
  pals <- c(list(nord_palette()), lapply(names(OVID_ALT_SCHEMES), function(n) scheme_palette(n, nord_palette(), "blue")))
  low <- unlist(lapply(pals, function(p) { t <- ovid_tokens(p); vapply(c(t$fg4, t$fg3), function(c) min(vapply(c(t$bg, t$bgh, t$bg1), function(b) contrast_ratio(c, b), 0)), 0) }))
  check(sprintf("muted (fg4) and subtle (fg3) text reach 4.5:1 on the page, top bar and panels in all %d schemes", length(pals)), all(low >= 4.5 - 1e-6)) })
# The file audit's sentences (file_audit.R), made only for the rows they fit: the same text as before for every case.
local({ source(file.path(CORE_DIR, "file_audit.R"), local = TRUE)
  fs <- data.table(file = c("a", "b", "c", "d", "e"), read = c(0L, 120000L, 5L, NA, 3L), status = c("read", "read", "read", "read", "skipped: empty"), used = c(TRUE, TRUE, TRUE, TRUE, FALSE))
  kept <- data.table(source_file = c("b", "c"), in_output = c(120000L, 2L))
  bf <- data.table(source_file = c("c", "c"), stage = "s", rule = c("gap", "dup"), level = "row", n = c(2L, 1L), entries = 1L)
  fa <- file_reconcile(fs, kept, bf)
  check("file audit: the same sentence for every case (no rows, all, some, not read) and the dropped rows by rule",
        identical(fa$what_happened, c("no records", "all 120,000 records in the output", "2 of 5 records in the output", NA, "skipped: empty")) &&
        identical(fa[file == "c"]$dropped_why, "2 gap; 1 dup")) })
local({                                                               # one look in every app (approved by M in the project chat, 30 Oct)
  css <- function(f) paste(readLines(file.path(CORE_DIR, "www", f), warn = FALSE), collapse = "\n")
  sh <- css("shell.css"); tv <- css("tsview.css"); rf <- css("reference.css")
  check("one table style: grid, plain and Reference tables at 13.5 px, headers semibold, cells padded 6/10 px",
        grepl("font-weight:600 !important;font-size:13.5px", sh, fixed = TRUE) && grepl(".table{color:var(--fg);font-size:13.5px}", sh, fixed = TRUE) &&
        grepl(".ref-body table{font-size:13.5px}", rf, fixed = TRUE) && grepl("padding:6px 10px;text-align:left", rf, fixed = TRUE))
  te <- new.env(); sys.source(file.path(CORE_DIR, "table.R"), envir = te)
  w <- te$ovid_dt(data.frame(name = c("a", "b"), n = c(1, 2), serial = c("10143", "1,200"), when = c("2024-01-01", "2024-02-01")))
  cd <- w$x$options$columnDefs; rt <- unlist(lapply(cd, function(z) if (identical(z$className, "dt-right")) unlist(z$targets)))
  check("number columns, and text columns holding only numbers, are right-aligned; names and dates are not", identical(sort(unique(as.integer(rt))), c(1L, 2L)) && is.null(names(cd[[2]]$targets)))
  check("long tables right-align their numbers too, and plain tables are marked cell by cell (shell.js, d-num in shell.css and simple.css)",
        identical(unlist(te$ovid_right_defs(data.frame(a = "x", k = "94%"))[[1]]$targets), 1L) &&
        grepl("td.d-num{text-align:right", css("simple.css"), fixed = TRUE) && grepl("td.d-num{text-align:right", sh, fixed = TRUE) && grepl("classList.add('d-num')", css("shell.js"), fixed = TRUE))
  check("small buttons differ from regular ones only in height (same 13.5 px text)", grepl(".btn-sm{min-height:28px;padding:3px 10px;font-size:13.5px}", sh, fixed = TRUE))
  check("date inputs are as large as the other inputs", grepl(".shiny-date-input input{font-size:13.5px;height:34px}", sh, fixed = TRUE))
  check("the plot's controls use the type scale (no 12 or 13 px text)", !grepl("font-size:(12|13)px", tv))
  th <- paste(readLines(file.path(CORE_DIR, "theme.R"), warn = FALSE), collapse = "\n")
  check("legends sit at the top of a chart by default (Plot_table_standards A8)", grepl('legend = "top", strip_size', th, fixed = TRUE))
  ms <- paste(readLines(file.path(CORE_DIR, "metasheet_ui.R"), warn = FALSE), collapse = "\n")
  check("'1 deployment found', never 'deployment(s)'", !grepl("deployment(s)", ms, fixed = TRUE))
  apps <- file.path(dirname(CORE_DIR), c("CS", "WLR", "GT", "GS"))
  src <- unlist(lapply(unlist(lapply(apps, list.files, pattern = "[.]R$", recursive = TRUE, full.names = TRUE)), function(f) if (grepl("/tests/", f)) character() else readLines(f, warn = FALSE)))
  check("the name is written ovid (lower case) wherever a user reads it in CS, WLR, GT and GS", !any(grepl('"Ovid Core //|Ovid Core folder|Ovid GS catalogue', src))) })
local({                                                               # narrow windows (M, 31 Oct): nothing runs out of its box or is crushed
  css <- function(f) paste(readLines(file.path(CORE_DIR, "www", f), warn = FALSE), collapse = "\n")
  sh <- css("shell.css"); fl <- css("flow.css"); wb <- css("workbench.css"); sp <- css("simple.css")
  check("the tabs layout keeps its page list in a narrow window; collapsed rails hide 'More pages'", grepl("html:not(.d-layout-tabs):not(.d-layout-notebook) .d-rail-label{display:none}", sh, fixed = TRUE) && grepl(".d-pg-more>summary{font-size:0}", sh, fixed = TRUE))
  check("rail and contents labels wrap instead of running out of the panel", grepl(".d-rail-label{white-space:normal", fl, fixed = TRUE))
  check("the top bar drops the corrections count below 1320 px so its buttons fit", grepl("@media (max-width:1320px){.d-top-right>.d-applied-out{display:none}}", fl, fixed = TRUE))
  check("Workbench tabs scroll, its toolbars wrap and its side panes narrow", grepl(".wb-tabs{overflow-x:auto", wb, fixed = TRUE) && grepl(".wb-tools,.wb-gtools,.wb-cellbar,.wb-ctools{flex-wrap:wrap", wb, fixed = TRUE) && grepl("@media (max-width:1000px){.wb-nav{width:170px}", wb, fixed = TRUE))
  check("plain tables scroll inside their box and buttons wrap in their column", grepl(".shiny-table-output,.shiny-html-output:has(> table.table){overflow-x:auto", sh, fixed = TRUE) && grepl(".tab-pane .btn:not(.btn-sm){max-width:100%;white-space:normal}", sh, fixed = TRUE))
  rf <- css("reference.css")                                          # second pass (M, 2 Nov): 760 px and wide screens
  check("number tiles take as many per row as fit and never split a number", grepl(".bslib-grid:has(> .bslib-grid-item > .bslib-value-box){grid-template-columns:repeat(auto-fit,minmax(min(100%,170px),1fr))", sh, fixed = TRUE) && grepl(".value-box-value{white-space:nowrap", sh, fixed = TRUE))
  check("the top bar fits 760 px and running text stops at about 100 characters a line", grepl(".d-top-right>.d-goto{display:none}", sh, fixed = TRUE) && grepl(".wb-p{max-width:100ch}", sh, fixed = TRUE))
  check("the notebook contents stay 210 px wide under 900 px and go under 700 px", grepl("@media (max-width:900px){html.d-layout-notebook{--d-rail:210px}", fl, fixed = TRUE) && grepl("@media (max-width:700px){html.d-layout-notebook{--d-rail:0px}", fl, fixed = TRUE))
  check("Workbench actions wrap in their panel; long names wrap in the Reference list and Simple cards", grepl(".wb-cellbar{padding-top:6px;padding-bottom:6px;flex-wrap:wrap;min-width:0}", wb, fixed = TRUE) && grepl(".ref-idx a{overflow-wrap:anywhere}", rf, fixed = TRUE) && grepl(".sp-card { min-width: 0; overflow-wrap: anywhere; }", sp, fixed = TRUE))
  check("a long name wraps inside its Simple tile; a date range never cuts a date", grepl(".sp-tile-h > :first-child { min-width: 0; overflow-wrap: anywhere; }", sp, fixed = TRUE) && grepl(".input-daterange input{min-width:96px}", sh, fixed = TRUE)) })
if (requireNamespace("shiny", quietly = TRUE)) local({ suppressMessages(library(shiny)); source(file.path(CORE_DIR, "cache.R"), local = TRUE)   # Needs you list: ids worked out once for all flags (31 Oct)
  for (.f in c("periods", "shell", "flow")) source(file.path(CORE_DIR, paste0(.f, ".R")), local = TRUE)
  fl <- data.table(where = c("A", "A", "A", "B"), parameter = c("t", "t", "rh", "t"), check = "spike", records = 1,
    start = c("2020-01-01 00:00:00", "2020-01-01 03:00:00", "2020-01-01 00:00:00", "2020-02-01"), end = c("2020-01-01 01:00:00", "2020-01-01 04:00:00", "2020-01-01 00:30:00", "2020-02-01"))
  it <- review_flag_items(fl, "where"); q <- wb_queue_id(fl$where, fl$parameter, fl$start, fl$end, fl$check)
  check("Needs you items carry the same flag ids, start and end as before, worked out once for all flags",
        nrow(it) == 2 && setequal(unlist(strsplit(it$qids, " ")), q) && identical(it[where == "B", start], "2020-02-01 00:00:00")) })
local({ source(file.path(CORE_DIR, "grouping.R"), local = TRUE)        # level jumps: the two days either side found by position (31 Oct)
  t0 <- as.numeric(as.POSIXct("2020-01-01", tz = "UTC")); tt <- t0 + seq(0, by = 1800, length.out = 2000); v <- rep(0, 2000); v[1001:2000] <- 0.5
  fl <- data.table(serial = "S1", first = format(as.POSIXct(tt[c(1, 1001)], origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%S"))
  j <- group_level_jumps(fl, function(s) data.table(t = as.POSIXct(tt, origin = "1970-01-01", tz = "UTC"), v = v), 0.05, "m")
  check("a step in level where a new file starts is suggested as a move, with the two days either side found by position in the record", nrow(j) == 1 && grepl("rose by 0.5 m", j$what)) })
local({ source(file.path(CORE_DIR, "qc.R"), local = TRUE)
  old <- function(x, t, hours, min_n = 3L, group = NULL, band = NULL, skip_na = TRUE) {   # before 2026-11-01: grouped by run
    n <- length(x); if (!n) return(integer()); d <- data.table(i = seq_len(n), x = as.numeric(x), t = as.numeric(t), g = if (is.null(group)) 1L else group)
    if (skip_na) d <- d[!is.na(x)]; if (!nrow(d)) return(integer()); d[, run := rleid(g, x)]
    r <- d[!is.na(x), .(t0 = t[1], t1 = t[.N], n = .N, v = x[1]), by = run]; r <- r[(t1 - t0) / 3600 >= hours & n >= min_n]
    if (!is.null(band)) r <- r[abs(v) > band]; if (!nrow(r)) return(integer()); d[run %in% r$run & !is.na(x), i] }
  set.seed(7); same <- TRUE
  for (k in 1:150) { n <- sample(1:300, 1); x <- round(cumsum(rnorm(n)) * sample(c(0.1, 1, 5), 1)) / 2; x[sample(n, n %/% 7)] <- NA; if (k %% 5 == 0) x[sample(n, 3)] <- NaN
    t <- as.POSIXct("2020-01-01", tz = "UTC") + cumsum(sample(c(600, 1800, 3600), n, TRUE)); if (k %% 7 == 0) t[sample(n, 2)] <- NA
    g <- if (k %% 2) sample(c("a", "b"), n, TRUE) else NULL
    for (sk in c(TRUE, FALSE)) for (b in list(NULL, 0.5)) for (mn in c(1L, 3L)) same <- same && identical(old(x, t, 2, mn, g, b, sk), qc_flat_idx(x, t, 2, mn, g, b, sk)) }
  check("stuck values: runs found from where each starts and ends give what grouping by run gave (150 random series, 8 settings; missing values, NaN, groups, a band)", same) })
local({ old <- function(x, formats = DT_FORMATS) {   # before 2026-11-01: every cell read
    x <- trim(as.character(x)); out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC"); todo <- !is.na(x) & nzchar(x)
    for (f in formats) { if (!any(todo)) break; v <- x[todo]
      if (!grepl("%p", f, fixed = TRUE) && mean(grepl("[AaPp]\\.?[Mm]\\.?$", v)) > 0.5) next
      if (!grepl("%S|%OS|%T", f) && mean(grepl("[0-9]:[0-9]{2}:[0-9]{2}", v)) > 0.5) next
      p <- as.POSIXct(strptime(v, f, tz = "UTC")); ok <- !is.na(p); if (!any(ok)) next
      if (mean(as.integer(format(p[ok], "%Y")) < 1900) > 0.02) next
      if (mean(ok) >= 0.98 || sum(!ok) <= 2L) { out[todo] <- p; todo[todo] <- !ok } }
    out }
  set.seed(9); fm <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%m/%d/%y %I:%M:%S %p", "%d.%m.%Y %H:%M:%S", "%d/%m/%Y %H:%M:%OS", "%m/%d/%Y %H:%M", "%Y-%m-%d"); same <- TRUE
  for (k in 1:300) { n <- sample(1:200, 1); x <- format(as.POSIXct("1995-01-01", tz = "UTC") + sample(0:1e9, n, TRUE), sample(fm, 1)); if (k %% 2) x <- sample(x, n, TRUE)
    m <- sample(0:4, 1); if (m) x[sample(n, min(n, m))] <- sample(c("", NA, "junk", "12/31/99 1:00:00 PM", "2020-01-01", "1899-01-01 00:00:00"), min(n, m), TRUE)
    if (k %% 7 == 0) x <- c(x, format(Sys.time(), sample(fm, 1))); same <- same && identical(old(x), parse_dt(x)) }
  check("dates read once per distinct text, shares counted over every cell, give what reading every cell gave (300 random columns: formats, repeats, blanks, junk)", same)
  source(file.path(CORE_DIR, "cache.R"), local = TRUE); b <- hash_bytes(list(1, "a", mtcars)); f <- tempfile(); writeBin(b, f)
  check("a cache key worked out in memory is the MD5 the file route gave (existing caches stay valid)", identical(hash_of(list(1, "a", mtcars)), substr(unname(tools::md5sum(f)), 1, 16))) })
if (.Platform$OS.type == "unix") local({ op <- options(ovid.workers = 2L); on.exit(options(op))
  r <- par_map(1:4, function(i) { if (i == 2L) unlink(tempdir(), recursive = TRUE); i })   # as a crashing worker would
  check("after workers lose the session's temporary folder it is there again, and the results come back", dir.exists(tempdir()) && identical(unlist(r), 1:4)) })
local({ source(file.path(CORE_DIR, "cache.R"), local = TRUE); source(file.path(CORE_DIR, "config.R"), local = TRUE)
  x <- c(paste("site|depth_m|2020-01-01", 1:500), "a", "a", "é ü", "", NA)
  first <- review_hash(x); again <- review_hash(x); one <- vapply(x, function(s) substr(hash_of(s), 1, 16), "", USE.NAMES = FALSE); one[is.na(x)] <- first[is.na(x)]
  check("Needs you ids: each text hashed once and kept for the session give the ids hash_of() gives, the second time too", identical(first, one) && identical(again, first))
  long <- c(strrep("x", 12000), strrep("x", 12000), "a")   # R allows names up to 10000 bytes; longer texts are hashed, not kept
  check("Needs you ids: a text over 10000 bytes is hashed like any other (no 'variable names are limited' error)",
        identical(tryCatch(review_hash(long), error = function(e) "error"), vapply(long, function(s) substr(hash_of(s), 1, 16), "", USE.NAMES = FALSE)))
  tt <- as.POSIXct("2020-01-01", tz = "UTC") + c(3600, 7200, 3600, NA)
  check("review times: each distinct time written once gives what writing every one gave", identical(review_ts(tt), format(tt, "%Y-%m-%d %H:%M:%S", tz = "UTC")) &&
        identical(review_ts(c("2020-01-01T10:00:00Z", "2020-01-01", "2020-01-01", NA, "x")), c("2020-01-01 10:00:00", "2020-01-01 00:00:00", "2020-01-01 00:00:00", NA, "x"))) })
cat(sprintf("\n%d passed, %d failed\n", RES$ok, length(RES$fail))); if (length(RES$fail)) quit(status = 1)

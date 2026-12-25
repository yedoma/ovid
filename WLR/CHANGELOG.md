# ovid WLR changelog

Newest first. Each entry gives the date, what was added, changed and fixed, and **Output changes**: whether results a user already
has would come out differently, and why. Entries before October 2026 are taken from the git history and are shorter.

## Unreleased

**Fixed (the barologger a site is put with, 2026-12-25)**

- A site added to a season that already had its barologger groups went into the first group, wherever that barologger
  stood. It now joins the group that has the suggested barologger, else the group its neighbours are in, else a new group.
  The run lists what it did. Groups already set are left as they are.
- Sites without coordinates are put with the barologgers from the same raw folder. One from another study area is no
  longer suggested as their primary or secondary; it can still fill in, brought to the primary's level.
- A group name typed in Which site is in which group had no barologger. The next run now gives it the suggested one.

**Added (a warning where the air pressure steps between seasons, 2026-12-25)**

- Where a site has records on both sides of 15 September and its group's barologgers for the two seasons differ by more
  than 0.3 kPa (about 3 cm of water), the run lists the step under Problems with its size, the barologgers and the sites.
- **Output changes:** Only where the run chooses barologgers itself: a season without groups, a site in no group, or a
  group name without a barologger. Depths there can change by a constant. Groups that are set stay as they are. The next
  run works every logger out again once.

**Fixed (barologgers that recorded every 6 hours, 2026-12-25)**

- Air pressure is interpolated across gaps up to 3 hours, or 1.5 of the barologger's intervals if that is longer. The
  interval was its commonest one over all years. A barologger set to every 6 hours, and in a later year to every
  30 minutes, was then no longer interpolated in its 6-hour years, and most water readings of those years lost their
  depth. The interval is now the one it had at that time.
- The coverage shown with a suggested barologger counted those years as empty for the same reason.
- A fill-in was not brought to the primary's level when both recorded every 6 hours, at different hours. It is now.
- **Output changes:** Yes, for seasons in which a barologger recorded less often than every 2 hours and more often in
  other years. Readings without a depth get one. Readings that took another barologger in between now use the group's own,
  which can change their depth by the difference between the two.

**Fixed (a barologger that later went into the water, 2026-12-25)**

- A logger with a file in a `baro/` folder was a barologger for all its files. Its water records of another year gave no
  depths and counted as air pressure, and a deployment added for it on Deployment history was dropped without a word. The
  logger is now a water logger in a year for which you added a deployment, if that year's file is outside the `baro/`
  folders. With a date for when it was deployed or removed, it is a barologger before and after.
- It is a water logger on Bring in files did nothing for a file of such a logger. It now works.
- A file outside the `baro/` folders that is read as a barologger's is listed under Problems, with what to do.
- **Output changes:** Yes, for such loggers: their water records get depths and are no longer used as air pressure. Where
  other sites took air pressure from them, those depths change too.

**Fixed (.hobo files left out without a word, 2026-12-24)**

- A U20 or U20L `.hobo` file was set aside when any HOBOware export had the same serial number, even the export of another
  year. It is now set aside only for an export with a complete reading at every one of its times, as U24-001 files already
  were. Otherwise the file itself is read.
- A file that gives its logging interval as 0 takes it from its launch record. HOBOware's export of such a file gives every
  row the same time, and now makes way for the `.hobo` file.
- A logger that was launched again can keep its earlier launch time in the file. Times now follow the launch time in UTC,
  which the file also holds. The file list says when either of these was put right.
- A file saved after a launch, before its first record, is listed as holding no readings. What follows its header is left
  over from the deployment before.
- **Output changes:** Yes, where a download has no export of its own: its readings are added. The added readings of a
  barologger can give other loggers an air pressure, and so a depth, that they did not have. They can also change which
  barologger a year is levelled to, and so its depths. Raw readings that were already used keep their values. Every logger
  file is read once more on the next run.

**Added (clock warning, 2026-12-17)**

- Home and Raw files list used downloads with multiple readings at one timestamp after a scan. The saved file view preserves midnight dates.
- **Output changes:** None. The warning uses the saved file list and leaves times and readings unchanged.

**Fixed (Simple edits, 2026-12-16)**

- Simple checks project destinations before saving and undoing edits.
- **Output changes:** None for ordinary projects. A link into raw data stops the write.

**Added (U24-001 conductivity, 2026-12-16)**

- WLR reads both conductivity ranges and temperature with the shared decoder. A partial CSV takes precedence only for complete rows at matching times.
- **Output changes:** Previously skipped U24-001 files can now contribute conductivity and temperature records.

**Fixed: a Rescan that stops to ask the time zone (2026-11-03).** After the answer it goes on with the same files and its
own completion message (it ran a plain run before). A cancelled run's message now says what happened to the output.
The grouping preview reads site files without writing a cache in the project. **Output changes:** none.

**Fixed: barologger agreement for loggers recording off the hour (2026-11-03; WLR 0.13.0).** Two barologgers that both
record at :15 past the hour stopped the comparison with an error. Agreement is still worked out at the top of each hour
when two loggers have a value there (results unchanged); when no hour has two, at every time either recorded, each value
interpolated within the barometer gap rule. With no usable overlap the result says so (agreement "no usable overlap").
**Output changes:** only where barologgers record off the hour, which before could not be compared.

**Fixed: Rescan forgets cached files inside the checked run (2026-11-03).** Rescan on the Raw files page removed cached
reads before the run had checked the project folder and taken its lock, trusting the cache folder itself; with that
folder linked elsewhere it could remove files there. The selected files are now forgotten at the start of the run
(cfg$rescan), after the checks, and only inside the project folder. **Output changes:** none.

**Fixed: sites from folders on Windows (2026-11-02).** A logger with no deployment took its site from the folder its
files are in; on Windows the folder was never matched to the raw folder (paths written with \\ against /), so the site
came out wrong (e.g. "raw"). **Output changes:** on Windows, such loggers now get the same site as on macOS and Linux.

**Fixed: an error on every page (2026-11-02).** "variable names are limited to 10000 bytes" came from a review text
longer than core's Needs you id lookup could keep; fixed in core (review_hash). **Output changes:** none.

**Smaller site files (2026-11-02).** The source_file column of output/sites/*.csv gives the raw file by its path within its
raw folder, as files.csv gives it (rel), instead of the full path on every row (kept where two raw folders hold the same
path). On M's project the site files went from 802 to 622 MB; every other output is the same. **Output changes:** the
source_file column of the site files (files.csv maps each one back to its full path).

**Faster (2026-11-01).** .hobo files with no CSV export are decoded in parallel before files are paired (finding files on
the archive 36 -> 12 s), and time stamps read back from the outputs are parsed in one pass instead of two. All 2,525
output files of an archive run compared with a run before: identical. **Output changes:** none.

**Fixed and faster (the Scotty Creek raw archive, 2026-10-31).** Run on ~/Scotty_Creek_Raw_Only_Archive (about 1,450 water-level
files): a run with no barologger stopped ("Object 'site' not found"); it now carries on and says so. Barologger folders are
found by name (WL_CAMP_BARO, WL_SCIENCETENTBARO; was only a folder named exactly "baro") and a Solinst Barologger by its
model. A logger missing from the workbook and the deployment sheet takes its site from the folder its files are filed in
(past year folders; 200 sites named, was "Unlisted <serial>" for all), and one deployment per season of its records (first to last record in it), not
per year folder a download was filed in (31 deployments with no records inside their dates are gone). Opening the app on 822 deployments: 97 -> 7 s (the move check re-parsed times
already read, and each site file's level is now kept in cache/levels while unchanged). A full run 339 -> 175 s, a run with
nothing changed 39 s: export flags and WMO codes match times once, a logger's removed values are read once, season and
water year without parsing each record. **Output changes:** sites and seasons of loggers not in the workbook or the sheet;
every other output identical (1,981 files compared).

**Changed (one way of writing things across WLR, 2026-10-30; Plot_table_standards A4, B WLR)**
- Tape checks are in cm on every chart (the manual-check plot was in m, the report in cm).
- Tape checks are logger minus tape everywhere: the Simple view showed tape minus logger (the opposite sign).
- Barometric: group headings in the page's heading colour like every other heading (were the accent colour); "1 site".
- Chart axes and legends in sentence case: "Daily median difference (kPa)", "Days", legend "Barologger"; the Simple
  report's figure names its quantity ("Depth to water (m)") instead of "m".
- Dates and times as 2024-04-04 and 2024-04-04 12:09 in the run status and the Simple view.
- Set-up check and Preflight say "1 warning", "5 warnings", "1 model row has" (were "warning(s)", "row(s)").
- Simple downloads "(ZIP)"; help text uses "…".
- **Output changes:** the manual-check plot's axis (cm); data files unchanged.

**Fixed (found by the click-through test, 2026-10-30)**
- Site, Data and Audit, Export file audit failed the download when there was nothing yet ('..keep' not found; fwrite of nothing): they now download a note and say so.
- A missing file whose path holds a space was run as a shell command by fread(): every file read names it as file=.
- **Output changes:** none.

**Changed (speed, 2026-10-30)**
- Writing the corrected data reads flags.csv once, not once per deployment (export_table() takes it); season_year() parses each year's 15 September once, not once per record. A full run is about a third faster, and a run with everything reused takes about a third of the time (stage 6 from 33 s to 4 s on the Scotty Creek project). Tests compare both with the old code. **Output changes:** none.
- Plots are drawn in parallel on macOS and Linux (core par_map; one at a time on Windows), a few loggers at a time; each logger's cache is written once its plots exist, so reruns reuse them as before, and a plot a worker does not deliver is drawn in the main process. The PNG files are byte-identical; a test compares 1 and 2 workers. **Output changes:** none.
- Writing the corrected data works out once which flags are accepted, not once per deployment (export_table() takes it with the flags). **Output changes:** none.

**Changed (Run, 2026-10-29)**
- The top bar's Run pipeline button reads Run, as in CS; guides and figures retaken. Reference guide: hydroperiod, gradient and recharge (12b), as in the hub. **Output changes:** none.

**Changed (hints, 2026-10-29)**
- Plot and explore says Shift + drag selects a stretch and the Workbench removes it (it said the bar removes it). **Output changes:** none.

**Docs fixes (2026-10-29)**
- Guides checked against the app: reference guide: three views (Simple first). **Output changes:** none.

**Docs (2026-10-28)**
- Quick start and how-to guides cover the Simple view and the three views; clock corrections, quality rules and removals are
  edited by hand in the Workbench. New figures from the guide project. **Output changes:** none.

**Changed (Simple view, 2026-10-28)**
- Edit: each site's card shows its land cover (edited there, saved to deployment_sheet.csv through the list of changes, with Undo)
  and its datum (shown, with a link to Datum and offsets in Standard); the separate card below is gone. Barologgers show in purple
  and keep their "baro" label. View: a tile that needs a look links to its Standard page (Barometric compensation, Needs you, or
  Manual levels and drift); the line under the tiles no longer lists them. Links into Standard keep their page.
- **Output changes**: none.

**Added (the Simple view, 2026-10-28)**
- simple/simple_wlr.R: the Simple view (?ui=simple; a new install opens in it, an install with settings in app_settings.rds keeps
  Standard). Import: the folders, Read the data and a checklist (files paired with their CSV, field sheet years, every water logger
  at a site, every site with a barologger, tape readings at each visit) with the file list. View: a tile per site (last record,
  water below the ground or depth to water, its barologger, tape − logger at the last visit, amber above simple_tape_m, 0.02 m)
  and a plot of daily means (water level or temperature; below ground or elevation; last 30 days or since install) with tape
  readings as dots, flagged service visits, air and out-of-water periods shaded, and the ground line. Edit: names, places,
  land cover and which site each logger is at, written to deployment_sheet.csv only (a rename through rename.R), with the change
  log and Undo; the datum is shown, set in Standard. Export: the field check report (HTML), daily water levels and plots (zip).
- Quality rules, out of water, clock and barologger corrections and corrections over a period are edited by hand only in the
  Workbench (wb_only, as in CS); removals drawn on Plot and explore are offered in the Workbench only. ?page= opens a Standard
  page from a link. Tests added.
- **Output changes**: none.

**Added (guides, 2026-10-22)**
- docs/WLR_quick_start and docs/WLR_how_to (.md, .html, .pdf): a first project page by page, and 20 tasks one at a time, each with a
  figure of the app and numbered markers. The figures come from a small project built from tests/golden (no site data):
  docs/guide_shots.R retakes them, docs/build_guides.R rebuilds the HTML and PDF.
- Reference guide: the quick start and the app section follow the pages as they are now (rail, Needs you, 7 Report); Needs you
  decisions are saved as they are made (the guide said they waited for Apply); U20 and U20L .hobo files need no CSV export.

**Changed (reference guide charts, 2026-10-22)**
- docs/charts.R draws the reference guide's three example charts from the worked example, so they agree with its numbers;
  axes say "water above sensor", each chart says it is an illustration, and the barologger values are labelled. The
  pipeline chart says "every time to the base zone" (it said UTC−7).
- **Output changes**: none.

**Changed (service-visit flag, 2026-10-22)**
- Readings within the service window (2 h) after a deployment's first reading are flagged service_visit, as those around a
  download already were: the logger settles in the well after it goes in. Test added.
- **Output changes**: yes, flags only. Each deployment's first 2 h of depth and pressure are flagged (kept, not removed); the
  values do not change. Golden outputs regenerated; they await a person's acceptance.

**Changed (Site page values, after a review of the guides, 2026-10-22)**
- "Change, 60 days" starts from the first settled reading: readings within the service window after a deployment's start (the
  logger settling in the well) are left out, and a record shorter than 60 days says "Change in the record" with the time it
  starts from. Test: R/summaries.R settled_change().
- "Manual vs logger" shows the signed median difference (logger − manual) and n; it showed the largest difference as ±.
- The level is named "water above sensor" (or "water elevation") on the Site page as everywhere else, and the first card is
  "Latest", not "now".
- Tape against logger leaves the largest difference blank for a deployment with one check.
- Manual levels and drift no longer gives drift as "1 to 3 cm a year" (no source); the reference guide lists the seeded
  quality limits, service window and out-of-water margin with the other ovid defaults that have no published source.
- **Output changes**: none (display only).

**Fixed (2026-10-22)**
- After a run with no problems and nothing to note, Needs you and the side panel showed "Error: ..." instead of their contents
  (an empty list of notes was built as a 1 x 1 matrix). Test: every page opens with no error on the golden project.
- The Problems card on the Site page linked to "Check the data", which is not a page; it opens Needs you. The Configuration page also named
  "Check the data" decisions; it says Needs you. Test: every link to a
  page names a page the app has.
- **Output changes**: none.

**Changed (folders under ~/Projects/Ovid, 2026-10-21)**
- Projects go in ~/Projects/Ovid/Projects/WLR when none is set (was ~/Desktop/Ovid_Projects/WLR).
- Default folders: raw data in ~/Projects/Ovid/Projects/WLR/raw; metadata and dGPS in the project (project/metadata, project/dgps); were ~/WLR/....
- Set-up: projects and raw data kept in the old Desktop folders are not found by default any more; open them from their new place.
- **Output changes**: none.

**Changed (finding the core, 2026-10-21)**
- The launcher and pipeline look for the shared core in OVID_CORE, core/ inside the app and ../core beside it only; the old
  ~/Desktop/Ovid fallback (and its Windows Desktop\\Ovid twin) is gone. The launcher's not-found message says to keep the app beside
  core/ or run Make_Portable.bat.
- Set-up: a core kept only at ~/Desktop/Ovid is no longer found; put core/ beside the app or set OVID_CORE.
- **Output changes**: none.

**Fixed (empty audit tables, 2026-10-21)**
- manual_check.csv, baro_suggestions.csv, baro_compare.csv, dgps.csv and dgps_history.csv are written empty when a run has none of their kind; before, fwrite warned and left the previous run's file in place (stale checks on the pages and in reports).
- **Output changes**: none for a run that has those tables.

**Changed (Nord from core, 2026-10-20)**
- R/plots.R takes its Nord colours from core (`nord_palette()`, OVID_SCHEMES$Nord) instead of its own copy; the values are the same.
- **Output changes:** none.

**Changed (failures reported, not hidden, 2026-10-20)**
- 10 failures now reported (approvals.csv, each part of a station report, the report axis limits); 29 defaults commented as safe. Check the data lists a deployment sheet or set-up table it cannot read (it used to stop quietly); Run and Run anyway show a notice when the set-up check cannot run.
- **Output changes:** none for readable projects; a part that cannot be read or made is now on the problem list.

**Changed (core say and shared helpers, 2026-10-20)**
- app.R uses core say() (it sets LOG and SAY_STEPS = 7) instead of its own copy.
- Clock corrections (core/time_corrections.R), the HOBO CSV rows and events (core/logger_files.R), the set-up editor, rule_info() and track_session() are core's. A correction with minutes that are not a number is now listed as a problem; a shift is audited as a change of the time, so the Audit page no longer counts shifted readings as dropped.
- **Output changes:** only for a project with a clock correction (its audit rows) or an unreadable correction row (now a problem).

**Fixed (decoded .hobo times, 2026-10-20)**
- A decoded .hobo file's clock offset now comes from the file itself (core hobo.R utc_offset_h, the launch time in UTC), then from its zone name. Files whose zone name was Eastern (or another the name list does not hold) were placed 2 to 3 hours off. **Output changes:** decoded .hobo files from loggers launched in a zone parse_offset does not know: times now right.

**Added (tests, 2026-10-19)**
- Reader samples for every format WLR reads: a Solinst .xle (a Levelogger Edge, first 48 records), and a HOBO U20 .hobo read directly and as its header, with its HOBOware export kept beside it: the .hobo decoder gives HOBOware's 1,564 times and every reading but the first and last within the export's rounding. tests/test_bad_files.R (damaged files, and a barologger with a gap, a late start, another time zone or interval, a logger in the air), tests/test_golden.R with tests/golden (a Levelogger and its Barologger, a tape check and drift applied: a whole run against accepted outputs), tests/test_formulas.R (water density against Tanaka et al. 2001; the compensation against Solinst's own software, within 3 mm; the rest hand-computed); all run by tests/run_tests.R. **Output changes:** none.

**Fixed (damaged files and deployments, 2026-10-19)**
- A logger with no deployment visit (no workbook, or a year left open) lost its last reading as outside_deployment: a deployment that ends at the last record now holds it. **Output changes:** such loggers keep one more reading, their last.
- A .hobo read directly (no CSV export) had no units, times or row count in files.csv: its readings were reported as an unknown pressure unit and, with no deployment window, left out as outside every deployment. **Output changes:** such loggers are now compensated.
- A text file that ends inside a row (no final line break) has that row left out and the file reported, not a value cut short read as whole. A raw folder whose water files are all empty or header-only stops with a message naming each file. **Output changes:** only for such files: the cut row is left out.
- A clock that jumps back by more than a day within one file (a reset) is found with core clock_faults(), as GT does: the readings after it leave as clock_reset (rule listed on the audit page; off with the reset-clock switch). Before, they were sorted in among the others at the times they carry. **Output changes:** only for such files: those readings are removed, with the reason.
- A HOBOware or Solinst CSV with a second header naming other columns partway (two exports joined) is read up to that header and reported, not read on under the first header's columns (temperature read as pressure). **Output changes:** only for such files: the rows after the second header are left out, with a problem naming the line.
- A cell the logger wrote as NaN is audited (logger_nan, the column and how many) instead of being left empty without a word. **Output changes:** none to the values; new audit lines.

**Changed (toggles, 2026-10-14)**
- Settings switches (tip-to-sensor offset, in-air limit, baro fill, in-air trim), plot layers and filters are toggles. The Workbench Whole record hatches the time between deployments grey, labelled not deployed, with dates, length and loggers in the tooltip. **Output changes:** none.

**Added (WLR backlog, 2026-10-14)**
- Workbench: a site with more than one deployment has a Whole record first in the tree: every deployment there in time order, whichever logger it was, with a serial column; the time between deployments stays empty. Corrections made on it go to the logger of each row. The Site page opens it. **Output changes:** none (the run already wrote output/corrected/<site>.csv this way).
- Workbench inspector: a missing value can be typed by hand with its reason (Corrections over a period, action set_value: fills missing values only, flagged hand_value, in the audit trail), or its run of missing values filled by linear interpolation through the period tool, only when asked. Values filled by interpolation are now flagged period_interpolate. **Output changes:** only where such rows are added; filled values now carry a flag.

**Changed (sidebar, 2026-10-14)**
- The Standard view's rail folds by stage: only the stage of the page shown is open, and a stage heading opens it (www/rail_stages.js). **Output changes:** none.

**Fixed (startup notices, 2026-10-14)**
- No "is missing column" notice at start for deployments.csv (measured_to), time_corrections.csv (mode) and datum_manual.csv (height_type, frame, epoch, geoid_model, geoid_N_m) written before those columns existed: a blank one means the default, so they are read as optional. **Output changes:** none.

**Added (corrections applied, 2026-10-10)**
- Corrections applied: a chip and pop-up in the top bar list every correction in the last run with counts (core applied.R); output/audit/corrections_applied.csv, also in exports and reports. **Output changes:** new file; summary.csv gains baro_bridged and values; period removals name their row in the audit reason.

**Changed (Plot and explore on the standard plot, 2026-10-09; plot and table standards A11)**
- One site on Plot and explore uses the standard plot (as CS): the same drag, click, zoom, keys, Save image and Save data.
  Drag selects a stretch and dragging up a panel's value axis narrows it to a band (the old box). The edits are on the bar
  above the selection: remove the points in the band, remove every value, out of the water (with why), logger
  went in or came out here; each needs a reason, goes to the same set-up table as before and has Undo. Tape checks and manual
  readings are diamonds, out-of-water and hand-removed periods are shaded grey, removed values grey crosses, flagged values
  gold rings, field visits dashed lines. Export plot (PNG) gives way to Save image.
- Output changes: none.
**Changed (one review list, project menu, time zone, 2026-10-09)**
- Needs you shows the one review list; Home's More section and "Worth a look" fold into Needs you and the set-up check; the Check the data and "Saved, and next time" steps fold into Needs you and Home. **Output changes:** none.
- Save settings is gone (settings save as they change). The Workbench Review queue tab is gone.
- Time zone: one core control in Settings; the unzoned-file offset field and the Raw files set-zone buttons are gone (the app still asks, and the time-zone table still applies). **Output changes:** none.
- Settings lists the projects; the project menu is in the top bar.

**Removed and folded in (approved mockup, 2026-10-09)**
- Loggers and metadata: the Logger list tab is gone; its columns (name, type, hang length, depths) are optional columns of the Deployment sheet. An older metadata.csv is moved in once and left in place. **Output changes:** none.
- Quality rules: Manual removals, and Field visits' drift and offset table, are rows of Corrections over a period (remove; drift_tape, drift_manual, drift_none, drift_keep). Older files are moved in once and applied once. **Output changes:** a removal of depth_m no longer blanks dtw and elevation worked out from it; existing period remove rows now run in the manual-removal step; * in an old row means all.
- Split here on Needs you writes two rows of the Deployment sheet instead of logger_splits.csv. **Output changes:** none.
- Settings: the tip-to-sensor offset switch is gone; the offset is always added where the hang length was measured to the tip (set it to 0, or measured_to to sensor, to leave it out). **Output changes:** only for a project that had switched it off.
- Settings: drift between tape checks is Off or Apply (the report-only choice is gone; an old one reads as Off). The tape limit (5 cm), the smallest offset applied (1 cm) and the one-check rule (held constant) are constants; which version a file carries is chosen at export (Drift corrected values), and the run always writes both. **Output changes:** none at the defaults; the export zip follows the export's Drift corrected values again.
- Settings: one level limit, Out of the water below, serves the out-of-water flag and the in-the-air check at a deployment's ends (the separate In the air below goes). **Output changes:** at the defaults the in-the-air check now uses 0.02 m, not 0.03 m.
- Settings: the physical constants and expert thresholds (Solinst factor, density, gravity, conductivity coefficient, baro gap, tape window, the uncertainty sigmas, barometric efficiency, casing limit) are under a folded Advanced section, same defaults. **Output changes:** none.
- Plot and explore: Drop these records is gone; Remove every value in this period does the same to the output. **Output changes:** none.
- Datum and dGPS loses the Logger against tape tab, and Field visits the second table (Measured against the logger); the tape comparison is on Field visits and manual measurements on Plot and explore. **Output changes:** none.
- Barometric: the All years table and Use the suggestions are gone; a year with no saved groups opens with the suggestion in the pickers and Save choices puts it in place. **Output changes:** none.
- Reports and export: one export (sites, values, time step, layout) with a Format choice: ZIP package, one CSV, one file per site, or a report. Approvals are set there (no longer under Hydrology and uncertainty). **Output changes:** none.
- The Conversion check and Conductivity pages are gone: conductivity and every conversion step (raw pressure, water pressure, baro, water minus baro) are series on Plot and explore, and the formulas are in Reference. **Output changes:** none.
- Loggers and metadata loses the Problems and Runs tabs (problems are on the Set-up check and Needs you, runs in the audit trail). **Output changes:** none.

**Fixed (review items, 2026-10-09)**
- Run saves unsaved edits in every set-up table first, the logger list and the tables added since (manual levels, other baro records, approvals and the rest) included; it asks about set-up problems with the shared question (core setup_gate). **Output changes:** none.
- Summaries help follows the water year start in Settings; the Barometric page says a processing year and its baro groups run from one 15 September download sweep to the next. **Output changes:** none.
- The tape limit on Needs you and the site dashboard is the one the run's tape check uses (tape_warn_m, 5 cm), not a fixed 5 cm and 2 cm. "See the tape check" opens Field visits, where the tape table and Keep are. **Output changes:** none.
- Field visits lists the sites of the deployments too, so a project with only a logger list (no workbook) has sites and a table. **Output changes:** none.
- The export zip takes its drift-corrected values from the export's own choice (Drift corrected values on Reports and export), like the other export forms. **Output changes:** none at the default (both versions).
- Recent tabs in the Workbench show the page titles of the set-up flow, not their ids. **Output changes:** none.
- The configuration zip carries the logger list, the Check the data decisions and the Automatic corrections switches; "Also apply its settings" applies every setting in it, not only the folders. **Output changes:** none.
- Stale text: the Get started steps, where the run log is, where each automatic correction is changed, and the Automatic corrections step now shows how many switches are on. **Output changes:** none.
- The problems link in the Workbench status bar opens the Set-up check, as the Standard one does. The audit explains readings in the air, drift corrections and corrections over a period. **Output changes:** none.
- Raw files are counted the same way on Home, the site dashboard and the Workbench (.csv, .txt, .xle, .hobo, without ._ copies). **Output changes:** none.

**Fixed (review decisions and set-up notice, 2026-10-09)**
- Check the data: Keep is stored with the review queue's decisions (config/review_decisions.csv) and the item leaves both lists; Flag works (kept there as flagged).
- A run reads review_decisions.csv: a flag decided not a problem stays in flags.csv marked `accepted` and leaves the corrected files' and exports' flag columns. flags.csv is written before the corrected files.

**Fixed (damaged run record, 2026-10-09)**
- A damaged output/audit/run_manifest.csv no longer stops the Set-up page (and the Raw files page in GT and WLR) with an error; it is read as empty. **Output changes:** none.

**Removed (unused code, 2026-10-09)**
- trim_deployment(), in_spans() (qc.R) and match_serials() (metadata.R): never called. WLR does not cut records at the deployment
  dates; the ends of a deployment in air are found by the out-of-water check. **Output changes:** none.

## 0.12.0 (2026-10-10), needs core 1.15.0

**Changed (sample tests, 2026-10-09)**
- Sample tests: a new or changed sample fails until accepted (tests/samples/accepted.csv); hand-checked values in reference.csv. **Output changes:** none.

**Added (Convert page, 2026-10-09)**
- Convert page in the tool rail: units, decimal degrees and DMS, UTM (shared core conversions). **Output changes:** none.

**Changed (UTM zone and time zone, 2026-10-09)**
- Settings has a UTM zone, used for the dGPS survey points and the NetCDF site positions; before, both assumed zone 10.
- Labels and the zone question use the time zone from Settings. Unit conversions go through core convert.R.

**Output changes:** none with zone 10 (the default).

**Changed (errors reported, 2026-10-09)**
- An audit file that cannot be read during an export, or a site position that cannot be converted for NetCDF, is listed as a problem instead of being left blank with no notice.

**Output changes:** none.

**Changed (packages, 2026-10-08)**
- The app and its pipeline no longer install packages when they start: a missing one is named, with how to get it (the launcher installs the versions in renv.lock). **Output changes:** none.

**Changed (code layout, 2026-10-08)**
- app.R from 343 to 221 lines: its helpers moved to pages/fct_outputs.R (reading the outputs), pages/utils_tables.R (theme and table style) and pages/utils_setup.R (set-up table editors), sourced in the same place. Code unchanged line for line. **Output changes:** none.
- The Nord CSS (app.R) is www/nord.css; the text is the same character for character. **Output changes:** none.

**Changed (code layout, 2026-10-08)**
- app.R split from 1409 to 357 lines: each server section is its own file in pages/ (sourced inside the server, same order),
  and the interface is pages/ui.R. Code unchanged line for line. **Output changes:** none.

**Added (2026-10-08)**
- Site page: Export of the site's deployments table as CSV (the rest of the approved site dashboard was already in place). **Output changes:** none.

**Changed (2026-10-08)**
- Before import: "Import metadata (CSV)" opens Loggers and metadata, where a CSV or Excel file is imported and its columns matched. **Output changes:** none.

**Changed (2026-10-08)**
- Errors under their field in the Workbench dialogs; correction buttons say why they are greyed; a Columns picker on every wide table. Moves found by a jump in water level are suggested in Needs you. **Output changes:** none.

**Added (2026-10-08)**
- Group the logger list by serial number, deployment, download or raw file (Loggers and metadata and the Workbench tree); moves found in the records in Needs you;
  Rename and Duplicate in the projects menu. **Output changes:** none.

**Added (2026-10-08)**
- Barometric > Offset and drift: the sites each barologger check changes, listed before a run applies it. **Output changes:** none.

**Changed (2026-10-08)**
- Only the raw folder is needed: with no project folder the app uses ~/Desktop/Ovid_Projects/WLR/Untitled; no metadata is needed
  (loggers go by serial). Test: `tests/test_no_metadata.R`. **Output changes:** none.

**Added (UI design, 2026-10-08)**
- Before import: a drop area, a checklist of what compensation needs with each item's state, and blank template tables. Reference
  page; Workbench pipeline tabs; switching views keeps the site. **Output changes:** none.

**Added (set-up Workbench design, 2026-10-08; core workbench 0.9.0)**
- Workbench: every set-up table is a spreadsheet with a formula bar; **Correct a period** in the cell bar; **Needs you** at the top
  right; the **Review queue** tab; a "WLR processing" section in the tree that opens the app's own steps.
- Corrections over a period apply to the logger's pressure and temperature before barometric compensation, to the depth before the elevations are worked out, and to barologgers before they are used (Quality rules > Corrections over a period).
  **Output changes:** none until a project has rows in period_corrections.csv.

**Changed (set-up flow, shared core shell 1.2.0, flow 1.0.0, tsview 1.0.0, workbench 0.8.0)**
- The numbered set-up flow, the project switcher, the information panel, Check the data and the Standard view plots (see core
  CHANGELOG); table headings shown as words with units (`ovid_colnames()`).
- Workbench: units under the grid headings, quality-rule range limits on the chart, chart selection statistics in the inspector.

**Fixed (run-through on the Mac, 2026-10-08)**
- The app no longer greys out after an error in a handler, notices a deleted output folder, and shows damaged set-up tables with
  their columns restored (core). Pending removals are drawn only on their own parameter in the Workbench chart.
- Site dashboard: a clash of two variables named k (the plot cache key and a pressure ratio) broke the plot when a removed level
  had to be shown as a ghost.
- Saving a precipitation file no longer makes the next run redo every logger (it is a display setting and left the cache key).
- Pages no longer break when no deployment was processed (every logger waiting in Needs you): empty output tables keep their columns.
- Check the data: a flag without a time is left out instead of breaking the page.
- New Configuration page (as CS and GT): export every set-up table and the settings as one zip, import a zip, CSV or workbook.
- A U20 or U20L .hobo with no HOBOware CSV is read directly (core hobo.R) instead of being set aside.
  **Output changes:** loggers that had only a .hobo download now have records; nothing else changes.


**Added (projects, renames, report layout)**
- Projects list on Home (core `projects.R`).
- Rename a site (or barometric station) everywhere (Loggers and metadata > Rename; core `rename.R`).
- Report layout on the Export page (core `report_options.R`): titles, file names, a line under the title, who prepared it, sections and axes; water elevation shares the span between sites, each at its own level.
- The deployment sheet fills what the logger list leaves blank; differences are listed in the set-up check.

**Output changes:** none.

**Added (automatic corrections list)**
- Settings: an Automatic corrections list (core `corrections.R`) of everything a run changes in the data on its own, with
  what each does, whether it is on, and where it is switched; it adds a switch for leaving out reset-clock records (on by default), and switches for leaving out stray records, which had no control in the app. Each run log lists them.

**Output changes:** none.

**Added**
- Needs assessment, second batch (medium items), on a new page, Hydrology and uncertainty (`R/hydro.R`); nothing here changes
  a reading:
  - Uncertainty budget (`audit/uncertainty.csv`): the standard uncertainty of each deployment's depth, depth to water and
    elevation from the logger's stated accuracy (new `logger_accuracy.csv`, seeded with typical values for HOBO U20/U20L and
    Solinst models), the barometric record (a fill-in counts for more), the water density, the spread of the tape checks and
    the reference survey, added in quadrature. Monthly and water-year summaries add `sigma_m`.
  - Barometric efficiency (`audit/barometric_efficiency.csv`): hourly changes of depth regressed on changes of air pressure
    at lags up to a day (regression deconvolution); a well that answers the air pressure, at once or with a delay, is listed.
  - Casing movement (`audit/casing_movement.csv`): the casing's height above the ground (TOC_veg) between visits; a change
    over 2 cm is reported as frost jacking or ground movement (a problem line too).
  - Reference points that follow their surveys in time: Settings > "Follow the surveys in time" interpolates a deployment's
    reference elevation between surveys, so the elevations of subsiding ground sink with it instead of stepping.
  - Water table against the ground (`wt_ground_m`, a new value in plots, summaries and exports): from the T-coupler to
    vegetation height of the visit (T_veg), else from a surveyed ground point (GS).
  - Hydroperiod (`summaries/hydroperiod.csv`), hydraulic gradients between pairs of wells with their uncertainty (new
    `well_pairs.csv`; `summaries/gradients.csv`) and recharge by the water-table fluctuation method (new
    `specific_yield.csv`; `summaries/recharge.csv`).
  - Approvals (new `approvals.csv`): a site's record is approved up to a date, provisional after it; every export carries
    an `approval` column.
  - NetCDF (Reports and export > ZIP: NetCDF too): each site as CF-1.10 / ACDD-1.3 NetCDF with every value's WMO code,
    uncertainty and approval, times in UTC (core `standards.R`). The export readme lists the processing levels.

**Fixed**
- On a project with no outputs yet, the Barometric page's chart stopped with an error, and the Workbench tried to load a record before one was chosen (found by the click-through tests).
- Datum and dGPS > Logger offsets no longer stops its model list on a project with no logger offsets yet.
- Clock drift: a row of `time_corrections.csv` with `mode` drift spreads a clock error found at download over its span (no
  shift at the start, `shift_minutes` at the end), the USGS proration GT uses for RBR loggers; also in the Workbench's Clock dialog.
- Heights and frames: survey points keep their ellipsoidal height, elevation and coordinate system (Emlid's CS name). A point
  with only an ellipsoidal height becomes an elevation with the geoid separation of the same survey's other points
  (H = h - N); ellipsoidal heights are never mixed with elevations at a site; a site surveyed in different frames
  (NAD83(CSRS), WGS 84, ITRF) is listed as a problem. Elevations typed by hand take optional `height_type`, `frame`, `epoch`,
  `geoid_model` and `geoid_N_m`, shown with the elevation used.
- Other barometric records as the last fill-ins (`external_baro.csv`, Barometric page): station pressure from any CSV, a
  Campbell climate station's export for instance, in kPa, hPa, mbar, Pa, mmHg or inHg and its own time zone, brought to the
  barologgers' elevation with the hypsometric equation when both elevations are given, then shifted onto the primary's level
  and flagged like every fill-in.
- Logger list (Loggers and metadata > Logger list): optional metadata for when there is no WL_Metadata workbook, or to add
  to it. Only the serial is needed; a name, site, year, type (Baro makes a barologger), logger model, install and visit dates,
  hang length (cm), position, land cover and notes are used when given, and a row without a year applies to every year the
  logger has files. Start from the loggers found, paste rows from Excel or import a CSV or Excel file (columns matched by
  heading), and rename, hide or add columns with Columns. Where the workbook lists the same logger and year, the list's
  filled cells win and its visit is added. A change to a logger's row redoes that logger only.
- Paste and Import in every set-up table.
- Workbench interface (preview), `workbench/` on core `workbench.R`: an additional, more detailed view of the same project with
  every process of the Standard interface, in WLR's Nord colours.
  - Every Standard page runs inside the Workbench on the Standard server (`server(embedded = TRUE)`): home, plot and explore,
    barometric, conversion check, conductivity, deployment history, datum and dGPS, field visits, audit trail, reports and
    export, set-up check, raw files, loggers and metadata, quality rules, clock checks, settings. They are listed under Pages in
    the tree and open as tabs.
  - Data: the tree lists every deployment by site (year and serial) and every barologger. The selected parameters of one record
    are charted over a spreadsheet grid; the inspector shows the selected value, its state (passed, flagged, removed, saved for
    the next run) and its lineage: the file and raw reading, the serial it was stitched into, the barologger it was compensated
    with (primary, secondary or a fill-in, and its shift), the conversion, and the rule or removal that took it. The deployment's
    hang length, offset, reference elevation and barologgers sit beside it.
  - Selecting works as in CS: cells, records (a time), parameters (a heading), drag, shift and cmd/ctrl, keys; the chart
    highlights the selection, zooms (drag, wheel, buttons) and selects (shift-drag, click).
  - Corrections, with the same rows Plot and explore writes: **Remove** (`manual_removals.csv`, one row per logger and run of
    records; a depth, elevation, depth to water or water minus baro is removed at its source, the pressure; R or Delete),
    **Restore** (deletes the manual removals and out-of-water periods that cover the values), **Out of water**
    (`out_of_water.csv`), **Drop records** (whole records), **Clock** (`time_corrections.csv`), **In / out dates** (a
    `deployments.csv` row: the logger went in after the selected records, or came out at the first of them), **Measurement**
    (`manual_measurements.csv`), and **Open the quality rules** of the parameter. The grid and chart mark saved corrections
    that the next run applies.
  - Set-up tables in the tree open the Standard page and tab that edits them. Import data holds the folders with a scan of new
    and changed files and the set-up check; Run is the Standard run.
- Choosing the interface: **Workbench** in the Standard title bar (it opens the deployment shown on Plot and explore),
  `?ui=workbench` / `?ui=standard` in the address, else `OVID_UI`, else the `ui` setting. Standard is the default.

**Changed**
- Deployment sheet (core): Loggers and metadata > Deployment sheet, with "Against the data". Its rows become one logger-list row
  per season (installed: the season after; removed: that visit's season). Declared rules for clock corrections (mode shift or
  drift) and manual removals. "Run anyway" is recorded in the run log.
- Fixed: two or more rows in datum_manual.csv (or an emptied one) stopped every run; a baro_corrections.csv row naming an
  unknown barologger stopped the run (now a problem). Solinst CSV with blank lines or a repeated header block, and HOBOware CSV
  with blank lines, now read. Guardrails: see core.
- Files not read before are read in parallel (core `par_map()`): the first run on the example data took 204 s instead of
  268 s. HOBOware headers, file listing, copies, gaps, flags and report helpers use core code (output unchanged); macOS ._
  files are no longer listed.
- Run happens in the background (core `runner.R`): the app stays usable, a box at the bottom right shows the step, the logger
  or deployment being worked on, and Cancel. Rescan and the time-zone question use it too.
- Every run leaves a log in `output/logs/`, and the lifebuoy in the top bar saves a troubleshooting zip (core). Tests now also read real sample files and click through every page in a browser.
- Each cached step is keyed on the code it runs (core `code_fingerprint()`, `STEP_HASH`), not on every file: an edit elsewhere no longer redoes it. The first run after this redoes everything once. `read_lines_any()` is renamed `wlr_read_lines()` (it no longer replaces core's).
- No metadata workbook is normal: it is no longer an error in the set-up check (a note), or a problem for each logger in the
  run; the metadata folder is marked optional. A missing dGPS folder is a note too.
- A run redoes only what an edit can change. Each logger's stitched record is kept (cache/stitch) and read back while its
  files, clock corrections and settings are unchanged. Each water logger's deployments are kept (cache/logger) and read back
  while its record, deployments, workbook rows, the quality rules, manual removals, out-of-water periods, drift rows and manual
  measurements that apply to it, the settings and the barometric records it was compensated with are unchanged: a removal on
  one logger redoes that logger only; a removal on a barologger redoes the water loggers it compensates. The corrected data of
  a site whose loggers were all reused is copied (cache/corrected). The agreement between barologgers is worked out once for
  each set of them and kept while their records are unchanged (it was worked out again for every year: half of a run on the
  demo project). Run with nothing changed on the demo project: 20 s before, 6 s now.
- The message at the end of a run says what was redone, for example "Redone: 1 of 4 water loggers; the rest was unchanged
  and reused."; `run_manifest.csv` counts `loggers_stitched_reused`, `water_loggers`, `water_loggers_reused` and
  `sites_corrected_reused`. Rescan on Raw files also forgets the selected files' loggers as stitched and compensated.
- The set-up tables use the editor shared by every app (core `editor.R`): a table open in both interfaces, or in two windows,
  takes up a version saved in the other within two seconds when it has no unsaved edits, and asks before it overwrites one
  when it has. Corrections added from a page start from the saved version.
- The Standard pages are built by `std_pages()` (with `std_head()`, `std_css()` and `std_sources()`), and both interfaces
  build their editors from one list (`SETUP_TABLES`); the Standard interface looks and works as before. Started from
  `Ovid_WLR.bat`, the app stops when the last tab of either interface closes.

**Fixed**
- The set-up check read the dates of manual removals, out-of-water periods and clock corrections as a column in the file date
  styles, so a column mixing dates and date-times was reported as unreadable although the run reads it; it now reads each
  cell as the run does.
- A project whose metadata folder held no workbook disconnected the app after a run: the Field visits list read an empty
  metadata table (`req(nrow(...))` passes on 0). The same guard on Deployment history and Reports and export.

**Output changes**
- Only where the new tables are used, or where a site had both ellipsoidal heights and elevations (the ellipsoidal ones are now left out).
- None: every output file of the demo project is the same, row for row, with and without the caches, and after each kind of
  edit the incremental run gives what a run from scratch gives.



## 0.11.0 (2026-10-06), needs core 1.14.0

**Added**
- Tip-to-sensor offset. `logger_offsets.csv` is seeded from the makers' specifications: HOBO U20 and U20L 0.0125 m (Onset:
  distance from sensing element to tip 1.25 cm). Solinst rows (Levelogger 5, Edge, Junior, LTC, Gold) are listed with no
  distance, because Solinst marks the sensor with a machined line rather than giving one in text; measure it once and type it in.
  `model` is now a pattern, first row first, and a `source` column says where each value came from. A project still holding
  the old all-zero table gets the seeded one on the next run (backed up in config/history).
- What the hang length is measured to: Settings (*the tip of the logger*, the default, or *the pressure sensor*), and a
  `measured_to` column (tip or sensor) on Deployment history. A row there with a site and no serial applies to every logger
  at that site. The offset is added only where it is measured to the tip.
- A form on Datum and dGPS > Logger offsets: pick a model (or one serial), then a known offset from the drop-down or *Manual
  measurement* with the distance typed in cm. It writes the row (replacing the one for that model or serial) with its source.
- A switch in Settings to leave the offset out altogether.
- The applied offset, `measured_to` and where the offset came from are shown on Deployment history, Datum and dGPS, the
  conversion check, `summary.csv`, `deployments.csv` and the run and site reports.

**Output changes**
- HOBO U20 and U20L deployments measured to the tip gain 1.25 cm: water elevation is 0.0125 m higher, depth to water
  0.0125 m smaller, and the tape-check difference moves by the same amount. Depth above the sensor is unchanged.
  The old model rows did not match Solinst files (their model reads `LT_EDGE`, `LT_Gold`), so Solinst output is unchanged
  until a distance is entered.

## 0.10.0 (2026-10-06), needs core 1.14.0

**Added**
- Tape against logger: every deployment with a tape check is compared, drift on or off. A median difference above 0.05 m
  (*Settings*, `tape_warn_m`) is more than drift usually explains, so it is listed as a likely metadata error (hang length, logger
  offset, reference point or visit time) with a hint. One line goes on the problems list; the deployments are on Field visits,
  where they can be adjusted (Deployment history, Datum and dGPS) or kept as they are (*Keep selected*, which adds a `keep` row
  to `drift_corrections.csv`). `audit/tape_offsets.csv` lists them. Nothing is changed.
- Every quality rule has a `rule_id`; `flags.csv` ends with `rule_id`, `qc_code`, `app`, `run_id`.

**Output changes**
- New file `audit/tape_offsets.csv`, one problem line when deployments differ, and four columns at the end of `flags.csv`.
  Values are unchanged.

## 0.9.0 (2026-10-06), needs core 1.13.0

**Added**
- Base time zone can be set to UTC-6 to standardise every record; a new *Zone of files that state none* setting (blank = the base zone, as before); if no file states its zone the app asks which zone before running. Defaults unchanged: output identical on the real data.
- Drift and offset correction, off by default: report the tape offsets only, or apply them (prorated linearly between tape checks,
  only where the largest is at least 0.01 m), or apply an offset typed in `drift_corrections.csv`. The logger's values are kept;
  corrected values go in `depth_m_corr`, `elev_m_corr`, `dtw_m_corr` with `drift_offset_m`, and every export can give both, the
  original only or the corrected only. `audit/drift_corrections.csv` lists what was done.
- Bulk export: one corrected-data file per site, all sites in one file and a readme.
- WMO quality codes (`_qc` columns) in `corrected/` and exports, the default; the letters remain a choice.

**Changed**
- Spike, flat-line and flag runs use the shared core functions.

**Output changes**
- `corrected/` and the export zip gain `_qc` columns. With drift off (the default) nothing else changes; this was checked on the
  2023 to 2025 data.

## 0.8.0 and 0.7.x (2026-10-05)
- Changes between 0.6.1 and 0.8.0 are not in the git history yet; see the WLR guide for the current behaviour.

## 0.6.1 (2026-10-05)
- Reads Latin-1 `.xle` files and runs without a workbook; rerun cache with Rescan.

# ovid changelog: all apps

The whole bundle at a glance, newest first. Each app and the core have their own `CHANGELOG.md` with the detail.

## Unreleased: v1.1.0 candidate (core 1.16.0, CS 1.12.0, WLR 0.13.0, GT 1.9.0, GS 0.6.0, RS 0.7.0; not tagged)

**Added (guides from the launcher, 2026-12-26)**

- The ovid launcher has a Guides button beside Quit. It opens the page of all guides, or the system overview when only
  the apps' folder is there.
- **Output changes:** None.

**Fixed (CS days, 2026-12-25)**

- CS counted a record stamped 00:00 for the day that starts then. A logger stamps a record at the end of its interval, so it
  now counts for the day that just ended. The loggers' own daily tables, stamped 00:00 the next morning, were listed one day
  late and are now on the day they describe.
- **Output changes:** Yes. CS's daily values can change by one record, the values of the loggers' own daily tables move to
  the day before, and monthly and yearly values can change with them. See `CS/CHANGELOG.md`.

**Fixed (WLR barologger groups, 2026-12-25)**

- WLR put a site added to a season into that season's first barologger group, even one from another study area at another
  elevation. It now finds the group that fits, or makes one, and warns where the air pressure used at a site steps from
  one season to the next.
- WLR no longer drops the depths of years in which a barologger recorded every 6 hours, when it was later set to record
  more often.
- A WLR barologger that later went into the water is now a water logger in that year when you add its deployment. Before,
  the deployment was dropped without a word and the water record counted as air pressure.
- **Output changes:** Yes. WLR readings of such years get the depths they lacked. Other depths can change by a constant
  where the run chose the barologger itself; groups that are already set are left as they are. See `WLR/CHANGELOG.md`.

**Fixed (CS error codes, 2026-12-24)**

- CS removes a logger's error codes (7999, -7999, 6999, -6999) before the corrections over a period. An offset or scale could
  turn a code into a value that stayed as a reading. Stations without such corrections come out the same.

**Fixed (WLR .hobo files left out without a word, 2026-12-24)**

- WLR set a U20 `.hobo` file aside for any export with the same serial number, even another year's. It now reads the file
  unless an export holds every one of its readings. Files with an interval of 0 or an earlier launch time are read at the
  right times.
- **Output changes:** WLR can gain readings, and depths where a barologger's file had been left out. See `WLR/CHANGELOG.md`.

**Fixed (editor saves and scrolling, 2026-12-16)**

- A failed save keeps edits pending. GS and RS long tables now draw 28-pixel rows in Shiny. GS preserves heights on reversed lines and checks elevation IDs.

**Added (GS Reference and imports, 2026-12-16)**

- GS shows survey plots from Reference and checks electrode fields in the table import preview.
- **Output changes:** No change to processing. Other apps keep their existing Reference controls.

**Fixed (run recovery, 2026-12-16)**

- Linux checks process age using boot ticks. Final journal errors release the project lock.
- Crash injection now lives in test children only.
- **Output changes:** None. An interrupted run still uses its recovery journal.

**Fixed (project table writes, 2026-12-16)**

- Checked project edits before writing through linked folders. GS reads missing settings as defaults when browsing.
- **Output changes:** None for ordinary projects. An unsafe destination stops the edit before writing.

**Fixed (CR10X Match, 2026-12-16)**

- CS saves pending edits under the existing project lock. A failed or conflicting save stops matching.
- **Output changes:** Matching now uses the edited table. Existing outputs are unchanged until matching runs again.

**Release stability (2026-11-03).** Raw folders protected through links and hard links in every write path (runs, recovery,
page actions in CS and RS); one run at a time by an authoritative lock; recovery after an interruption journalled, resumable
and checked byte for byte; CS program files read without running code; GS catalogue imports open as new copies; the RS
shareable viewer shows project values as text and leaves local folders out by default. **Output changes:** GT active-layer
results gain `alt_lower_m`: a year where thaw went below the deepest sensor reading is now a lower bound, not an exact ALT
(rerun GT projects with deep thaw); WLR barologger agreement now works for loggers recording off the hour (rerun WLR
projects whose barologgers record at :15 or similar; others unchanged). A run on a drive that cannot clone files no longer
updates output over 2 GB in place without a copy: it stops and says why. Install and upgrade: docs/INSTALL.md.

**GitHub checks (2026-11-12).** The Mac jobs run on `macos-15`: GitHub no longer offers `macos-14`, so the Mac test job
failed before starting (run 43353605623).

**Fixed (safety fixes gate 1, 2026-11-03).** CS logger programs can no longer run code when read; a run can no longer
write into a raw folder through a link; two runs can no longer hold one project's lock; an interrupted run's recovery
never puts back a partial or outdated copy. A run with finished output that cannot be copied first now stops instead of
updating in place. Details in core/ and CS/ changelogs. No output changes.
Follow-up the same day: linked project roots and hard links, RS saved sources, recovery at start-up and WLR Rescan
under the same checks; resumable and content-checked restores; CRBasic counts and sizes bounded.

**Fixed (window sizes, second pass, 2026-11-02; approved by M).** All five apps (RS included) checked at 760, 900, 1920 and
2560 px: number tiles no longer split numbers, the top bar fits 760 px, help text keeps a readable line on wide screens,
Workbench actions stay out of the Inspector, GT's contents panel keeps its width. Core CSS only; no output changes.

**Fixed (narrow windows, 2026-10-31).** Every page of CS, WLR, GT and GS checked at 900 to 1440 px: rail, top bar,
Workbench, tables, buttons, Simple tiles and GS GPR processing no longer run out of their boxes or scroll sideways.

**Changed (one look and one name, 2026-10-30; approved by M).** Core: one table style, numbers right-aligned, button and
input sizes, legends at the top; CS, WLR, GT and GS: the name written "ovid" wherever a user reads it ("ovid // CS" in run
logs and export READMEs, the GS catalogue, the core-not-found message). RS keeps "Ovid Core // RS" until its thread's
work is in. See each CHANGELOG.

**Changed (text sizes and contrast, 2026-10-30).** All five apps: tables, rail labels, row numbers, value-box numbers and Simple's steps on one type scale (11 / 12.5 / 13.5 / 14 / 26 px); muted and subtle text at 4.5:1 or more in every colour scheme (core shell.R tokens). Screens only; no output changes.

**Fixed (tests on GitHub, 2026-10-29).** The Linux tests run R as build/renv.lock pins it (4.6.1), not the latest release: when "release" moved to R 4.6.2, two RS checks (the ignore-rule rebuild and the golden project) failed there with no change to ovid. RS under R 4.6.2 is checked when the lockfile moves to it.

**Fixed (Mac runtimes, 2026-10-29).** A runtime on a Mac without R installed read no time zones (local times fell back to UTC with a warning): its bin/R still named the installed R's share folder. It now uses its own, and the build and build/check_runtime.R stop when a time zone does not resolve. **Output changes:** none where R is installed.

**Added (runtimes for Intel Mac and Windows, 2026-10-29).** build/make_runtime_mac.sh --arch x86_64 makes ovid-runtime-mac-x86_64 (370 MB, 176 MB packed) from CRAN's notarized installer, also on Apple silicon under Rosetta; build/make_runtime_win.ps1 makes ovid-runtime-win-x64 for "Open ovid.bat". All three take the lockfile's exact package versions from the dated snapshot in build/snapshot.txt. build/check_runtime.R starts the five apps from a clean copy and checks each page; .github/workflows/runtimes.yml builds and checks all three on their own systems and runs every suite with each. make_runtime_mac.sh copies the installed R only when it is the arch and R version wanted, else unpacks CRAN's installer. **Output changes:** none.

**Added (portable R for Mac, 2026-10-29).** build/make_runtime_mac.sh makes ovid-runtime-mac-arm64 (R 4.6.1 and the pinned packages, 437 MB, 192 MB packed) that runs from any folder; "Open ovid.command" uses it as runtime/ when present, else the installed R. The runtime is built, not committed.

**Added (launcher, 2026-10-29).** "Open ovid.command" opens one launcher window for all five apps (core/launcher_app); the per-app .command files stay for now.

**Changed (launchers, 2026-10-29).** The launcher window and console of every app read "ovid // <APP>" (they read "Ovid Core // <APP>").

**Fixed (top bar, 2026-10-29).** The top bar of every app fits its window down to 1024 px: the corrections chip is cut short, then shown as numbers only, before anything else; the view switch and Settings stay whole.

**Changed (folders under ~/Projects/Ovid, 2026-10-21).** Projects, raw archives and demos moved from the Desktop into ~/Projects/Ovid/Projects/<app> (CS, GS, GT, RS, WLR, demo, test_samples). The default projects folder, the GS and GT raw defaults and RS's project folder follow; the ~/Desktop/UAV_project fallback is gone. **Output changes:** none.

**Changed (finding the core, 2026-10-21).** All five apps find the shared core through OVID_CORE, core/ inside the app or ../core beside it; the old ~/Desktop/Ovid fallback is gone (Ovid now lives in ~/Projects/Ovid), with a core test to keep it out; a core kept only at ~/Desktop/Ovid must move beside the apps or be named in OVID_CORE. The dead "Ovid ERT" Finder alias at the repo root is removed. **Output changes:** none.

**Changed (2026-10-20).** Colours follow the colour scheme: GS map, GPR and pseudosection colours and GT's scan table take the palette of the scheme picked in Settings > Colours; WLR's Nord colours come from core. GS's Greys pseudosection scale runs from the scheme's panel ground to its text; the scientific scales (Spectral, Viridis, GPR Grey and Blue-white-red) stay fixed and map labels on satellite imagery stay white. A core test fails on any other fixed colour. **Output changes:** none in each app's own scheme (GS red and violet as lifted for contrast); other schemes draw in their own colours.

**Changed (2026-10-20).** Read failures that used to be silent are reported: core and every app now put a failed read of a set-up table or a missing report part on the problem list (try_or), the Run buttons say when the set-up check could not run, and every remaining silent default has a comment saying why it is safe. **Output changes:** none for readable projects.

**Changed (2026-10-20).** One say() in core for every app (CS, WLR and GT dropped their copies). Maps with nothing to show open on the whole world instead of a fixed field region (CS station map, GS transect map, RS flight and GNSS maps), and example coordinates in the apps are a neutral place. Helpers the apps had copied are in core once: clock corrections (CS, WLR, GT), the HOBO CSV rows and events (WLR, GT), and set-up and Workbench helpers (CS, WLR, GT, GS, RS). **Output changes:** none for the test projects; a clock correction with an unreadable date or minutes is now listed as a problem in CS and GT, WLR no longer counts shifted readings as dropped, and GT reads a joined HOBO CSV up to its second heading, as WLR does, listing the rest as a problem.

**Changed (2026-10-17).** GS has a new icon (a GPR trace above an ERT section) in both interfaces, browser tabs, platform icons and documentation banners. The other four app icons are unchanged. **Output changes:** none.

**Renamed.** ERT is now GS (geophysical surveys), since it covers GPR as well as resistivity. Projects made as ERT open
unchanged; ERT stays the name of the resistivity side of the app.

## 2026-10-10: first release, v1.0.0 (core 1.15.0, CS 1.11.0, WLR 0.12.0, GT 1.8.0, ERT 0.5.0, RS 0.6.0)

**Renamed.** The bundle is now Ovid (it was Dorsal). Nothing works differently; every name changed with it: the folders `Ovid_Apps` and `~/Desktop/Ovid_Projects`, the launchers (`Ovid_<APP>.bat`), the `OVID_CORE` environment variable, the project marker `.ovid_project` and the log folder `~/.ovid`.

**Across the system.** Only the raw data folder is needed; without a project folder each app uses
`~/Desktop/Ovid_Projects/<APP>/Untitled`. A shared set-up flow and set-up Workbench (spreadsheet tables, corrections over a
period, Needs you, a review queue) with spreadsheet-style tables, foldable and floating side panels, and per-app colour schemes.
Projects can be renamed and duplicated. A Convert page (units, decimal degrees and DMS, UTM) in every app's tool rail, using one
cited set of conversions in the core. The time zone is a setting in every app (default UTC-7), and the UTM zone a WLR setting
(default 10). Errors that used to be swallowed are now reported, and exports may gain `problems.csv`. No site-identifying data is
left in the code, tests, docs or history; reader sample tests fail on a new or changed sample until a person accepts it. Packages
are pinned in `renv.lock`, and every suite runs on each push.

**By app.** CS: Standard home, set-up flow and corrections over a period. WLR: water year from 1 October (a setting), U20L
accuracy by range, before-import checklist and barologger checks. GT: `depth_positive` setting for sensors above the ground; TTOP
and the conductivity ratio removed; empty and unreadable files skipped. ERT: opens on Home, with a project Stack tab and an
ERT | GPR switch; GPR is split into Map, Lines and Processing (flows, picks and markers saved in the project). RS: Map and
Timeline pages, flight summary cards and checks, drone photos only, and senseFly eMotion logs and missions decoded without eMotion.

**What users must do.** Check the time zone (and in WLR the UTM zone) under Settings if the defaults do not fit. In GT, set
*depth positive* if depths are written upward.

**Output changes.** GT `n_factors.csv` loses the four TTOP columns. WLR summaries, hydroperiod, recharge and season plots use
the 1 October water year. RS: non-drone photos leave the catalogue, and flights gain positions from logs. Elsewhere values are
unchanged with the default settings.

## 2026-10-06: core 1.14.0, CS 1.10.0, WLR 0.10.0, GT 1.7.0, ERT 0.4.0 (RS 0.5.0 unchanged)

**Across the system.** Rule tables give every row a lasting `rule_id`, and `flags.csv` in CS, WLR, GT and ERT ends with the same
columns (`rule_id`, `qc_code`, `app`, `run_id`; ERT has no `qc_code`).

**By app.** CS: default spike and step limits for new projects, and a button that fills them into an existing project. WLR: tape
against logger, with deployments that differ by more than 5 cm listed as likely metadata errors to adjust or keep. GT: a GeoPrecision logger read
from its `.f2b`. ERT: rule ids (the moving-median and bad-electrode rules are switched on or off
and tuned on the QC page and saved as a profile).

**What users must do.** Nothing. To use the CS spike and step limits in an existing project, press *Fill in suggested spike and
step limits* on Quality rules. In WLR, review Field visits > Tape against logger.

**Output changes.** Four new columns at the end of `flags.csv`, a `rule_id` column in rule tables, WLR `audit/tape_offsets.csv`.
Values are unchanged in existing projects.

## 2026-10-06: core 1.13.0, CS 1.9.0, WLR 0.9.0, GT 1.6.0, ERT 0.3.0, RS 0.5.0

**Across the system.** A shared quality-check module in the core, used by CS, WLR and GT; WMO quality control codes (BUFR table
0 33 020) in the exports of CS, WLR and GT by default; a fix that lets PDF reports and every test suite run on a Mac without
XQuartz. References for every method added are cited in each app's reference guide.

**By app.** CS: radiation, humidity, icing and rain checks, circular wind averaging, dew point, a step test, gauge uncertainty.
WLR: drift and offset correction (off by default) and a bulk export. GT: WMO codes in exports. ERT: moving-median and bad-electrode
rules (new projects only), electrodes turned off, limits by site and season. RS: flight quality from image headers and GNSS
position quality.

**Time zones.** Defaults are unchanged (UTC-7). WLR and GT can store every record in UTC-6 (Settings, base time zone) and have a setting for files that state no zone; CS can export in UTC-6. When no file states its zone the app asks.

**What users must do.** Nothing to keep working. The next run of each app redoes all loggers (the core changed). To use the new
ERT rules in an existing project, add them to `qc_profiles.csv`; to correct WLR drift, turn it on in Settings or add rows to
`drift_corrections.csv`.

**Output changes.** CS wind direction means change where winds straddle north, and CS, WLR and GT exports gain WMO `_qc`
columns. Everything else is additive.

## 2026-10-05: core 1.12.0, shell 1.1.0, CS 1.8.0, WLR 0.8.0, GT 1.5.0, ERT 0.2.0, RS 0.4.3
- Pull from the station metadata (CS), app icons, TOB3 reading, rerun caches; see each app's changelog.

## 2026-10-05: core 1.11.0
- CS, WLR, GT, ERT and RS on the shared ovid core.

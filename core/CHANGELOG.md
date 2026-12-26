# Ovid Core changelog

Newest first. Each entry gives the date, what was added, changed and fixed, and **Output changes**: whether results a user already
has would come out differently, and why. Entries before October 2026 are taken from the git history and are shorter.

## Unreleased

**Added (guides from the launcher, 2026-12-26)**

- The ovid launcher has a Guides button beside Quit. It opens the page of all guides in `_hub/guides`, beside the apps'
  folder, when there is one, else the system overview in `docs/` (`lr_guides()` in `launcher_app/logic.R`).
- **Output changes:** None.

**Added (records stamped at the end of their interval, 2026-12-25)**

- `ts_view_send(stamp_end = TRUE)`: in the shared chart's daily, monthly and annual views a record stamped 00:00 counts for
  the day before. The period in the chart's heading, its caption and its file names ends with that day too. CS uses it for
  its loggers' records. The chart is now version 1.6.0.
- **Output changes:** None. It is off unless an app asks for it, so WLR and GT draw as before.

**Fixed (.hobo clock and first record, 2026-12-24)**

- `hobo_decode()` and `hobo_decode_more()` read the clock in one place, `hobo_clock()`. An interval of 0 is taken from the
  launch record. When the launch record says that the logger was launched again, times follow its UTC launch time. The
  attribute `clock_note` says what was put right.
- Both find the first record in one place, `hobo_bits()`. Erased bytes there now end the stream, so a file saved before its
  first record has no rows. They were skipped as padding, and older memory was read as records.
- **Output changes:** Only for files with one of these three faults. None of the U12-008 and TidbiT files checked has one,
  so GT is not expected to change.

**Fixed (table saves and scrolling, 2026-12-16)**

- A refused save keeps edits pending. The editor reports failure and skips new undo entries and column matches. Remembered matches use the project lock and input checks.
- GS and RS long tables now draw at the height used for scrolling in Shiny.
- **Output changes:** None for successful saves or calculations.

**Added (Reference examples, 2026-12-16)**

- Apps can provide a topic-specific example alongside the usual Workbench links.
- **Output changes:** None.

**Fixed (metadata, 2026-12-16)**

- Editor reloads, setup checks and exports check the destination before moving older tables. Complete metadata sheets open without taking a write lock.
- **Output changes:** Recognised heading aliases are saved under their field names even when all columns are present.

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

**Fixed (2026-11-12, found by the first GitHub run on Linux).** Delete outputs now knows each folder by its creation time as well
as its inode: on Linux a folder made just after another was removed can get the same inode, so a folder replaced while the
Delete dialog was open was not noticed. Where a file system keeps no creation time, the time of the last change stands in.
Tests: the raw-folder-only runs set their variables in the test's own process (`system2(env =)` cannot work on Windows), and
the tests that start a second R process show what it printed when it fails. **Output changes:** none.

**Fixed: review round of 2026-11-03 (core 1.16.0).** Delete outputs never follows a link: the plan refuses a linked or
unsafe item (outside the project, in or around a raw folder) and is worked out again under the project lock, where a
change since the dialog opened stops it. Project settings and set-up tables saved from a page go through the run's checks
and lock (project_guarded(); settings written as a new file renamed into place); a refused save keeps the edits on screen
and says why, and success is shown only after the save. Restoring after a stopped run: logs the last finished run left
unchanged are not copied again, every final and temporary log name is reserved first (letter case ignored), and the
journal stays until .output_failed is really gone, so a failed clean-up is finished on the next start or run; the note
says where the output and the stopped run's log are. Each run's result is kept with the project (.ovid_last_run:
finished, failed, cancelled, a first run left incomplete, or pending recovery, with the log) and shown when the app opens.
The troubleshooting zip leaves out any file that leads outside the project folder (named under Left out);
troubleshooting_inventory() lists what it would hold. Editors keep columns marked exact (a folder path) untrimmed.
**Output changes:** none.

**Release candidate fixes (2026-11-03; core 1.16.0).** The journal's record of the stopped run's logs is checked before it
is used (plain unique .log names, as many names, targets and MD5 digests) and every copy or removal is checked to stay in
its logs folder; a malformed record moves nothing. A stopped run with no log removes nothing, and a log whose name the
copy already holds is kept beside it (name_stopped_run.log). A copy recorded by the earlier version (listing the status
note) is still checked file by file. run_all_tests.R --release fails a suite that checked nothing (a missing fixture),
and finds the number of cores where the system does not say. The raw-folder-only checks use each app's checked-in sample
(tests/golden/raw), so all five run everywhere. build/check_release.R checks a candidate's five apps end to end.
**Output changes:** none.

**Fixed: gate 1, fifth pass (2026-11-03).** read_configs() reads the set-up tables without making, migrating or writing
anything, for pages and checks to show. Clean-up after putting back the output records in the journal, before it starts,
which logs it will add (names and md5s): an earlier attempt's log or its .part file never counts as a change to the copy,
even after .output_failed is gone; the whole log is checked before its original goes; a .part file is removed. The notes
in output/ (.run_restored, .run_incomplete) are status and no longer part of a copy's record. A journal key may hold
digits. **Output changes:** none.

**Fixed: gate 1, fourth pass (2026-11-03).** The restored copy is checked against its record on every clean-up attempt,
with the files a restore adds itself (the stopped run's logs, the note) tracked apart; a change found on a retry keeps both
copies and the log. A journal with a repeated key (two phases, two run ids) or a malformed line moves nothing, and a
committed or backup journal never removes a copy made by another run. Protected folders are kept exactly as written (a
folder name may end in a space), and read_cfg() can keep chosen columns untrimmed. **Output changes:** none.

**Fixed: gate 1, third pass (2026-11-03).** Start-up recovery checks the project against every protected folder before it
takes the lock or writes the project marker, and again under the lock. A link in the project to a file that is itself a
hard link (perhaps of a raw file) stops the run. The run journal and the project marker are written as new files in a
folder made for them and renamed into place, so no existing path (a link included) is opened for writing. App actions
outside a run go through project_mutate() (the run's checks and lock, no output copy). A restore checks the bytes of the
copy it published before removing anything, and a mismatch keeps both copies and is reported, not called put back; the
clean-up phase is journalled. A journal without a known phase or a valid run id moves nothing: the copy is kept for
review. The stopped run's log is copied and checked before .output_failed is removed; a failed copy keeps it there and is
retried. **Output changes:** none.

**Fixed: gate 1 follow-up, raw folders and recovery (2026-11-03).** A project folder set through a link is scanned at its
real place (a linked root hid the links inside it); links leading to linked folders more than 8 deep stop the run. A file
in the project that shares its data with another file (a hard link, perhaps to a raw file) stops the run before it is
written. An app can name more folders to protect (app_protect_dirs(), RS: its saved sources). Recovery when the app starts
and after a failed background job now gets the app's settings and checks the project against every protected folder
before changing anything. Cached files are removed only inside a checked, locked run. Putting back the output is
resumable: a process killed after either rename is finished on the next try, an unrelated .output_failed is kept for
review, and a state that is not this restore's keeps every copy and says which. The kept copy records each file's content
hash (xxHash64) and is checked when made and before it is put back, so a same-size change is found; output/ holding links
to files elsewhere stops the run (a copy could not undo a change through them). When no copy can be made, the message
tells the size limit for a full copy (2 GB, on a drive that cannot clone) apart from too little free space, with the size,
the limit or the space needed and an action for each. Crash tests pass their checkpoint to the child process as an
argument and check it was reached. **Output changes:** none.

**Fixed: run recovery is safe across interruptions (2026-11-03).** A run killed while copying the output left a partial copy
that the next start put back over the full output, and a run killed after it finished but before the copy was removed had
its results replaced by the older copy. Each run now has an id and a journal (<project>/.ovid_run: backup, verified,
committed). The copy is made under another name, checked file by file (names and sizes) and only then becomes
.output_before_run; a copy is put back only when it is verified, belongs to the interrupted run and that run did not
commit; a committed run's copy is just removed; a partial copy is never used. When putting back fails, both copies are
kept and it is tried again before the next run. A copy left by an older version (no journal) is not put back: it is kept
as .output_to_review_<time> and the note says to compare them. Recovery when the app starts and before a run happens under
the project lock. Set-up tables a stopped run changed are named in the note (kept as they are; earlier versions in
config/history). **Changed:** when output/ holds a finished run's results and no copy can be made (too large to copy on a
disk that cannot clone, not enough space, a failed copy), the run no longer goes ahead in place: it stops before changing
anything and says why. **Output changes:** none.

**Fixed: two runs could both take a project's lock (2026-11-03).** The lock folder was made first and its owner written
after, so a second run starting in between saw a lock with no owner, took it over and both ran; two runs taking over the
same stale lock could both win; a lock over a day old was taken from a run still going; and a run that had lost its lock
removed the new owner's lock when it ended. The lock is now written in full and renamed into place (one process wins), a
takeover happens one at a time and only of the lock judged gone, a lock is judged gone only when its process on this
computer has ended (start time compared, so a reused pid does not count), a live run keeps its lock however long it runs,
a lock from another computer or one that cannot be read is never taken over (the message says how to clear it), and only
the run holding the lock (its token) releases it. Putting back a kept output when the app starts now takes the lock too.
**Output changes:** none.

**Fixed: a run can no longer write into a raw folder through a link (2026-11-03).** The project folder was checked against
the raw folders, but a link inside it was not: with output/ or output/stations linked into a raw folder, a run (pruning old
outputs, putting back the kept output, clearing the cache) removed and overwrote raw files. Before a run, every link and
Windows junction in the project folder (output/, cache/, config/, the kept copies, an app's own folders, and links inside a
linked folder elsewhere) is now followed through link chains; one that points into or around a raw folder, or whose target
cannot be found, stops the run before anything is written, naming the link, where it resolves and the raw folder. Each
removal (output pruning, cache pruning and reset, putting back the kept output) is checked again where it happens
(remove_within()). Messages show a path as set and where it resolves when they differ. **Output changes:** none; a project
with such a link now stops with that message.

**Fixed: "variable names are limited to 10000 bytes" (2026-11-02).** The Needs you ids (review_hash) kept each text
for the session as a variable name, and R allows names up to 10000 bytes, so one longer review text stopped every page
(seen in WLR). Longer texts are now hashed each time and not kept. **Output changes:** none (the same ids).

**Window sizes, second pass (2026-11-02).** Every page of the five apps measured at 760, 900, 1920 and 2560 px. Number
tiles take as many per row as fit and never split a number or word (RS, GS); the top bar fits a 760 px window (the Cmd/Ctrl K
hint goes, gaps tighten, the logo keeps the app name); help text stops at about 100 characters a line on wide screens; the
Workbench actions wrap inside their panel instead of running under the Inspector; long names wrap in the Reference list
and Simple-view cards; the notebook layout (GT) keeps its contents panel 210 px wide under 900 px (was a 52 px strip) and
hides it under 700 px. **Output changes:** none.

**Faster opening (Needs you list, 2026-11-01).** review_hash() looks digest up once, hashes each distinct text once and
keeps the ids for the session (the same ids); review_ts() writes each distinct time once. WLR on M's project (364,000
flags): opening 12.6 / 13.1 / 11.6 s -> 10.6 / 8.3 / 7.9 s (Standard / Workbench / Simple). **Output changes:** none.

**Fixed (parallel work, 2026-11-01).** A forked worker that crashes takes the session's temporary folder with it, so a
later write there failed ("cannot open file .../Rtmp..."). par_map() makes the folder again after each batch; the work of
a worker that failed is done again in the main process, as before. **Output changes:** none.

**Faster (dates and cache keys, 2026-11-01).** parse_dt() reads each distinct text once and counts the shares that pick a
format over every cell (each text weighted by how often it occurs), so it picks the same format: 4 times quicker on a
column whose times repeat, the same result on 3,000 random columns. hash_of() works the MD5 out in memory (digest) instead
of writing the bytes to a temporary file: the same keys, so caches made before stay valid. **Output changes:** none.

**Faster (stuck-value check, 2026-11-01).** qc_flat_idx() finds each run of one value from where it starts and ends
instead of grouping the record by run (most runs are one row): about 15 times quicker (12 s of a GT run on the Scotty
Creek archive); the same values on 2,400 random cases. Used by CS, WLR and GT. **Output changes:** none.

**Faster (Needs you moves, 2026-10-31).** group_level_jumps() finds the two days either side of a file start by position
in the sorted record instead of scanning it for each start; same suggestions. **Output changes:** none.

**Faster (Needs you, 2026-10-31).** review_flag_items() works out the flag ids once for all flags and formats the times
once: 49,125 flags (23,078 items) 7.6 -> 2.5 s each time an app opens; items identical. **Output changes:** none.

**Fixed (narrow windows, 2026-10-31; M).** Measured every page at 900, 1024, 1280 and 1440 px: the tabs layout keeps its
page list (the collapsed rail showed a stray count and "More pages"); rail and contents labels wrap; the top bar drops the
corrections count below 1320 px so its buttons fit; Workbench tabs scroll, its toolbars and action rows wrap, its side panes
narrow below 1240 and 1000 px; plain tables scroll inside their box; buttons wrap in narrow columns; long names wrap in Simple
tiles; a date range never cuts a date. **Output changes:** none.

**Changed (one look in every app, 2026-10-30; approved by M).** One table style (grid, plain and Reference tables at
13.5 px, semibold headers, 6/10 px cells); numbers right-aligned in every ovid_dt table; small buttons have the regular
13.5 px text; the plot's controls and time-step switch on the type scale; date inputs as large as the other inputs; muted
text in two sizes (14 and 12.5 px); legends at the top of a chart by default (theme_ovid); "1 deployment found" (was
"deployment(s)"). **Output changes:** saved ggplot figures with a legend have it at the top; data files unchanged.

**Faster (file audit, 2026-10-30; all apps)**
- file_audit.R file_reconcile(): each row's "what happened" sentence is made only for the rows it fits, and whole counts are formatted in one go; the same text as before (test). An RS rebuild of a million-file audit: 21 s -> about 5 s.
- **Output changes:** none.

**Changed (shared text sizes and contrast, 2026-10-30; all five apps)**
- Tokens (shell.R): muted text (fg4) and a new subtle-text token (fg3, the scheme's grey lifted) reach 4.5:1 on the page, top bar and panels in every scheme (legible_col); gray stays for lines and disabled controls. Test: all 19 schemes.
- Sizes onto the type scale (11 / 12.5 / 13.5 / 14 / 26): tables 13 -> 13.5 px, rail section labels 10.5 -> 11 px, table row numbers 12 -> 12.5 px, value-box numbers 26 px, Simple step titles 15.5 -> 14 px and numbers 13 -> 12.5 px, project-list paths 11.5 -> 11 px.
- Contrast: rail labels, the top bar's "//" and breadcrumb arrows, row numbers and Simple's brand separator use readable tokens; a project row's path and "open" stay readable when the row is highlighted.
- theme.R legible_css(): a table pager's disabled Previous/Next (Bootstrap's 75 % grey, 4.14:1 in RS) is readable.
- theme.R: legible_col() calls base::t(), so a t() defined elsewhere (the test files' time helper) no longer breaks it.
- **Output changes:** none to data; screens only.

**Fixed and added (projects and file reads, 2026-10-30)**
- Every req(nrow(x)) became req(nrow(x) > 0) (22, in core and all apps): Shiny takes 0 as a value, so an output or button over an empty table went on and failed (WLR, Datum, Survey history: "object 'site' not found").
- simple.R: a Simple-view save with no initials typed wrote a blank "who" in the change log; it now records the computer's user.
- metasheet_ui.R: Accept the suggested matches with no rows yet failed (match, a column the empty table lacked, was read as the base function); it now says there is nothing to accept.
- A missing file whose path holds a space was run as a shell command by fread() (data.table reads such text as a command): every read of a file now names it as file= (31 calls in core and RS). It showed as "error in running command" when a project folder had a space in its name.
- projects.R: the New project dialog fills in the folder from the name (in the app's projects folder), has Browse (the system's folder picker, on this computer), and takes the app's own note and folder label (hint, dir_label; the defaults are as before). projects_server() returns open(), new() and on_new() for the app (the RS Simple view's own start screen). runner.R: run_state() is shared, and the progress box's numbers also update any copy an app shows (data-ovid-run).
- **Output changes:** none.

**Fixed (progress box, 2026-10-30)**
- runner.R: the progress box at the bottom right blinked while a run went: it was drawn again every 0.7 s, and Shiny fades an output while it is drawn. It is now drawn once per run (again on Cancel), and its clock, bar and lines change in place (ovid-run, www/runner.js).
- **Output changes:** none.

**Fixed (launcher, 2026-10-30)**
- launcher_app: clicking an app opened nothing: the tab was opened only once the app answered, seconds after the click, and browsers block that as a pop-up. The tab now opens on the click with a "Starting <app>…" page in the app's colour, then turns into the app (or says why it didn't start); while an app runs the launcher also shows an "Open <app> at 127.0.0.1:<port>" link.
- **Output changes:** none.

**Changed (speed, 2026-10-30)**
- clock_faults() is about 14 times faster on long files: in_sequence() skips the search when the times are already in order, and no longer has findInterval() re-check the sorted list at every record (which made it quadratic); the reset test is one vectorised pass. A test compares it with the old code on sorted, shuffled, stray, reset, resync and bad times (timestamps.R).
- step_of() (the most common time step, used by every app) counts the steps without making a factor of each one; about 6 times faster on long records, with the same tie rule (the smaller step) and the same result; a test compares it with the old code (util.R).
- par_map() on Windows reads in R processes of its own (a PSOCK cluster started once a run, each sourcing the app's pipeline without running it), where it read one file at a time; FUN goes to them with only the values it names. macOS and Linux fork as before. Tried on the Mac with the option ovid.par_psock (identical CS, GT and WLR outputs); on Windows itself it is checked by the GitHub tests (util.R).
- **Output changes:** none.

**Added (stage times, 2026-10-30)**
- Every run log (output/logs/*.log) ends with "Time per stage:": the seconds and share of the run of each "[k/N]" step, in every app, in the app and from the command line (util.R stage_mark, stage_times; manifest.R; runner.R).
- **Output changes:** none; the run log has these lines more.

**Fixed (hashes and the R version, 2026-10-30)**
- hash_of and review_hash (cache keys, flight ids, review ids) no longer depend on the R version: R 4.6.2 writes its version into serialize()'s bytes, which had moved them (util.R hash_bytes).
- **Output changes:** none; every hash is the one R 4.6.1 gave.

**Changed (launcher on Windows, 2026-10-29)**
- "Open ovid.bat" starts the launcher on Windows (runtime\\ beside it, else the installed R from the registry, Program Files or PATH); both entry scripts run core/launcher_app/start.R. Stop ends the whole process tree (Rscript.exe and its Rterm.exe); apps are started with Rscript.exe on Windows; the shortcut label is Ctrl+ off the Mac. Tests for each branch. **Output changes:** none.

**Added (launcher, 2026-10-29)**
- core/launcher_app: the ovid launcher, started by "Open ovid.command" at the top of Ovid_Apps. The selected app on the left
  (its pixel icon, name, what it does, Open), the five apps as a list on the right; arrows and Enter, Cmd/Ctrl 1-5 (shown on
  hover); light and dark. Each app runs in its own R process on its own port (processx); opening a running app opens its page
  again and starts nothing; running apps have Stop; Quit asks whether to stop the apps or leave them running. A failed start
  says why in one sentence, with Try again, the troubleshooting zip and the log. The first start installs what
  build/renv.lock lists and this R lacks, with one progress card. Tests: core run_tests (start, already running, stop, failure).
  The core's code changed, so the next CS run redoes every logger (its code hash covers the core). **Output changes:** none.

**Changed (Run, 2026-10-29)**
- The empty-page message and the Apply button's tooltip name Run (was Run pipeline). **Output changes:** none.

**Changed (one lockfile, 2026-10-29)**
- build/renv.lock is the one lockfile: the launcher (first start, portable copy) and the GitHub tests read it; the old renv.lock at the top is removed (kept in git history). A core test checks it. **Output changes:** none.

**Changed (click-through tests, 2026-10-29)**
- uitest.R runs the app from a copy of its folder with no saved settings (settings = list() written for it), so a test never reads or changes the folders its user saved; CS and WLR pass their fixture folders. **Output changes:** none.

**Added (package lockfile, 2026-10-29)**
- build/renv.lock refreshed from this Mac (R 4.6.1, 90 packages, all CRAN): build/make_lockfile.R now also takes what
  renv::dependencies() finds in core/ and the apps; build/README.md says how to refresh and restore it. A core test fails when a
  package the code uses is not pinned. renv is not activated. **Output changes:** none.

**Fixed (top bar, 2026-10-29)**
- The top bar never overflows (it cut off the view switch and Settings when the corrections chip was long, e.g. CS at 1280 px).
  The corrections chip gives way first: cut with an ellipsis, then its short form (9 · 250 · 5, measured in shell.js), with the
  full text in its tooltip; then the run state, now cut short in every layout. Below 1180 px the stages show their numbers
  and the Explanations switch its switch only (each named in its tooltip), and "No unsaved changes" is left out. The view
  switch, Run, Settings and the other buttons keep their size. Checked at 1024, 1280 and 1440 px (CS, WLR). **Output changes:** none.

**Added (Simple view: changes an app proposes, 2026-10-28)**
- simple.R: simple_edit_server returns propose(ops), and ops(): an app adds changes of its own (a rename from a registry, a
  template's depths) to the list of changes, shown, dropped, saved and undone like the user's; proposing one again for the
  same group and field replaces it. Opt-in: CS and WLR do not use it. Test added.
- **Output changes**: none.

**Added (Simple view: fields, item kinds and tile links, 2026-10-28)**
- simple.R, www/simple.css: three options an app may use; with none the Simple view is as before (CS). simple_edit_server(fields =):
  more per group, shown on each card; a text field is edited with the name and place and waits in the list as a "field" op
  ("<group>: <label> set to <value>") until Save, with the change log and Undo; a read-only field shows its value and a "set in
  Standard" link. rows() may carry kind: the chip gets sp-chip-<kind> and the scheme's second accent (purple, --sp-kind2).
  simple_tile(link =): a link to a Standard page (?ui=standard&page=) in the card, outside its select button (the tile is now a
  card holding a button, so no control sits in another). simple_std_href() builds the address. Tests added.
- **Output changes**: none.

**Changed (the tabs layout: one bar, pages on the left, 2026-10-28)**
- shell.R, www/flow.css, www/shell.js: in the "tabs" layout (CS's Standard view) the top bar holds the stages as one switch
  (number and name, a tick when every step's status is ok or info, the count a step sends with ovid_steps beside its stage),
  Go to, the run state, the main action, the views, help and settings, on one row at 1280 px. The pages of the stage shown are
  listed on the left (about 230 px) with each step's status line and level dot; the pages after "More" are folded at the
  bottom. A stage opens its last page used (its first page the first time). The list folds away with the menu button
  (remembered per browser). Go to (click or Cmd/Ctrl+K) lists every page with its stage, every station on the strip and
  Settings; arrows, Enter, Esc. strip_on (new) names the pages the strip shows on, under the page's heading; Go to opens a
  station on the first. The Explanations switch and the troubleshooting zip move to the Settings page. Stage buttons and page
  links carry aria-current. ovid_steps takes an optional count. The rail, icons and notebook layouts, the Workbench and the
  Simple view are unchanged. Test added.
- **Output changes**: none.

**Changed (a stopped run keeps an app's input-only cache, 2026-10-27)**
- manifest.R output_restore: cache sub-folders an app names in CACHE_INPUT_ONLY (what was read from its inputs only) are kept when
  a run fails, is cancelled or is killed; every other cache file the run wrote is still dropped. Default none, so CS, WLR, GT
  and GS behave as before; RS names cache/sources (its scans). Test added.
- **Output changes**: none.

**Added (other HOBO models, 2026-10-23)**
- hobo.R: `hobo_decode_more()` reads U12-008, U24-001 and TidbiT (UTBI-001) .hobo files with no HOBOware CSV export. Same stream as the U20 (record i at launch + delay + i x interval, events take no slot); the event mark is as many one bits as the record's first field. TidbiT: one 12-bit thermistor count; U12-008: a 12-bit count per thermistor probe (8 battery bits when the fifth channel is on); U24-001: 16-bit low and full range and a 12-bit temperature count, conductivity from the file's calibration with its temperature term. Thermistor curve fitted to HOBOware exports, used from -55 to 85 C (outside: NA, counted in attr out_of_range). Checked against 60 exports (53 U24, 6 U12, 1 TidbiT): every record, time and value within the export's precision. `hobo_decode()` and HOBO_DECODE_MODELS are unchanged; no app calls the new reader yet. 4 tests.
- hobo.R (2026-11-02): U12-008 and TidbiT thermistor curve refitted as 1/T = sum c_k L^k (k = 0..7), L = ln((count + 0.5) / (4095.5 - count)): every value from -55 to 85 C now comes out exactly as HOBOware prints it (HOBOware rounds C to 0.001, then converts to F). Checked on 40 U12-008 files with their HOBOware export (1,131,956 values, 0 differ; 25,591 open or shorted probe values outside -55 to 85 C left NA) and 2 TidbiT files. The stream starts on the first 4-byte boundary two or more bytes after the header, so a Started event at its head (button start) is no longer read as padding; that event sets the first record's time. U24-001 output unchanged on 74 files. 1 test added.
- hobo.R (2026-11-02): a U12-008 channel with no label in the file is named temp_c_ch1, temp_c_ch2, ... (was temp_c_NA, temp_c_NA.1). GT reads U12-008 and TidbiT .hobo files with it.
- **Output changes:** GT now reads U12-008 and TidbiT .hobo files that have no export (see GT CHANGELOG); WLR unchanged.

**Changed (plots, 2026-10-22)**
- www/tsview.js: the Precipitation switch in the view bar is shown only when a plot has precipitation to draw (it showed On
  with no precipitation file). Test added.
- **Output changes**: none.

**Fixed (review list, 2026-10-22)**
- flow.R review_list_server: an empty list with "Only what needs a look" on showed "Error: Object 'decided' not found" instead
  of "Nothing waits for you". Test added.
- **Output changes**: none.

**Changed (folder layout, 2026-10-21)**
- util.R: with none set, each app's project folder is ~/Projects/Ovid/Projects/<app>/project (was .../Untitled). Each app keeps raw/ for
  its data, project/ for everything else and archive/ for older runs.
- tests/test_raw_only.R runs each app on its trimmed sample in Projects/test_samples (the demos are removed); GS and RS have none
  and are skipped.
- **Output changes**: none.

**Changed (projects folder, 2026-10-21)**
- util.R `ovid_projects_home()`: projects go in ~/Projects/Ovid/Projects/<app> (was ~/Desktop/Ovid_Projects/<app>); tests updated, and a
  check that every app's default folders are under ~/Projects/Ovid/Projects.
- **Output changes**: none.

**Changed (finding the core, 2026-10-21)**
- launcher.R comment and README.md: the core is found through OVID_CORE, core/ in the app or ../core only; ~/Desktop/Ovid is no longer looked in.
- tests: a check that no app's launcher or pipeline looks for the core on the Desktop.
- **Output changes**: none.

**Fixed (warning leaks, 2026-10-21)**
- timezones.R: checking a `file_pattern` no longer prints TRE's compilation warning beside the finding.
- util.R `say_progress()`: a step message with no progress bar open no longer warns ("setProgress was called outside of withProgress", seen in background runs).
- README.md: current versions brought up to date (core 1.15.0, shell 1.2.0, CS 1.11.0, WLR 0.12.0, GT 1.8.0, GS 0.5.0, RS 0.6.0).

**Changed (colours from the palette, 2026-10-20)**
- theme.R: OVID_SCHEMES$Nord holds nord0 to nord15, WLR's status-line ground and grey (`named`); `nord_palette()` gives WLR's palette from it (WLR no longer keeps its own copy). New `col_rgba(col, a)` for plotly fills and legend grounds.
- tests: apps draw no quoted hex or rgba() colour outside their palette, except the named scientific scales (Spectral, Viridis, RdBu, Grey, Blue-white-red) and two fixed whites (map labels on satellite imagery, the radargram cursor).
- **Output changes:** none.

**Changed (failures reported, not hidden; CONTRIBUTING rule 13, 2026-10-20)**
- Every tryCatch() or try() that gave a default (NULL, FALSE, an empty table) was looked at: 16 now use try_or(), so the failure goes on the problem list with the table or part it concerns (period corrections, the logger-list fields, the dataset description, the scan list of the deployment sheet, a correction's on/off test and the corrections list, the change log, the migration record, the run history, config tables in the exported configuration, set-up table checks, a report figure); the other 121 have a comment saying why the default is safe (a probe, a cache, a convenience, or a value only shown).
- **Output changes:** none for readable projects; a set-up table that cannot be read is now on the problem list.

**Changed (one say(), maps open on the world, shared helpers moved to core, 2026-10-20)**
- util.R: say() is the only one. It takes `log` (an environment whose `$lines` collects each message; default the app's LOG) and `steps` (default the app's SAY_STEPS: a "[k/N]" message moves the Shiny progress bar, say_progress()). CS, WLR and GT no longer define their own; core_shadows() now allows no replacement, so an app copy is reported again. metasheet.R meta_fold's local `say` is renamed note_problem. On a terminal (or RStudio) the CS, WLR and GT console lines now take the palette colours, as GS and RS already did; the Log page text is unchanged.
- convert_page.R: the latitude, longitude and zone examples are a neutral place (45.4215, -75.6972, zone 18N), not a field site.
- time_corrections.R (new): apply_time_corrections(), the one copy of CS, WLR and GT's (each had drifted). Rows are picked by the app (`rows`), and every row may shift, spread a drift (mode drift), or remove (action remove), limited to a file (source_file); `audit` and `dedupe` are the app's choices. Drift resolved by taking the fuller behaviour: a start or end that is not a date, and minutes that are not a number, are now a problem for every app (CS, GT used to apply or skip them silently); a shift of 0 minutes is skipped without a problem; a shift is audited per raw file as a change of TIMESTAMP (WLR counted it as records dropped). The number moved is attr(, "shifted").
- logger_files.R: ends_cut() and empty_events() (were identical in WLR and GT); hobo_csv_rows() (the records of a HOBOware CSV: blank lines and repeated headings out, a second heading with other columns ends them and is returned as header_change; `stop_at_change`) and hobo_csv_events() (event columns as events), so WLR and GT read a HOBO CSV's rows and events one way.
- shell.R: current_user() (CS's, which also asks the module's session) and track_session(session, app); editor.R: editServer(); table.R: rule_info(); workbench.R: wb_num() and wb_cells() (GS's, which marks a restored value; RS has no restored state, so the same cells). The app copies are gone.
- **Output changes:** none.

**Fixed (.hobo decoder: events mid-file, battery channel, time zone, 2026-10-20)**

- hobo.R reads the data as the bit stream it is: 24-bit records (14-bit pressure count, 10-bit thermistor count, then 8 battery bits when that channel was logged, tag 0x0b) and events of 14 one bits, a 4-bit type (0 coupler detached, 1 attached, 3 stopped, 6 host connected), a 4-bit length n and 4n bits of seconds. Events are skipped exactly, a stopped event or erased memory ends the records, and the earlier rules (launch record packed apart, end mark, guessed resume points) are gone: they were the same records read at a 2-bit offset after an event. The interval is the last of tag 0x08's values; the clock's UTC offset comes from the launch time in UTC (tag 0x22 bytes 5-8) as attribute utc_offset_h.
- Checked against HOBOware: all 826 U20 files in the consolidation archive that have a CSV export: 808 match in every record, value and time; 15 differ only below about -17 C, by 0.01 to 0.035 C (the thermistor curve, not the events); 1 has corrupt memory where HOBOware shows 749 F (decoding stops there, flagged); 2 exports hold no records. Of the 30 files compared before, 30 now read every record (9 before). Test in tests/run_tests.R with a real file holding seven events mid-file (tests/data, serial neutralized), and a bit-stream test in place of the old nibble one.

**Output changes:** decoded U20 .hobo files (WLR): records after any event chain, and every record of loggers that also logged battery voltage, are now right and complete (they stopped early or were shifted before); a file holding an earlier interval in its header gets the right times.

**Fixed (.hobo decoder; reader-sample time check, 2026-10-19)**

- hobo.R: the U20 launch record is packed apart (pressure high 12 bits, then 2 low bits and a 10-bit temperature) and the last record carries an end mark in bit 0; both are now decoded. WLR's U20 sample matches its HOBOware export at both ends (98.92 and 111.66 kPa, all 1,564 records); of 30 real U20 pairs, 9 decode fully right (0 before), and mid-file event chains still stop or shift some files (open). Test in tests/run_tests.R.
- testkit.R: check_reader_samples compares time columns to the millisecond (sample_times_same); all.equal alone let about 26 s through, so an 18 s shift passed unseen. Test in tests/run_tests.R.

**Output changes:** decoded U20 .hobo files (WLR): the first and last record's pressure and temperature are now right (they were wrong in every file). Reader-sample checks only: no output change.

**Changed (GS icon, 2026-10-17)**

- Updated only the GS entry in `OVID_ICONS` to the new ERT/GPR trace-and-section artwork, shared by Standard and Workbench. Other app icons are unchanged. **Output changes:** none.

**Added (toggles and not deployed, 2026-10-14)**

- shell.R `ovid_switch()`: a toggle switch (a checkbox input with role="switch", value TRUE/FALSE as before), its state
  written On or Off (parts.css). Corrections list switches, Explanations, the Standard plot's Smoothing, Ghost and
  Precipitation and Needs you's "Only what needs a look" are toggles (Plot_table_standards A12).
- deployments.R `absent_spans()`: the time between a place's deployments; span kind "absent" is hatched grey and labelled
  "not deployed" in tsview.js and workbench_chart.js (base message `spans`), with a tooltip giving dates, length and loggers.
- **Output changes:** none.

**Changed (shared items for every app, 2026-10-14)**

- Plots (tsview.js, workbench_chart.js, workbench_xy.js): a drag left to right zooms to the dragged stretch, right to left
  zooms out (twice as wide); Shift + drag selects, Shift + click adds. Hints updated.
- Needs you (workbench.R, flow.R): grouped by place (site or serial; sheet and project findings apart), the same check on
  nearby days merged, every line labelled decide / fix in ovid / raw data / add a file; the pop-up can group by what to do.
- Yes/no columns (table_rules.R, editor.R, sheet.R, www/yesno.js): enabled, show, identifies, include, active, hidden and an
  app's `rules$yesno` show Yes/No with a pick in both views and are written TRUE/FALSE; other text is an error.
- Set-up sheets (sheet.js, sheet.R, editor.R): only the rows near the view are drawn (tables over 150 rows); rows are
  converted to and from the browser a column at a time (about 20x faster).
- Processing levels (standards.R): L0 raw, L1A filtered, L1B flagged, L2 QA/QC, L3 refined, L4 derived, from a file's WMO
  codes, review and approval. Dataset card (Settings > Dataset, config/dataset.json) written into NetCDF exports as ACDD
  attributes; `nc_import()` reads CF time series NetCDF (ncdf4, added to the launcher and renv.lock).
- Fixed: clearing the project folder field no longer closes the open project or saves a blank folder (settings_autosave
  `required`; CS, WLR, GT fall back on the open project); the field says to type or browse a folder.
- Fixed: one Standard | Workbench switch in GS and RS (no second Workbench button); the Workbench overview strip waits for
  room instead of failing with "figure margins too large".
- **Output changes:** NetCDF processing_level now uses the new codes (L1A, L1B ...) and carries the dataset card's
  attributes; yes/no cells are written TRUE/FALSE the next time a table is saved. Values are unchanged.

**Changed (ERT is now GS, 2026-10-14)**

- `OVID_APP_RENAMED` (util.R): a project marked with a former app name (ERT) opens in the current app (GS), and
  `ovid_projects_home()` keeps `~/Desktop/Ovid_Projects/ERT` as the GS projects folder until a `GS` one exists. The GS icon,
  test lists and comments use the new name. **Output changes:** none.

**Added (corrections applied, 2026-10-10)**
- applied.R: Corrections applied. Each run writes output/audit/corrections_applied.csv, listing every correction in effect with the values it removed, changed, filled or flagged, plus totals; a chip and pop-up in the top bar (applied_ui/applied_server), copied into exports and added to reports. **Output changes:** one new file in output/audit; period-row removals name their row in the audit reason.

**Added (edits from the standard plot, 2026-10-09; plot and table standards A11)**
- tsview.R 1.5.0: a page can put its own edits on the bar above the selection (actions), with a reason, initials and a choice;
  a click sets input$<id>_act. Dragging up a panel's value axis narrows the selection to a band of values. ts_view_done says
  what was written, with Undo while the set-up table can take it back (ts_view_undo). Series can share a panel in their own
  colours, mark removed (grey cross) and flagged (gold ring) readings, and label each mark; spans shades periods in grey.
- Output changes: none. Only what the plot shows and offers changed.
**Changed (one review list, project menu, time zone, 2026-10-09)**
- One metadata sheet: an app's logger list (metadata.csv) folds into the deployment sheet (meta_sheet, meta_fold, meta_sheet_fields); its columns are optional columns of the sheet. Typed values win over From and To, and the differences are listed. **Output changes:** none.
- One "fix a stretch" table: period_corrections.csv takes the apps' manual removals, calibrations and drift rows (period_view, period_own_rows; a target lists names with |, * is all; app columns such as output). config_migrate() moves an older table in once (config/migrated.json) and leaves the old file in place.
- export_config/read_config_import take an app's CONFIG_EXTRA files as they are, and read an older zip's tables into the ones they fold into.
- Split here writes two rows of the deployment sheet (dep_split) instead of config/logger_splits.csv; older splits are moved in once. The unused group_suggestions_ui is gone.
- Needs you is one review list (flow.R review_list_ui/server), shown on the Needs you page and in the Workbench's Needs you; Check the data, the Workbench Review queue tab and flow_check.js are gone. Keep records "kept"; Not a problem asks for a reason. **Output changes:** none.
- config_update and the `by` argument of the set-up table import are gone; an import replaces or merges (config_after). **Output changes:** none.
- Projects: the project menu sits in the top bar of every app and of the Workbench; Settings shows a read-only Projects list. Opening a project loads all its settings (project_apply_settings) and maps an old fsl_dir to prog_dir when prog_dir is empty.
- One time-zone control (time_zone_ui) in every app; the unzoned-file message points to the app's question or the time-zone table.
- group_by_ui/group_by_server take a label and an empty-list text.

**Fixed (review decisions, rename, set-up notice, what shows, start view, 2026-10-09)**
- Check the data and the Workbench review queue keep one set of decisions in config/review_decisions.csv: Keep is stored as "not a problem" (Flag as "flagged"), and a decided item leaves both lists.
- The runs read review_decisions.csv (review_accept): a flag decided not a problem stays in flags.csv with `accepted` TRUE and is left out of the values' flag columns (review_unmark). The helpers moved from workbench.R to config.R.
- Review ids are made from times written one way, so a midnight start read back as a date alone matches; decisions under the older ids are still found.
- Renaming a site or station also changes period_corrections.csv `target`, calibration_options.csv `applies_to` and display.csv `name`, and carries review decisions to the new name.
- "Set-up changed since the last rebuild" can leave out files a rebuild does not read (cfg_mtime_ignore()).
- What shows says what it does (the strip, Home and Check the data); the unused `exclude` column of display.csv is no longer read or written.
- Settings has "Opens in": Standard view or Workbench, saved as the `ui` setting and used from the next start.
- README: no read_metadata_folder; RS uses the runner.
- The run log points to the Automatic corrections step of the set-up, not the Settings page.
- Deployment sheet, Against the data: "Accept the suggested matches" (all, or the rows selected) writes a name, year, month or only-deployment match's first and last record day into From and To (dep_accept_dates).
  **Output changes:** flags.csv gains an `accepted` column; values whose flags were all decided not a problem lose those flags in exports.

**Removed (formulas in set-up tables, 2026-10-09; Streamline ovid workflow R5)**
- The Workbench sheet (sheet.R, www/sheet.js) no longer works out formulas, and config/formulas/<table>.json is no longer read,
  written or copied by Duplicate. Formulas were kept by row and column, so after Delete, Duplicate or an import they landed in
  the wrong cells. Cells hold values only; a value typed with a leading = stays as text. The bar above the sheet shows the
  cell's value (no fx). Existing config/formulas folders are left on disk and ignored.
- Output changes: none. The tables always kept the worked-out values, and those are what the pipeline reads.

**Added (one core table, 2026-10-09; _hub/Plot_table_standards.md A9)**
- ovid_dt() (table.R, www/table.js, www/table.css) is the one table wrapper; CS gb_dt, WLR nord_dt and GT mi_dt are gone and
  ERT and RS pages use it instead of calling datatable(). A header click no longer sorts: each column has a button for Low to
  high, High to low or Original order, and a filter (a value range, only missing, ticked values, or text). Active filters show
  as chips. Column widths drag from the header edge (double-click fits); Columns shows and hides columns; widths and hidden
  columns are kept per table in the browser, with Reset view. Click a value, drag a block or click a row number for the row
  (Shift extends, Ctrl/Cmd adds); the footer gives the count, mean, min, max and sum, with Copy (Ctrl/Cmd+C) and Esc to clear.
  ovid_dt(limits = list(column = c(min =, max =))) tints values outside a quality limit. Tables whose rows pick a record
  (selection = "single" or "multiple") keep that click. Times show without seconds when every record is on a whole minute;
  missing values show as a dash. The old Columns picker (shell_field.js) skips these tables. Column order cannot be changed in
  the apps' tables: the DataTables extension for it would mix up status colours and server-side paging.
- Output changes: none (display only; exported files are unchanged).

**Added (more on every plot, 2026-10-09; standards A10, A11)**
- Standard plot (tsview 1.4.0): event marks (ts_view_send(events =): dashed line and flag; CS sends new source files and field-log
  entries, WLR deployment starts and field visits); one cursor for the page; the tooltip adds the zone, the record's status and,
  when sent (sources =), the logger and file; keys: arrows move the selection by a record, Shift + arrow extends it, + and -
  zoom, Enter looks closer; Save image at 85 mm or 180 mm (300 dpi) or a 16:9 slide, in a light print scheme with a title and
  a caption; Save data saves the records behind the plot as CSV with a QC column.
- Workbench: + and - zoom on both charts, arrows move the selection on the time chart. After an action is written (Remove,
  Calibrate, Clock, Note ...), a bar says what was done with Undo (or Ctrl/Cmd+Z), which puts the set-up table back as it was
  (editor.R keeps the version before; workbench.R wb_undo_server(), wb_undo_offer()).
- Output changes: none until a run; Undo only changes the set-up table the action wrote.

**Changed (one way to select on every plot, 2026-10-09; _hub/Plot_table_standards.md A11)**
- The Standard time plot (tsview 1.3.0), the Workbench chart and the Workbench point chart now select the same way: drag on
  the plot selects (a stretch, or a box on the point chart), a click the nearest record, Shift adds, Esc clears. A bar above
  the selection gives its size and Zoom to this; the Standard plot adds Look closer and Open in Workbench, the Workbench
  charts the page's own action buttons. To move along, drag the time axis or the strip under the plot, or hold Space and
  drag; the wheel zooms; double-click shows the whole record; Back (Backspace) returns to the previous view. The Workbench
  "Drag: scroll / Drag: select" switches and shift-drag zoom are gone; right-drag still selects. Help texts in the apps say
  the same. ERT's plotly sections zoom with the wheel.
- Output changes: none (display only).

**Changed (styles out of R code, 2026-10-09)**
- The styles that were written inside R strings (the app sides switch and colour schemes in shell.R, column matching on Import in
  metasheet_ui.R, corrections.R) are in www/parts.css, loaded on every Standard and Workbench page (CONTRIBUTING rule 5). The
  tables' and plots' styles are left to the table and plot work. **Output changes:** none; the pages look the same.

**Fixed (values that are not numbers, 2026-10-09)**
- A cell in a raw file that is not a number (a typo, "12,5" where a point is expected, "?") used to become blank without a word. It
  still becomes blank, but each file that had any is now named on the problem list with the count and an example. Blank cells and
  missing-value words (NA, NAN, INF, NULL) stay quiet. convert.R num_cells(), unread_mark(); audit.R unread_report(); used by the
  GT and WLR logger readers and the ERT Syscal/Prosys reader. CS already removed such cells with an audit line ("non_numeric").
- The logger list grouping no longer hides every warning: a logger with no dates gets no first and last (NA) instead of -Inf/Inf.
  grouping.R group_first(), group_last(). The hidden warnings also hid a bug: the empty list (no loggers) had no key column, because
  data.table(key = ...) sets the sort key instead of making a column; it now has one. **Output changes:** none to the data; the problem
  list can have new lines.

**Removed (unused code, 2026-10-09)**
- Functions nothing called: ovid_cards(), ovid_card() and their .d-card styles (shell.R, shell.css), shift_lab() (theme.R),
  flow_gaps() (flow.R), file_sig() (logger_files.R; the apps build the signature themselves) and meta_import_clean() (import.R).
  **Output changes:** none.

## 1.15.0 (2026-10-10)

**Added (Workbench side panels, 2026-10-09)**
- The Tree and the Inspector fold to a 28 px strip with their name and an open button (the button in each panel's header, Alt+[ and Alt+]),
  resize by a 5 px handle on their inner edge (180 to 480 px), and the Inspector floats over the main area (its ⧉ button; drag it by its
  header; ⧉ again docks it). Pages that hid the Inspector (all but Data and Import) show its strip; opening it there is kept apart.
  Open, closed, floating, position and widths are kept in this browser (localStorage, the grid's key prefix); plots refit after each change.
  workbench.R wb_panel_head(), wb_strip(), wb_grip(); workbench.js wbPanels; tests/test_wb_panels.R. **Output changes:** none.

**Added (sides of one app, 2026-10-09)**
- ovid_page() and wb_page() take `areas =`, a named list of the tool values on each side (ERT | GPR). A switch beside the logo shows the count
  on each side (ovid_areas_server()); only the side's own pages show in the rail, tabs and Workbench tabs and tree, and a page in no side
  (Reference) shows on both. Each side keeps its last page; Alt-1 / Alt-2 and `?area=<name>` switch; the side last used is saved in the project's
  config/project_settings.json, and a new project opens on the side with data. A side with none is dimmed, not disabled. www/areas.js;
  tests/test_areas.R. Without `areas` a page is as before. **Output changes:** none.

**Changed (no site data in the code, 2026-10-09)**
- Examples, placeholders, the metadata template's serials and the tests use neutral names, serials and coordinates; UTM test
  values recomputed and cross-checked. test_raw_only.R reads OVID_TEST_RAW_<APP>, else ~/Desktop/Ovid_Projects/demo/<APP>/raw.
  **Output changes:** none.

**Changed (sample tests, 2026-10-09)**
- Sample tests: a new or changed sample fails until accepted (tests/samples/accepted.csv); hand-checked values in reference.csv. testkit.R: accept_sample() writes the row after a person checks the expected .rds. **Output changes:** none.

**Added (Convert page, 2026-10-09)**
- Convert page in the tool rail: units, decimal degrees and DMS, UTM (shared core conversions). convert_page.R (UI only) holds the page; it calls only convert.R. **Output changes:** none.

**Added (conversions and time zone, 2026-10-09)**
- convert.R: every unit and coordinate conversion in one place (pressure, length, speed, temperature; decimal degrees and degrees-minutes-seconds; UTM both ways; earth-centred XYZ). Sources are in the file and the hub references. The apps' own copies are gone.
- `zone_text()`, `zone_choices()`, and `time_zone_ui()`/`time_zone_server()` (shell.R): the time zone is a setting in every app.

**Output changes:** none expected. The UTM series is the one WLR used, now checked against PROJ.

**Changed (errors reported, 2026-10-09)**
- `try_or()` and `problems_since()` in audit.R: a step that fails gives its fallback value and goes on the problem list with where and why, instead of passing for "no data".
- The example deployment sheet (templates/metadata_example.csv) uses neutral site and station names and coordinates.

**Output changes:** none.

**Fixed (2026-10-09)**
- Projects: the open project is in the list (and Rename and Duplicate work on it) also when the app was started without a
  saved project folder, as ERT and RS are on first use with raw data only or the automatic folder (`projects_with_open()`).
  **Output changes:** none.

**Changed (packages, 2026-10-08)**
- Package versions are pinned in `renv.lock` (repo root, 91 packages, R 4.6.1). The launcher installs what is missing at those versions into the app's library/ before the app starts (falling back to CRAN's current versions, with a note, if a pinned one cannot be installed, e.g. an older version on Windows without Rtools); a portable copy takes renv.lock with it. **Output changes:** none.

**Added (tests, 2026-10-08)**
- Code standards in CONTRIBUTING.md; style notes for changed files with `Rscript lint_changed.R` (lintr, `.lintr`), never failing. **Output changes:** none.

**Changed (code layout, 2026-10-08)**
- The shell's CSS and JavaScript (shell.R: page style, set-up flow style, shell, context menu, field errors) are files in `core/www/` too; the text is the same character for character. **Output changes:** none.

**Changed (tests, 2026-10-08)**
- Browser page checks (`core/uitest.R`): the first page may take 90 s to load (was 30 s), so a busy computer running several suites at once no longer fails GT's check. **Output changes:** none.
- Browser page checks: a missed "page loaded" signal no longer fails them; the check waits for the page to connect to the app instead, and Chrome gets 60 s to start (`chromote.timeout`). **Output changes:** none.

**Changed (code layout, 2026-10-08)**
- The CSS and JavaScript held in R strings (workbench.R, sheet.R, tsview.R, files.R, flow.R, grouping.R, reference.R, runner.R) are files in `core/www/`, read at start; the text is the same character for character. CS's viewer bundle also copies `core/www/`. **Output changes:** none.

**Changed (2026-10-08)**
- Import into a set-up table that declares no fields (`import_spec_guess()`): the type of each column is judged from its name and the table's rules, so day-first dates, decimal commas and choices are put in order like the deployment sheet's. Notebook layout: panels and cards lift alike; tab bar (CS) tighter. **Output changes:** none.

**Changed (2026-10-08, import hardened; new `core/import.R`, tests in `core/tests/test_import.R`)**
- Import and Paste (every set-up table, the metadata sheet, RS checkpoints) read any reasonable spreadsheet: CSV, text, tab, semicolon or
  bar separated; UTF-8, UTF-8 with a mark, UTF-16 and Windows-1252 text; `.xlsx` and `.xls` (several sheets: the one whose headings fit
  is read, any can be chosen); the kind of file is judged by its content, not its name; titles and blank lines above the headings are
  skipped (the row can be set by hand); empty and duplicate headings are made distinct; non-breaking spaces, zero-width characters,
  N/A, `-`, `#N/A` and other Excel errors are cleaned (each said in a note); web pages saved as .xls, PDFs, pictures, empty and
  damaged files get a plain message on the screen, never an R error. Files up to 100 MB are accepted (the old 5 MB upload limit
  stopped bigger ones before they were read) but a table over 200,000 rows is refused as the wrong file.
- Matching columns: name, label or alias as before, now also with a unit or note in brackets left out ("Latitude (dd)"), an alias's words
  inside a longer heading ("Logger serial number (HOBO)"), "Date in / Date installed / Time out", and a spelling slip, each marked
  "check" on the screen; a field goes to one column only; what was matched last time for the same headings is offered first
  (`config/import_memory.csv`). Two columns on one field is an error that names both, not a silent overwrite.
- Values: dates are put into one form before they go in: Excel serial numbers (45531), day/month/year or month/day/year with `/`, `.` or `-`,
  two-digit years, months in words, 12 and 24 hour times. A date such as 03/04/2024 that nothing in the file settles is an error that
  asks which order (before, it was read month first, and a 31/08/2024 was lost). Decimal commas, thousands separators and the minus
  sign are read; a serial Excel has turned into 2.01E+07 is an error; `123.0` becomes `123`; a choice field takes the choice whatever
  the case, and values that are not one of them are listed.
- Before anything is written the screen says what will happen: errors (stop), warnings (rows with no key, repeated keys, keys already in
  the table, values that are not dates, numbers or choices, with examples and what the app will do with them) and notes; a preview of
  the first rows as they will be written; the button is off while there is an error. Updating needs the key column. Replacing says the
  current rows go (Undo brings them back). **Output changes:** none to any result; metadata imported with day-first dates is now read correctly.

**Added (2026-10-08)**
- Sheet: a column with set choices in the app's table rules (e.g. GT sites `profile`, WLR `mode`, calibration `choice`) is
  edited from a dropdown; a typed or pasted value that is not one of them is outlined in red with what to pick, and Apply waits
  until it is fixed (`sheet_choices()`). Free-text columns are unchanged. **Output changes:** none.
- Workbench data grid: Columns (show or hide each column, decimals per number column), Wrap, and count, sum, mean, min and
  max of the selected cells next to the table tools; kept per app. Sheet: Wrap, and the filter row stays under the heading
  whatever its height. **Output changes:** none (display only).
- Workbench tables (the Standard tables are unchanged). A bar between the chart and the data grid: drag to share the room,
  double-click for the usual size; the height is kept per app. Data grid: sort from each heading (again: the other way, then
  by time), a filter under each heading (`>5`, `<=0`, `1..3`, `=2`, `!=0` or text), drag a heading's edge to resize or
  double-click it to fit, drag the grip to move a column; widths and order are kept per app. Sheet: the first column stays in
  view, a filter under each heading, shift-click adds a sort, Fill down (Cmd/Ctrl+D, undoable), Replace all next to Find,
  decimals per number column (Columns), Rows: compact, normal or tall, Export (the table as it shows, as CSV), resize and fit
  columns, kept per table. **Output changes:** none (display only; Export saves a copy).
- Errors under the field they are about (`ovid_field_error()`, shell.R) instead of message boxes, in the shared dialogs and the apps'
  Workbench dialogs; the field is outlined until it is changed.
- Disabled buttons say why on hover: the Workbench's corrections wait for a selection; the sheet's Apply, Undo, Redo, Delete rows.
- Every table with five or more columns has a Columns picker (show or hide; nothing in the table or its file changes).
- "Looks like it was moved. Split here?" also when the level jumps where a new file starts (`group_level_jumps()`, WLR: water
  above the sensor, 5 cm or more). **Output changes:** none.

**Added (projects and grouping, 2026-10-08)**
- `grouping.R`: "Group loggers by" Serial number (default), Deployment, Download or Raw file, for display and selection only (no change
  to processing or outputs); kept per project (config/view.json). Long gaps in a logger's record are Needs you suggestions ("Looks
  like it was moved. Split here?"), kept in config/logger_splits.csv and used by Deployment where there are no deployment rows.
- `projects.R`: Rename (the folder too under ~/Desktop/Ovid_Projects, else the name shown) and Duplicate (settings, raw folders and
  set-up tables, not outputs), with the name checked as it is typed; the automatic folder is marked. **Output changes:** none.

**Added (small UI fixes, 2026-10-08)**
- Workbench data grid: Find (marks matching cells), Go to date (moves the period) and Copy (selected cells as tab-separated text,
  also Cmd/Ctrl+C). Sheets: a Columns picker. Review queue: "Not a problem" asks why (kept with the decision, inline error when blank).
- Empty Workbench: Go to Import and Open a raw file. Downloads show "Preparing..." then "Saved to Downloads". Notebook layout (GT)
  before the first run: later steps dimmed, marked after import, still open. Chips and badges with 6 px corners.
  **Output changes:** none.

**Changed (only the raw folder is needed, 2026-10-08)**
- With no project folder set (or "/", the home folder, or a folder inside the apps' git folder), every app uses
  `~/Desktop/Ovid_Projects/<app>/Untitled` (`ovid_project_dir()`, util.R), made on the first write; a folder the user sets wins.
- No raw folder set: the run stops with what to do (choose it on 1 Project). The logger list is not written when there is no project.
- Tests: `core/tests/test_raw_only.R` runs every app's pipeline with only a raw folder (no metadata, no project folder).
  **Output changes:** none for a project with its folder set.

**Added (UI design gaps, 2026-10-08; tsview 1.1.0)**
- `reference.R`: the Reference page in both views of every app: the app's guide as a searchable index (Calculated values, Data
  handling, QA/QC, Sensors, Glossary), each topic with where it happens in the pipeline, reasonable values, where it is set, Show on
  my data and the PDF.
- Workbench tabs in pipeline order (`wb_tabs_server(pipeline =)`); switching Standard and Workbench keeps the station or site,
  parameters, period and selected stretch (`ovid_ctx()`), and unsaved table edits carry across (editor.R holds them per file).
- `tsview.R` 1.1.0: a series can carry a reference line drawn in its panel (`ref`), such as the neighbour mean.
  **Output changes:** none.

**Added (set-up Workbench design; workbench 0.9.0, 2026-10-08)**
- `sheet.R`: in the Workbench every set-up table is a spreadsheet: a formula bar (name box, fx, Find, Go to date), edit in place,
  arrows and Tab, Shift ranges with count, sum, mean, min and max in the status bar, copy and paste (tab-separated), Delete, sort by
  a heading, Undo, Redo and Apply (changed cells marked until then; the editor's save keeps the table before it in config/history).
  Formulas (=B2*1.05, =SUM(C1:C4), =ROUND(MEAN(D1:D3),2)): numbers, cells, + - * / ^, brackets, SUM, MEAN, MIN, MAX, COUNT, ROUND
  and ABS, read by a small parser (no eval); the value is saved in the table and the formula beside it (config/formulas/).
- `periods.R`: corrections over a period (`config/period_corrections.csv`): remove, offset, scale, linear drift, fill by
  interpolation or flag, on a target (station, site, logger) and parameters, between two dates; applied by a run in the list's order,
  each logged in the audit trail (stage `period`) and flagged values listed with check `period_flag`; the raw files are never
  changed. The Workbench's **Correct a period** button opens it with the selected cells or chart stretch, or typed dates.
- `workbench.R` 0.9.0: **Needs you** at the top right (matches that are only a guess, loggers in no row, files with no serial, the
  last run's problems, each opening where it is settled); the **Review queue** tab (every flag, worst first, chips per check; Open,
  Remove, Correct or Not a problem, kept in `config/review_decisions.csv`); `wb_process_tree()` (each app's own processing steps in
  the tree); corrections over a period in the clicked value's lineage.
  **Output changes:** none until a project has rows in period_corrections.csv; then the values in those periods change as each
  row says, and the run redoes only the records they touch.

**Added (set-up flow; shell 1.2.0, flow 1.0.0, tsview 1.0.0, workbench 0.8.0)**
- `shell.R` 1.2.0: the numbered set-up flow (1 Bring in, 2 Organize, 3 Correct, 4 Report, 5 Save) with each app's own layout
  (`layout`: rail, icons for WLR, notebook for GT, tabs for CS), step status lines (`ovid_steps()`), the project switcher in the top
  bar (`projects_switch_ui()`), the information panel (`aside`), the Standard | Workbench switch and the Explanations switch.
- `flow.R` 1.0.0: unsaved-changes chip (Apply, Discard), which sites or stations show (`config/display.csv`), the information panel,
  Check the data (one plot per site with its automatic checks, decided in place) and `ovid_colnames()` (snake_case headings shown
  as words with their unit: depth_m -> "Depth (m)").
- `tsview.R` 1.0.0: the Standard view's time-series plot (scroll, wheel zoom, view bar, drag-select statistics, Look closer).
- `workbench.R` 0.8.0: right-drag selects (several stretches add), Look closer opens the Workbench at a time; units under the grid
  headings (`wb_grid(units =)`); the quality-rule range limits drawn as dashed lines on the chart and each panel labelled with its
  unit (`wb_chart_data(units =, limits =)`, `wb_match()`, `wb_limits()`); long parameter names wrap in the tree.
- `report_options.R`: neutral placeholders for the title and file name ({name}, {from} to {to}).
- `hobo.R`: reads the records of a U20 or U20L .hobo file directly (header records, launch time, start delay, interval and the
  logger's calibration; escapes and events), for a download that has no HOBOware CSV export. Checked against the CSV export of 200
  downloads: 99.4% of values identical. Other models still need the CSV.
  **Output changes:** none for files that have a CSV export.

**Fixed (run-through on the Mac, 2026-10-08)**
- `shell.R`: an error inside any handler no longer ends the session (the page used to grey out, the old "crash" after deleting the
  output folder or garbling a set-up table). `observe()`/`observeEvent()` run each handler in `ovid_guard()`: a notice with a
  short reference, the app's error log and the console, and the app carries on.
- `shell.R` (`ovid_output_watch()`): pages notice within seconds when the output folder is deleted or replaced outside the app.
- `editor.R` (`edit_read()`): a set-up table that cannot be read, or lacks columns the app expects, is shown with the columns added
  and a notice instead of breaking pages; the file changes only when saved.
- `manifest.R` (`project_check()`): a read-only project folder, output, cache or config folder, or a file where one of these folders
  should be, stops the run with a plain message (was "cannot open the connection").
- `cache.R`: cached files are written with fast gzip (level 1): as quick as before and 10 to 30 times smaller (GT demo cache 809 MB to
  28 MB). Older uncompressed caches are still read.
- `config.R`: a file that is not a readable zip is refused with a plain message on Import configuration.
- `workbench.R`: a removal saved for one parameter was drawn as pending on every panel of the chart (the grid and the saved rows were
  right); `flow.R`: a check with no end time no longer breaks Check the data.
- R sources hold ASCII only (non-ASCII in strings as \uXXXX escapes).
  **Output changes:** none.


**Fixed (edits show on every page)**
- `editor.R`: one live view of the set-up per window (`live_stamp()`, `live_table()`, `live_config()`, `live_settings()`,
  `live_touch()`). Every page reads set-up tables, the deployment sheet and the app's settings through it, so an edit made
  anywhere (another page, a rename, a switch, an import, another window, a run, a hand edit) shows on every page within a
  second, and at once after a save in the same window. An editor that takes up a newer saved table now calls `on_change` (the
  app's pages refresh as after a save here). A reload (rename, run, project switch) no longer drops unsaved edits in other tables.
- Rename names, the deployment-sheet check, the logger-list columns (shown/hidden, labels), the corrections list, the Projects
  list and the typed-field suggestions follow the live view. Apps: pages that kept their own copy now read it too (CS combined
  records, clock-zone labels, deployment sheet in the set-up check; GT site details, Home landcover count, water-year start and
  zero band from Settings; ERT survey and transect forms, elevations on QC and the Workbench; RS flight form, flight edits on
  every page, sources; set-up check in all five).
  **Output changes:** none.

**Fixed (settings saved when changed)**
- `editor.R` (`settings_autosave()`): a setting is saved a moment after it is changed, not only at the next run. CS, WLR and GT
  save their Settings page this way (a changed project folder had stayed unsaved until a run); ERT its two folders (the
  catalogue switches at the next rebuild). RS has no settings fields (its Projects list saves at once).
  **Output changes:** none.

**Fixed (browser autofill)**
- `shell.R`: no browser autofill in any typed field of any app (names, notes, editor cells, table filters, fields drawn
  later). Safari had offered names from the Mac's Contacts in a site-name box. Fields get autocomplete off, and a name
  holding 'search' that Safari's Contacts AutoFill skips; checkboxes and radio buttons are untouched.
- `shell.R` (`suggest_server()`, called from `troubleshoot_server()`, so every app has it): typed fields offer only the app's
  own data as you type: the last 15 values typed in the same field (kept in app_settings.rds as `typed`), and in any field
  whose label names a site, station or serial, the names from the set-up tables (`RENAMES`) and the deployment sheet.
  `rename.R`: New name offers names of that kind the deployment sheet holds and the set-up tables do not yet.
  **Output changes:** none.

**Added (batch E: projects, metadata, renames, reports)**
- `projects.R`: a Projects list in every app (next to the folders; on Sources in RS). A new project (empty, or with the
  set-up tables of another), opening one, deleting its outputs and cache or the whole folder, and removing it from the list.
  Each project keeps its own folders and settings (`config/project_settings.rds`): the one left keeps them and the one
  opened gets its own back, so new data worked on apart never mixes with the main project. Deleting goes to the Trash
  (Recycle Bin on Windows) after a preview; nothing is deleted while a run holds the project, or a folder holding things
  Ovid did not make.
- `metasheet.R`: the deployment sheet fills what an app's logger list leaves blank for the same logger; where both give a
  value and they differ, the list's is used and the difference is listed (run problems and the GT and WLR set-up checks).
  Dates and numbers written two ways count as the same (`meta_same()`).
- `rename.R`: rename a site or station once and every set-up table that names it follows (cells, and lists such as
  applies_to); a preview of every cell, the tables before kept in config/history, and Undo. Each app declares `RENAMES`.
- `report_options.R`: a Report layout panel on the Export page of CS, GT and WLR: the title and file name (with {name},
  {from}, {to}), a line under the title, who prepared it, which sections, and whether a parameter is drawn on the same scale
  at every site or station, the same span, or its own (`axis_limits()`). Kept with the app's settings.
- `report.R`: `rpt_overview(ylim = )`, the limits shared with other reports (nothing else changed; without it, as before).
- `util.R`: `env_with()`.

**Output changes:** none (reports change only when the new options are used).

**Added (automatic corrections list, batch D)**
- `corrections.R`: everything a run changes in the data on its own, listed in one place. Each processor declares its
  `CORRECTIONS` (what it does; removes, changes, fills or flags; the setting or set-up table behind it; where it is switched).
  The Settings page shows the list with each one's state (on, off, always, or by a set-up table and its row count), and
  gives a switch to settings that had none in the app; a switch is saved with the app's settings only when changed
  (`corrections_cfg()` brings it into the run). Every run log lists them by state (`corrections_log()`).
  An entry may give a `default` (on unless said) and `choices` (a menu instead of on and off).

**Output changes:** none.

**Changed (guardrails, batch D)**
- A failed run no longer leaves a mix of old and new outputs (`manifest.R`). Before each run `output/` is copied to
  `<project>/.output_before_run` (a clone on a Mac's own APFS disk: instant, no space until files change). A run that fails,
  is cancelled or stops to ask a question puts it back, adds its own log, drops the cached results it made (they would let
  the next run skip outputs that were put back) and leaves `output/.run_restored`, which the app shows. A copy left by a run
  whose process was killed is put back when the app starts or before the next run (`output_recover()`). Tested on an exFAT
  drive (T7): WLR's 1.3 GB output copies in 6 s, and the output put back is identical after a run fails part way. No copy is kept, and
  the run log says why, when it would not fit on the drive or the output is over 2 GB on a disk that cannot clone.
- Free space: a run does not start with less than 500 MB free on the project folder's drive (`disk_check()`).
- Cloud-synced folders: a project or raw folder in iCloud Drive, OneDrive, Dropbox, Google Drive or Box is noted at the
  start of the run and in its log, with how many raw files are kept online only on a Mac (`cloud_notes()`). Not stopped.
- `lock_holder()` split from `project_lock()`.

**Output changes:** none.

**Changed (guardrails, batches A and B)**
- Settings kept between runs: `settings_save()` changes only the keys it is given (a Run in CS, GT or WLR replaced the whole
  file and dropped every other setting), writes beside the file and renames it, and keeps the copy before as `.bak`;
  `settings_read()` falls back to it when the file is damaged and the app says so (CS, GT and WLR did not open; ERT and RS
  started with no project folder). No check below changes a setting.
- `run_project()` before every run of every app (`manifest.R`): refuses an unset project folder, a project folder inside a
  raw folder or around one, a raw folder that is not there (a drive not plugged in, which dropped its stations' outputs; not
  in RS, which keeps a drive's last scan), another app's project (`.ovid_project` names the app: two apps in one folder
  overwrote each other's audit files) and a folder holding other files (Desktop, home). One run at a time per project
  (`.ovid_lock`; one left by a process that has gone is taken over). Output or set-up files open in another program (Excel
  on Windows) stop the run before it starts, named. `output/.run_incomplete` stays when a run stops part way and the app
  says so until a run finishes. Each refusal says why; nothing is written.
- Damaged files: a set-up table that is not text stops with its name and the last good copy in config/history
  (`read_cfg()`, class `ovid_bad_table`); set-up tables are written beside the file and renamed (`fwrite_safe()`: the
  editor, imports and the pipelines' own additions); cached data files likewise (`saveRDS_safe()`), and one that cannot be
  read (`cache_load()`) clears the cache and runs once more from the raw files (`cache_retry()`).
- Dates: `parse_dt()` no longer takes a format that reads only the start of each cell (a short HOBOware file cut off in its
  last line was read as year 0023, with PM as AM, and every record dropped): an AM/PM or seconds the format lacks, or a
  two-digit year read as four, rule it out; all but two cells is enough.
- Raw files: those the last run used and that are gone are named (`files_gone_check()`); a file read but adding nothing to
  the output is a problem (unless all it had is in another download); an unreadable file is no longer listed as a copy of
  another (`copy_of()`); file names are one Unicode spelling (`nfc()`, from GT); paths over 250 characters are named on
  Windows; TOA5 headers and data skip blank lines (`toa5_skip()`).
- `testkit.R`: `damaged_file_runs()` and `damaged_table_runs()`, in each processor's tests (OVID_FUZZ=1 for every kind of
  damage). Output on the example data: CS and GT identical; WLR identical but one empty file's note ("no records").

**Added (batch C: deployment sheet and set-up table rules)**
- `deployments.R` (from the metadata design; now tested and sourced by CS, GT and WLR): one deployment sheet for every app,
  `config/deployment_sheet.csv`, the eight columns of `templates/metadata_template.csv` (only the serial needed). Its rows
  feed each app's logger list (GT and WLR through `meta_sheet(deploy =)`, CS through its stations), adding loggers the app's
  own list does not name and never overriding it. The editor's Import matches a sheet's columns by the template's headings and
  aliases (`IMPORT_SPECS`). Under the sheet, "Against the data" (`deploy_check_ui()` in `metasheet_ui.R`) shows how each row
  matches what the last run read (dates, year, name, only one, to choose, no data) and adds the deployments no row claims
  (merged: blanks filled, conflicts listed, nothing deleted). Fixed in the draft: every serial was reported as overlapping
  (a column compared with itself); the west-longitude check assumed one hemisphere and now flags a sign unlike the sheet's.
- `table_rules.R`: what each set-up table's cells must be, read by the editor and the set-up check alike. Every table gets the
  rules its column names imply (dates, numbers, latitude and longitude ranges, periods that run forwards, repeated rows); an
  app adds required columns, choices, keys and known values (`known_from()`: the stations, sites or serials a project has) in
  its CONFIG_FILES entry. `with_declared()` adds the findings to each app's set-up check without repeating its own.
- Editor: Undo (the last 30 changes not yet saved) and, under the table, what its rules find as it is edited.
- The set-up check is asked before ERT's Rebuild and RS's scans too ("Rebuild anyway", "Scan anyway"); a run started anyway
  records the findings in its log (`cfg$run_anyway`, `run_logged()`), in every app. `setup_gate()` in `shell.R`.
- `core/tests/run_tests.R`: tests of the core on its own (deployment sheet, rules, editor). **Output changes:** none.

**Added (metadata template)**
- `templates/metadata_template.csv` (blank) and `templates/metadata_example.csv`: the starting metadata sheet, eight
  columns with only Serial number required (Site, Station, Latitude, Longitude, From, To, Notes). The example shows a logger
  that never moved, one redeployed (same serial, two rows), a swap (new serial, same station), a year-only date and a
  serial-only row. Not read by any app yet. **Output changes:** none.

**Changed (Batch 2: shared plumbing, second part)**
- `logger_files.R` (new; sourced by CS, GT and WLR): the raw-folder listing, checksums reused from the last run, byte-identical
  copies, gaps, and the headers of HOBOware CSV, .hobo and TOA5 files, from the copies in CS, GT and WLR. Each app's reader
  still decides what the columns mean. Small changes where the copies differed, each now done the best way any app did:
  GT reads a tab-separated HOBOware CSV and a TOA5 table with no station name or saved tab-separated (as CS did); WLR leaves
  out macOS ._ files and Office lock files when listing (as GT did) and drops entries of rescanned files the same way.
- `timestamps.R` `clock_faults()`: GT's clock checks on written order (impossible time, stray record, reset, resync). CS
  keeps its own check, which reports and never removes.
- `qc.R`: `FLAGS`, `flag_add()` and `flag_mark()`; CS, GT and WLR keep their own columns for where a flag is.
- CS compares stations with core `neighbours.R` (as GT compares sites): the usual difference between two stations is a
  31-day running median, so a seasonal difference is no longer flagged, and fast spring and autumn changes are allowed for.
  The flag detail now gives the largest departure of each run. New CS test.
- `util.R`: `has_value()`, `kv_table()`, `col_or_null()` (GT and WLR reports had identical copies); `par_map()` and
  `run_workers()`: reading in parallel (forked processes on macOS and Linux, one at a time on Windows), in batches so the
  progress bar moves and Cancel works between them. WLR reads the files it has not read before this way: its first run on
  the example data took 204 s instead of 268 s (10 cores). OVID_WORKERS sets the number of processes.
- `audit.R` `audit_restamp()`; `manifest.R` `project_dirs()` (a folder that cannot be created stops the run with the reason,
  now in GT and WLR too), `outputs_prev()`, `outputs_prune()`, `outputs_done()` (station and site files kept until a run has
  rebuilt or reused them): the parts of a run every processor had its own copy of. The stages themselves stay in each app.
- `runner.R`: `args` passes more arguments to `run_pipeline()`; RS scans now use the shared runner (box at the bottom
  right, Cancel between folders).
- Output on the CS, GT and WLR example data is identical before and after, on a first run and on a run that reuses the cache.

**Changed (Batch 2: runs in the background)**
- `runner.R`: Run (Rebuild in ERT) starts the pipeline in its own R process (callr, already a dependency), so the app stays
  usable while it works. A box at the bottom right of both interfaces shows the step ("Step 3 of 6: stitching by logger and
  table"), the item within it ("12 of 40: 18123 Biomet"), the time taken and Cancel; the Run buttons are turned off in every
  window until the run ends, with a note saying why. One run at a time per app; the window that started it gets the result.
- Cancel leaves a flag file the run looks for at each message (`say`) and each item (`run_tick()`, new in `util.R`). It then
  unwinds to the runner through a restart, past every `tryCatch`, so no step records the cancel as a problem and nothing
  is stopped in the middle of writing a file. The run log ends "cancelled by the user". Files already written stay and the
  next run redoes what the cancelled run did not finish (CS example data: cancelled half-way, then run again, gives the
  same output as one run). A run that has not stopped 30 s after Cancel is ended.
- `run_tick(i, n, what)` in the main loops of CS (file headers, logger tables, stations), GT (loggers, quality rules, sites),
  WLR (loggers, deployments) and ERT (survey files, quality checks): at most four lines a second, left out of the run log;
  nothing outside a background run. `run_tick`, `run_check_cancel` and `RUN_TICK` are not part of any step's code
  fingerprint; the loops that call them changed, so the first run after this redoes those steps once.
- `OVID_RUN_SYNC=1` runs in the app's own process as before (the apps' tests set it; also used when callr is missing).
- A WLR or GT run that needs the time zone of files that state none still asks; the question comes when the run stops.
- RS keeps its own background scans for now.

**Changed (Batch 2: shared plumbing, first part)**
- Helpers each app had its own copy of are in core: `out_dir()`, `zip_dir()`, `step()`, `page_head()`, `empty_msg()`,
  `editUI()`, `cfg_mtime()`, `run_mtime()`, `%|%`, `%||%` (NULL or empty), `thin()`, `rx_escape()` (26 app copies gone).
- `norm_serial()`: one spelling of a serial number, with `SERIAL_KEEP` set by each app ("alnum" by default; WLR "digits").
- `correction_span()` and `shift_times()` (`timestamps.R`): the start/end span of a clock correction and the shift or
  prorated drift, used by the clock corrections of CS, GT and WLR. Each app keeps its own table and audit lines.
- `fmt_span()`: one way to write a span of seconds ("45 s", "75.5 min", "1.5 h", "3 days"; sign kept, blank when missing),
  GT's version, replacing the CS, GT and ERT copies. CS audit and problem lines for spans of 60 to 120 min now read in
  minutes ("90 min", was "1.5 h"); ERT shows short survey durations in seconds and no longer rounds them to whole minutes.

**Changed (Batch 1: safety net)**
- Cache keys per step: `code_fingerprint()` hashes only the code a cached step runs (its entry functions and everything they
  use, followed through the app's and core's files; comments and layout do not count; `say()` and settings are left out).
  Each app keeps a `STEP_HASH` per cached step instead of one `CODE_HASH` over every file, so an edit to a report, a plot,
  a page or a core file a step does not use redoes nothing. On the GT example data a changed core report function now reuses
  every logger and site (21 s instead of 123 s); CS no longer re-reads every logger after a core edit. `code_names()` limits
  the search to names the code files define, so the hashes are the same wherever the pipeline is sourced. `CODE_HASH` stays
  for the run manifest. The first run after this redoes everything once (new keys).
- `core_shadows()` / `warn_core_shadows()`: an app function with the name of a core function (which would replace it for
  every caller) is reported at start-up and fails the app's tests; `say()` is the one allowed. CS `load_configs()` is now
  `cs_load_configs()`, WLR `read_lines_any()` is now `wlr_read_lines()`, and CS's copy of `num()` is gone (identical to core's).
- Output on the CS and GT example data is identical before and after (every output file compared, run ids and times aside).
- Run log: every run leaves `output/logs/<start>_<app>.log` in the project (kept after the app closes, newest 50): versions
  and folders (home as `~`), what the run printed, each warning and message, and for an error its reference (`E-` and six
  characters, the same for the same message) and the calls that led to it, then the time taken and whether it finished.
  Each app's `run_pipeline()` is now `run_logged()` around `run_pipeline_steps()`. Errors outside a run (a page or a
  button whose code stops) go to `~/.ovid/logs/<app>_app.log` (`log_app_errors()`).
- Troubleshooting zip: the lifebuoy in every app's top bar (`troubleshooting_zip()`, `troubleshoot_server()`) saves one zip
  with a reference code: versions, the newest run logs and the app's error log, problems and the run records, the set-up
  check as it stands, the set-up tables (columns that look like passwords or tokens left out) and when each was saved. No
  raw data, nothing over 5 MB, home folders shown as `~`; the readme lists the errors in its logs by reference.
- `build/renv.lock` and `build/make_lockfile.R`: R 4.6.1 and the exact versions of the 81 packages the five apps use (from
  each launcher's list, the core's and the optional ones), for the bundled-R build and `renv::restore()`.
- `testkit.R`: reader tests on real sample files. Each processor keeps one small real file per format in `tests/samples/`
  (picked by `tests/make_samples.R <folders>` with the app's own sniffer: CS TOA5 and TOB3, WLR HOBO CSV and binary,
  Solinst CSV and XLE, GT HOBO, GeoPrecision CSV and F2B, RBR HEX and TXT, EM50 XLS; ERT AGI STG and EarthImager STG) and
  what its reader made of each; a test reads each twice (identical) and against that (`OVID_UPDATE_SAMPLES=1` saves a
  deliberate change).
- `uitest.R`: click-through tests in a real browser (chromote): the app in its own R process, every page of the rail and
  the Workbench clicked, each failing on an output error, a JavaScript error or an error the server writes.

**Changed**
- `code_hash()` leaves out the core files that only build screens (`CORE_UI_FILES`: `shell.R`, `workbench.R`, `editor.R`,
  `files.R`, `launcher.R`; no pipeline sources them), so a change to an interface never makes an app redo its work. The
  fingerprint changes once with this: each app redoes all loggers once on its next run.
- `workbench.R` is workbench 0.5.0: the data view's parts are shared by every app's Workbench (they were CS's):
  `wb_data_ui()` (chips, layout, period, overview strip, chart and toolbar, cell bar with the app's corrections, grid),
  `wb_chart_ui()`, `wb_chart_server()` (the chart's data as messages, full resolution for a zoomed-in window, Use as period),
  `wb_chart_data()`, `wb_grid_cells()` (optional decimals per column), `wb_sel_cells()`, `wb_sel_table()`, `wb_state_chip()`,
  `wb_flag_runs()` (periods from a per-row flag column), `wb_overview_plot()`, `wb_keys_js()`, `wb_preview()` /
  `wb_html_table()`, `wb_digits()`, `wb_fmt()`; and the frame: `wb_tools_tree()` (the Standard pages as a tree),
  `wb_tabs_server()` (Import, the data view and the pages opened last), `wb_setup_tree()` and `wb_open_attr()` (the set-up
  tables, each opening the page and tab that edits it), `wb_watch_outputs()` (outputs written by another window are read
  again), `wb_redone()` (the run message). `wb_page(theme =)` takes a bslib theme, for the Bootstrap 5 apps.
- Workbench 0.6.0: a point chart for records that are not a time series (`WB_XY_JS`, `wb_xy_ui()`, `wb_xy_message()`; ERT's
  pseudosection): points at x and y coloured by a value with a colour bar, flagged and saved states drawn as rings, box zoom,
  wheel zoom, pan, and a click or a box that selects the points' rows in the grid. `wb_data_ui(xy = TRUE)` uses it and drops
  the period. The grid selects whole rows by key from a chart (`wbGridSelectRows`). The data view's tool row keeps its controls
  on one line in Bootstrap 5 apps too. `wb_xy_message(equal = TRUE)` draws x and y to the same scale (positions in metres, RS).

**Added**
- `standards.R`: one processing-level scale for the suite (`PROC_LEVELS`: L0 raw, L1 quality controlled, L2 corrected, L3
  gap-filled, L4 derived, mapped to the drone levels and provisional / approved; `proc_level()` from a variable's WMO codes,
  `proc_level_label()`, `proc_levels_text()` for readmes); the WMO codes in CF terms (`cf_qc_atts()`: `flag_values`,
  `flag_meanings`, `status_flag`); and a NetCDF writer in base R (`nc_write()`, classic format with 64-bit offsets, read back
  by `nc_read()`; checked against SciPy's reader) with CF time (`nc_time()`, `NC_TIME_ATTS`), ACDD-1.3 global attributes
  (`acdd_atts()`) and the station variables of a single-station file (`nc_station_vars()`). No new package.
- `trend.R`: Theil-Sen, Hodges-Lehmann and the Mann-Kendall test with the Hamed and Rao correction (WLR's, now shared; `min_n` lets a short annual series be tested without the correction). WLR's barologger checks give the same results.
- `metasheet.R` and `metasheet_ui.R`: the metadata sheet, an optional table of what people know about what was measured
  (`config/metadata.csv`), for when there is no metadata file. Each app gives the fields its pipeline can use (`META_FIELDS`:
  label, type, unit, choices, use, aliases, which fields identify a row); each project can relabel, hide or retype them, change
  a list's choices and add columns of its own (`config/metadata_fields.csv`), which are kept, shown and exported. Every field
  but the key is optional. The screen fills it from what the last run found, from rows pasted from a spreadsheet, or from a CSV
  or Excel file with its columns matched by heading (`meta_guess`), and adds, updates by key or replaces rows (`meta_merge`).
  Values are read by type (`meta_values`: a number typed with its unit, a date, a list); a value that cannot be read is left
  blank and noted, never an error.
- Paste and Import in every set-up table editor (`editor.R`, with `metasheet_ui.R`): rows copied from Excel, or a CSV or Excel
  file, with its columns matched to the table's.
- `editor.R`: the set-up table editor every app uses (`ovid_edit_ui()`, `ovid_edit_server()`; it was CS's). The same table
  can be open in both interfaces and in several windows: a copy with no unsaved edits takes up a newer saved version within two
  seconds, and one with unsaved edits asks before it overwrites it (`file_stamp`). `append`, `mutate` and `replace` start
  from the saved version and save at once; every save keeps the version before it in config/history; viewer mode writes nothing.
  Each app passes its own table renderer (`dt =`).
- `key_rows()` and `key_cfg()` (`cache.R`): the rows of a set-up table, and the settings, as a cache key by value, so an empty
  table and an empty part of a longer one key alike, and a run from the app reuses what a run from the command line made.
- `tz_rows_for()` (`timezones.R`): the rows of the time-zone table that can apply to a logger's files whatever their first
  reading, so a time-zone row redoes only the loggers it can match.

**Fixed**
- The Workbench's script registered its clear-selection message with a handler Shiny refuses (no argument), which also stopped
  the next one, open-a-table, from being registered: a correction left the grid selected, and opening a set-up table from the
  inspector did nothing.

**Added**
- `workbench.R` (workbench 0.4.0): the Workbench interface layout, opt-in beside the Standard shell. `wb_page()` (title bar with
  the app icon, project, the Standard | Workbench switch and Import / Run / Export; tree, main and inspector panes; status bar),
  `wb_wanted()` (picks the interface from `?ui=`, then `OVID_UI`, then the app's setting; Standard by default), and the pieces
  `wb_row` (with a dot for unsaved changes), `wb_tab`, `wb_sec`, `wb_fact`, `wb_kv`, `wb_step`, `wb_state`. `wb_grid()` is a
  spreadsheet with its selection script: cells by click, drag, shift-click and cmd/ctrl-click, records by their time, parameters
  by their heading, keys; the selection comes back as runs of rows per column. `WB_CHART_JS` is a chart drawn in the browser
  (a panel per parameter on one time axis): drag to zoom, wheel to zoom in and out at the pointer, alt-drag or sideways wheel to
  pan, double-click to reset, shift-drag or a click to select in the grid, with the grid's selection highlighted on it. Its data
  come as messages; a long period comes thinned to the low and high of each stretch and a zoomed-in window at full resolution. An app's Standard pages can sit in the Workbench's
  main pane in the hidden tab set `nav`, so `ovid_go()` and `data-ovid-go` links work there; `data-wb-open` opens a page and
  then a tab or folded section on it. The inspector hides on those pages. Styles for pages, cards, forms, tiles, dialogs,
  notifications, the grid and corrections not yet run.
  Colours come from the app's palette, so each app keeps its theme. Dark only. Used by CS, WLR and GT. Not part of the code
  fingerprint (see `code_hash()` above).
- `OVID_SCHEMES$`olive-crt`$roles`: olive-crt's Neovim palette with its own role names (bg, bg_alt, bg_statusline,
  bg_visual, border, the error/warn/info/hint grounds and the rest), used by CS. Dark only.
- `olive_crt_palette()`: those roles in the token names the shell and the Ovid design system read (green = ok = teal, aqua =
  sand, accent = olive). CS builds its palette from it; WLR, GT, ERT and RS keep their own schemes.

**Output changes**
- None. `metasheet.R` is new pipeline code, so each app's code fingerprint changes and its next run redoes everything once.



## 1.14.0 (2026-10-06)

Affects CS, WLR, GT and ERT. Any core change makes every app redo all loggers on its next run.

**Added**
- `qc_rule_ids()` and `qc_read_rules()`: every row of a rule table keeps a `rule_id` (Q-01, Q-02 ...), given once and saved to
  the file, so a flag can name the row that raised it after rows are added, edited or reordered. A table in `CONFIG_FILES` opts in
  with `rule_ids = "Q"`, and `load_configs()` then reads it this way.
- `qc_spike_idx(confirm = 5)`: a candidate must also be more than the threshold from the running median of that many readings,
  so a good reading between two dropouts is kept. `qc_step_idx(min_hours = 1)`: no rate is taken over less than that many hours.
  Both default to the old behaviour (WLR and GT unchanged).
- `qc_flags_table()`: `flags.csv` in every app keeps its own columns first and ends with the same four: `rule_id`, `qc_code` (the
  WMO code the check maps to), `app` and `run_id`.

**Output changes**
- `flags.csv` gains four columns at the end; rule tables gain a `rule_id` column. Values and removals are unchanged.

## 1.13.0 (2026-10-06)

Affects CS, WLR and GT (and ERT for the PDF fix). Any core change makes every app redo all loggers on its next run.

**Added**
- `zone_for(..., unzoned = )`: a zone for files that state none (NA = the base zone, as before), and `unzoned_check()`, which asks the app when no file in a run states its zone.
- `qc.R`: the shared mechanics of quality checks. `qc_runs`, `qc_run_id`, `qc_spike_idx` (optional threshold that follows a
  sensor's usual step), `qc_flat_idx` (minimum run, zero-exempt band, how gaps count), `qc_step_idx` (a change faster than a rate
  per hour), `qc_cond_runs_idx` (a condition lasting a given time).
- WMO quality control codes (BUFR code table 0 33 020): `WMO_QC`, `qc_wmo_register`, `qc_wmo_class`, `qc_wmo_combine`,
  `qc_wmo_worst`. Apps register what each of their checks means.

**Changed**
- CS, WLR and GT now call the shared spike, flat-line and run functions instead of their own copies.

**Fixed**
- `report.R`: PDF reports chose cairo whenever R reported it, which failed on a Mac without XQuartz and stopped the WLR and GT
  test suites. Cairo is now used only when it actually loads; otherwise the plain PDF device is used.

**Output changes**
- None from the refactor: CS, WLR and GT gave identical output on real data before and after.

## 1.12.0 (2026-10-05)
- `read_metadata_folder` and `apply_config_import(mode = "update", by = )` for pulling a metadata folder; `config_after` for a preview. (`read_metadata_folder` removed 2026-10-08.)

## 1.11.1 (2026-10-05)
- An end date with no time in a set-up table covers the whole day.

## 1.11.0 (2026-10-05)
- `timestamps.R` (corrupt timestamps among good records), `distinct_cols` (colour-blind separation). First version on GitHub with
  all five apps (shell 1.1.0 adds each app's icon).

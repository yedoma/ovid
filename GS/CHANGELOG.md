# ovid GS changelog

GS was called ERT until 2026-10-14; the entries below that date use the old name.

Newest first. Each entry gives the date, what was added, changed and fixed, and **Output changes**: whether results a user already
has would come out differently, and why. Entries before October 2026 are taken from the git history and are shorter.

## Unreleased

**Fixed (Workbench profile placement, 2026-12-17)**

- Opening a project without radar tracks no longer raises a GPS lookup warning.
- Repair invalid saved settings in the placement dialog. Each invalid field has guidance. Use original positions resets the form before saving.
- **Output changes:** None until you save and rescan. The editor checks for changes to the saved table before replacing it.

**Fixed (elevation checks and QC, 2026-12-16)**

- Workbench QC accepts electrode status files. Survey Find retains selection when the filter is cleared.
- **Output changes:** Descending profiles keep heights with their original electrodes. Invalid electrode IDs no longer select a different electrode. Interpolation skips invalid distances and needs two distinct positions.

**Added (profile placement, 2026-12-16)**

- In Workbench, Edit data, shift, reverse or scale a survey and rescan. Each scan starts from instrument positions.
- **Output changes:** Corrected surveys carry the original horizontal coordinates alongside the new positions.
  Plots, spacing, pseudo-depth and inversion exports follow the placement. Heights, geometric factors, resistance
  and apparent resistivity retain their recorded values. Existing projects default to no correction.

**Added (electrode imports and survey examples, 2026-12-16)**

- Electrode imports now recognise heights, distances, identifiers, ranges, status and date headings.
- Reference can display the selected survey's geometry, resistivity, distribution, error model and other recorded channels.
- **Output changes:** No changes to saved measurements. The import preview checks types before a user accepts a table.

**Changed (Survey data, 2026-12-16)**

- Survey measurements now scroll continuously. Find searches all measurements.
- **Output changes:** None. The exported data is unchanged.

**Fixed (Simple edits, 2026-12-16)**

- Simple checks project destinations before saving and undoing edits.
- **Output changes:** None for ordinary projects. A link into raw data stops the write.

**Fixed (project table writes, 2026-12-16)**

- Checked project edits before writing through linked folders. GS reads missing settings as defaults when browsing.
- **Output changes:** None for ordinary projects. An unsafe destination stops the edit before writing.

**Fixed: opening a catalogue again never replaces the copy already there (2026-11-03; GS 0.6.0).** Importing a catalogue
zip removed an earlier import of the same name, with its saved edits. A zip is now checked (no path outside it, a
catalogue in it), unpacked and laid out in a staging folder, and only a complete copy is put in place; a second import of
the same file opens as name_2. A malformed zip or a failure while staging leaves everything as it was. **Output changes:**
none.

**Faster GPR scan (2026-11-01).** The GPR folders are listed once instead of once for each kind of file (.rad, .cor,
.mrk, .rd3/.rd7, partial downloads); the same files are found (287 on M's Loggers folder). **Output changes:** none.

**Faster (2026-11-01).** Survey files read for the first time, and the quality checks of surveys with nothing cached,
are worked out in parallel before the run goes through them in order (problems reported in the same order): a cold run on
M's GS project 65 -> 36 s, with the previews drawn in parallel too (the first in the main process, which readies the
macOS font system; any a worker misses is drawn again there); all 1,923 output files identical. **Output changes:** none.

**Fixed (narrow windows, 2026-10-31).** GPR processing folds from three columns to two below 1400 px and one below
1100 px (it scrolled sideways by up to 431 px and its picks and markers overlapped); its button and number rows wrap.
**Output changes:** none.

**Changed (one way of writing things across GS, 2026-10-30; Plot_table_standards A4)**
- Apparent resistivity is labelled one way on every chart, colour bar and the Simple view: "Apparent resistivity
  (Ω·m, log)" (were "ohm-m, log", "ohm-m, log scale", "log10 ohm-m", "ρa (Ω·m)"); where the values themselves are logs
  (the Survey range slider, the Workbench colour bar) "(log10 of Ω·m)". Resistance and contact resistance in Ω.
- Workbench axes in sentence case ("Distance along line (m)", "Pseudo-depth (m)", "Change (%)").
- Chart captions at 11 px (were 8, under the type scale); GPR "has 1 trace" (was "1 trace(s)").
- Every pseudosection uses one colour scale: the Survey page's Colours, Viridis by default with Spectral an option (M, 9 Oct);
  Stack and Simple followed their own (Spectral, red-blue) before.
- Every Standard page opens with the shared page title and About (Home, Archive, Stack, Map, GPR map, GPR processing,
  Survey, QC, Set-up tables had none; CS, WLR and GT have one on every page).
- **Output changes:** catalogue preview images are drawn in Viridis (were red-blue); data files unchanged.

**Fixed (found by the click-through test, 2026-10-30)**
- GPR: the radargram and map listeners no longer warn "plotly_hover event ... not registered" before their plot is drawn.
- Scan with no raw folder there (a new install's default ~/Projects/Ovid/Projects/GS/raw) asked "the set-up needs attention ... Scan anyway"; it now says to choose the folder with Browse…, then Scan. "Review the set-up" in Simple goes to Import.
- A missing file whose path holds a space was run as a shell command by fread(): every file read names it as file= (20 calls).
- Simple, View: "No date" broke the tiles (x[!dated] is a not-join in data.table); Export, Survey data and Previews on an empty project failed the download: they now download a note.
- **Output changes:** none.

**Tests (2026-10-29)**
- The Workbench structure check names the part that fails (it failed once in a full parallel run and could not be repeated). **Output changes:** none.

**Changed (names, 2026-10-29)**
- read_mrk is now read_gpr_mrk (MALA marker files; RS reads DJI geotag files). **Output changes:** none.

**Docs (2026-10-29)**
- Reference guide: the reciprocal error model, as in the hub. **Output changes:** none.

**Docs (citations, 2026-10-29)**
- Reference guide: the geometric factor cites Telford et al. 1990, Loke 2004 and Binley and Kemna 2005, as the hub does. **Output changes:** none.

**Docs fixes (2026-10-29)**
- Guides checked against the app: reference guide and how-to: QC profiles saved in the Workbench; button names Export survey (ZIP) and Export view (PNG). **Output changes:** none.

**Docs (2026-10-29)**
- New quick start and how-to guide (docs/GS_quick_start.*, docs/GS_how_to.*: md, html and pdf), built by docs/build_guides.R on
  the reference guide's dark page in GS's accent, with figures from the test archive. Simple: "1 survey has", "1 GPR line",
  "no date" in place of "1 have", "1 GPR lines", "0 years". **Output changes:** none.

**Fixed (Simple view, 2026-10-29)**
- A catalogue with no derived surveys (parent_ids read as logical NA) broke the Simple view's Import, View and Edit with
  "non-character argument". **Output changes:** none.

**Added (the Simple view, 2026-10-28)**
- simple/simple_gs.R: the Simple view (?ui=simple), on the side the ERT | GPR switch shows. Import: the folders, Scan and a checklist
  (files sorted, ERT data read, originals found with their derived sets folded, GPR lines complete, surveys with a site and a date)
  with the archive's folders. View, ERT: filters (by folder, by site, need a look, no date) and a search, a tile per group with a
  preview, arrays, dates (marked (folder) when only a folder name gives one) and the median share flagged under the QC profile
  (amber above SIMPLE_LOOK_PCT, 10 %, with a link to QC), the group's surveys (originals; derived sets folded) and the pseudosection
  of one (apparent resistivity or error, flagged points ringed and kept). View, GPR: lines by day or folder, their GPS tracks and
  the radargram of one (view only). Edit (ERT): sites (name, place, environment; a rename through rename.R, RENAMES$site new in
  R/config.R), which site each survey is at, and a survey's name, date, transect and quality, with dates and sites from folder names
  proposed for review; writes sites.csv, surveys.csv and transects.csv only. Export: the catalogue report (HTML), the catalogue
  tables, the survey data (measurements with flags beside the original file) and the previews (zip).
- QC profiles, manual flags, electrodes turned off and elevations are edited by hand only in the Workbench (wb_only); Mark off on QC,
  saving a QC profile and adding or clearing elevations ask for the Workbench. ?page= opens a Standard page from a link. app.R
  sources core report.R and rename.R. Tests added.
- **Output changes**: none.

**Changed (folders under ~/Projects/Ovid, 2026-10-21)**
- The default raw archive is ~/Projects/Ovid/Projects/GS/raw (was ~/Desktop/ERT); projects go in ~/Projects/Ovid/Projects/GS.
- Set-up: projects and raw data kept in the old Desktop folders are not found by default any more; open them from their new place.
- **Output changes**: none.

**Changed (finding the core, 2026-10-21)**
- The launcher and pipeline look for the shared core in OVID_CORE, core/ inside the app and ../core beside it only; the old
  ~/Desktop/Ovid fallback (and its Windows Desktop\\Ovid twin) is gone. The launcher's not-found message says to keep the app beside
  core/ or run Make_Portable.bat.
- Set-up: a core kept only at ~/Desktop/Ovid is no longer found; put core/ beside the app or set OVID_CORE.
- **Output changes**: none.

**Fixed (stale problems, 2026-10-21)**
- audit/problems.csv is removed by a clean run instead of keeping the previous run's problems (as RS).
- **Output changes**: none.

**Changed (colours follow the colour scheme, 2026-10-20)**
- Map: survey-year lines, the "no surveys" line, transect start and end, site markers and the legend ground take the scheme's colours (Settings > Colours); site names and GPR marker numbers on the map stay white on satellite imagery (MAP_LABEL_COL, M).
- GPR: thaw-depth line and picks, field markers, A-scan and the GPS tracks (picked / other) take the scheme's gold, orange and blue.
- Pseudosection: the scheme scale (was "Kanagawa") is named after the scheme in use and built from its colours; "Greys" runs from its panel ground to its text. Spectral and Viridis are unchanged. A flag reason drawn in white now takes the scheme's text colour.
- **Output changes:** in the Kanagawa scheme red and violet are the lifted ones used elsewhere in GS (#E76B79, #9E88C2), springBlue is blue mixed with teal (#7CA2BC) and a flag reason once drawn white is the text colour (#DCD7BA); other schemes now draw these in their own colours. Exports and statistics unchanged.

**Changed (failures reported, not hidden, 2026-10-20)**
- 1 failure now reported (electrodes.csv in an export); 20 defaults commented as safe. Scanning shows a notice when the set-up check cannot run.
- **Output changes:** none for readable projects; a part that cannot be read or made is now on the problem list.

**Changed (Workbench grid helpers to core, 2026-10-20)**
- wb_num() and wb_cells() are core's (core/workbench.R). **Output changes:** none.

**Changed (map with nothing located, 2026-10-20)**
- The transect map opens on the picked transect, else all transects, else the project's sites, else the whole world (map_view() in R/maps.R; it used to fall back to a fixed field point). The "point not understood" message gives a neutral example. Test in tests/test_bad_files.R.
- **Output changes:** none.

**Added and fixed (tests: samples, damaged files, golden project, derived values, 2026-10-19)**
- tests/samples: real files for every format GS reads: the AGI .cmd and .crs of the SCH-INV line, an IRIS Prosys export (60 of 1958 quadrupoles), a Res2DInv file, and a MALA GPR line (.rad, .rd3, .cor, .mrk); reference values from the raw files (the .rd3 values from its bytes, read apart from R) in reference.csv. tests/samples.R reads the companions and GPR files with their own readers.
- tests/test_bad_files.R: every sample emptied, cut in half and cut to 3 lines; an .stg in feet, a line with an electrode never used, a record with no positions, GPR lines with no traces, no sample count or a cut data file, positions in UTM or swapped.
- tests/test_golden.R and tests/golden: the SCH-INV line with its .cmd and .crs, an EarthImager subset, the IRIS export and a Res2DInv file; outputs compared with tests/golden/expected (numbers to 1e-9 of their size), failing until accepted.
- tests/test_formulas.R: geometric factors per array (Telford 1990), rho_a = K R against the IRIS and AGI instruments' own values, the CPERS QC rules (9 SD, reciprocal error, moving median, bad electrode), the reciprocal error model, electrode heights, GPR velocity, depth and distance. run_tests.R runs all three.
- Fixed: a folder whose files were all empty (or held no survey file) stopped the run.
- Fixed: an .stg with Unit: feet kept its positions in feet in columns named and used as metres (spacing_m, length_m, geometric factors); positions are now converted (x 0.3048) and the survey's processing says so. The apparent resistivity stays as the instrument wrote it.
- Fixed: a GPR header saying 0 traces with an empty data file was "ok"; it is now "no traces (the header says 0)".
- File audit: an empty file says "empty file"; an AGI .cmd or .crs read with a survey names that survey and what was taken from it (it was listed as an unused companion).

**Output changes:** .stg files in feet: positions, spacing, length and geometric factors in metres. file_audit.csv: status and used_in of empty files and of .cmd / .crs companions. gpr status of zero-trace lines.

**Changed (combined ERT/GPR icon, 2026-10-17)**

- New icon: a gold radar trace above a purple ERT sample section. The app headers, browser-tab icon, platform icons and documentation banners use this artwork. **Output changes:** none.

**Changed (toggles, 2026-10-14)**
- QC rules, GPR processing steps, Before / after, Topography, Markers, Legend and the list filters are toggles. **Output changes:** none.

**Renamed (ERT is now GS, 2026-10-14)**

- The app is GS (geophysical surveys), as it now covers GPR as well as resistivity: folder `GS/`, `gs_pipeline.R`,
  `Open GS (Mac).command`, `Ovid_GS.bat`, `GS_reference_guide`, downloads named `ovid_gs_<what>_<date>`, environment
  variables `GS_RAW_DIRS` and `GS_PROJECT_DIR` (the `ERT_` names still work). The ERT | GPR switch keeps its names.
- Projects made as ERT open unchanged; `~/Desktop/Ovid_Projects/ERT` stays the projects folder until a `GS` one exists.
- **Output changes:** new flag lines say `app = GS`; values are unchanged.

**Changed (one review list, project menu, time zone, 2026-10-09)**
- The project menu is in the top bar; Settings lists the projects and has the core time-zone control, used for surveys whose files carry no zone. **Output changes:** none when it is left blank.
- Map and transects saves only the folders it changes, not the whole settings.

**Changed (removals and fold-ins, 2026-10-09)**
- Home shows the counts and Scan; the "What the scan found" table and its Open buttons go (the surveys are listed on Archive). **Output changes:** none.
- A survey's transect is set only in Archive (Add to transect) and on the Map; Stack and the survey form show it read only. **Output changes:** none.
- One Compare control on Stack and the Workbench's Panels: Compare with... (off) and Both kept at least (%), kept in step; Stack compares from the survey selected in its table, else the first. **Output changes:** none.
- GPR processing is one screen in both interfaces, the Workbench's flow (ordered steps with switches, versions, Undo, Apply to all, Before / after, markers table and CSVs) with Standard's display settings (across, topography, markers, colour limit and palette, deepest depth); the Workbench's GPR flow tab goes, its A-scan shows in the inspector on GPR processing. **Output changes:** none.
- Each GPR processing step shows its switch and a one-line summary, with its settings folded under it. **Output changes:** none.
- The GPR Lines page folds into the GPR Map (folders, Search again, All lines found). **Output changes:** none.
- Map: one Export view (PNG) button that follows the Legend checkbox; the transect table drops its All / By year / By project choice. **Output changes:** none.
- Survey > Geometry: one file input for an elevation table or a GNSS file, told apart by its columns. **Output changes:** none.
- Survey: Display options keep colours and range (flagged points by reason and point size 7, as before); the inversion fields are hidden (values already saved are kept). **Output changes:** none.
- One survey export, on Survey, with a choice of QC profile (or the QC page's limits); the QC page's export goes. **Output changes:** none.
- Electrodes are turned off on the QC page only, now also for a whole transect over a period; the Workbench's Electrodes off and Drop electrode and the electrode_status.csv tab go. **Output changes:** none.
- The Workbench remembers the panels ticked on its own (app_settings.json); Save this view goes and config/wb_stack_view.csv is no longer written or read. Settings drops the Folders card. **Output changes:** none.

**Fixed (review decisions and set-up notice, 2026-10-09)**
- "Set-up changed since the last rebuild" no longer follows GPR picks, markers, flows or the saved Workbench view, which a rebuild does not read.

**Fixed (damaged run record, 2026-10-09)**
- A damaged output/audit/run_manifest.csv no longer stops the Set-up page with an error; it is read as empty. **Output changes:** none.

**Fixed (review items, 2026-10-09)**
- No lights: Kept %, Quality, Flagged, the problems count, Safe to scan and the reporting checklist are plain numbers and text; the survey tree no longer warns under 75 %; the contact guide lines are one neutral colour, named by their values. **Output changes:** none.
- Every profile in qc_profiles.csv is checked at a scan, those saved on the QC page and cpers too; Settings has "QC profile of the catalogue" (default: the first built-in). **Output changes:** flags.csv and survey_stats.csv gain rows for those profiles.
- The Survey export uses the catalogue's profile and is named by it; the QC export is named by the profile its limits started from. **Output changes:** QC export file name.
- The set-up check says transects are added on the Map page. **Output changes:** none.
- Delete the last marker, beside Delete the last pick (GPR processing and the Workbench's GPR flow). **Output changes:** none.
- A GPR line with no saved flow starts from the defaults, not the line before; at start the preset no longer overwrites a line's saved flow. **Output changes:** none.
- One name for the share kept: "Kept %" (Archive, Survey, QC, Home, Workbench, the exported index.html); the Workbench's Stack tab is "Panels" and Standard's Home is "Home" in its page tree; "Scan" everywhere for reading the archive. **Output changes:** catalogue index.html column heading.
- One default colour scale for apparent resistivity, 1 to 10,000 ohm-m, on Stack, Survey and the Workbench (each still settable); the Workbench's Compare with uses Stack's "Both kept at least (%)". **Output changes:** none.
- "Open" in Archive's group-by opens the survey in this interface instead of reloading into the Workbench. **Output changes:** none.
- The context bar covers Stack and GPR processing; the app.R header lists every page; an unused Reference output removed. **Output changes:** none.

## 0.5.0 (2026-10-10), needs core 1.15.0

**Changed (ERT | GPR switch, 2026-10-09)**
- ERT and GPR are two sides of the app, with a switch beside "ovid // ert" in Standard and the Workbench (core areas): the count of
  surveys and of viewable GPR lines on each side, Alt-1 / Alt-2, `?area=gpr`. The GPR page is split into three pages, GPR (Map),
  GPR lines (Lines) and GPR processing (Processing). With no line yet the GPR side says so, with Add folders to scan and Go to ERT.
  Reference, Set-up tables and Convert show on both sides; the Workbench's GPR flow tab is on the GPR side. **Output changes:** none.

**Changed (sample tests, 2026-10-09)**
- Sample tests: a new or changed sample fails until accepted (tests/samples/accepted.csv); hand-checked values in reference.csv. **Output changes:** none.

**Added (Convert page, 2026-10-09)**
- Convert page in the tool rail: units, decimal degrees and DMS, UTM (shared core conversions). **Output changes:** none.

**Changed (packages, 2026-10-08)**
- The app and its pipeline no longer install packages when they start: a missing one is named, with how to get it (the launcher installs the versions in renv.lock). **Output changes:** none.

**Fixed (2026-10-08)**
- No "Couldn't coerce the value argument to a date string" warning at start (the Survey page's empty date box). **Output changes:** none.
- An empty survey file no longer gives a missing header line when its format is judged (`R/importers.R`, found by the new style check). **Output changes:** none for files with content.

**Fixed (2026-10-08)**
- Archive (module pilot): double-clicking a survey, or Open, goes to the Survey page again; the Year filter keeps its choice when the catalogue changes (after Add to project or Add to transect), like the Project filter. **Output changes:** none.

**Changed (code layout, 2026-10-08)**
- app.R from 207 to 102 lines: its helpers moved to pages/fct_outputs.R (reading the outputs), pages/utils_tables.R (theme and table style) and pages/utils_setup.R (set-up table editors), sourced in the same place. Code unchanged line for line. **Output changes:** none.
- app.R split from 799 to 206 lines: each server section is its own file in pages/ (sourced inside the server, same order),
  and the interface is pages/ui.R. Code unchanged line for line. tests/run_tests.R links pages/ into its copy of the app. **Output changes:** none.

**Changed (2026-10-08)**
- Errors under their field in the Workbench dialogs; correction buttons say why they are greyed; a Columns picker on every wide table. **Output changes:** none.

**Added (2026-10-08)**
- Group the logger list by serial number, deployment, download or raw file (Archive (by instrument) and the Workbench tree); moves found in the records in Needs you;
  Rename and Duplicate in the projects menu. **Output changes:** none.

**Changed (2026-10-08)**
- Only the raw folder is needed: with no project folder the app uses ~/Desktop/Ovid_Projects/ERT/Untitled; no metadata is needed
  (loggers go by serial). Test: `tests/test_no_metadata.R`. **Output changes:** none.

**Added (2026-10-08)**
- Reference page from the guide (core reference.R). **Output changes:** none.

**Added (core workbench 0.9.0, 2026-10-08)**
- Workbench: every set-up table is a spreadsheet with a formula bar (edit in place, ranges with totals, copy and paste, sort, Find,
  Undo, Redo, Apply). **Output changes:** none.

**Added (GPR viewer, 2026-10-08)**
- GPR page (`R/gpr.R`): view MALA ground-penetrating radar lines. Search folders are set on the page (default: the raw archive folders).
  A line is its `.rad` header, the `.rd3` / `.rd7` traces and the `.cor` GPS file, which are put together wherever they sit: by name,
  then by the size the header implies (traces = size / (samples x bytes), up to 10 more than LAST TRACE, as MALA files are), then
  the same folder. A line that cannot be matched says why (no data file, an unfinished `.partial` copy, a size that does not fit,
  several candidates) and is not guessed.
- Radargram (distance or trace across, two-way time or depth down) with dewow, linear or automatic gain and a colour limit; the GPS
  track on the satellite or street map with the picked line on top. Long lines are shown with neighbouring traces averaged.
- GPS fixes with a dropped digit in a coordinate (latitude 1.1 for 61.1) are taken out; a line whose fixes never move is drawn by trace.
- Viewing only: GPR lines are not surveys, so they are not in the catalogue, QC or exports, and the raw files are never changed.
  Tests: `Rscript tests/test_gpr.R`.
- GPR topography, markers and recovered copies (2026-10-08):
  - Topography: the radargram can be drawn on elevation (m a.s.l.) from the height in the `.cor` file, vertical axis in depth, with the thaw
    line following the surface. The GPS heights are smoothed first (running median, 11 fixes by default); a handheld GPS height is good to a few
    metres, much worse than the position.
  - Markers: the `.mrk` file (a header line, then trace number and two more numbers per marker) is matched to its line, drawn as numbered dotted
    lines on the radargram and as points on the map, and gives a distance axis from the spacing you enter (the first marker at 0; REFLEXW "mark
    interpol"). The two extra numbers (30 and 1 in these files) are kept but not interpreted: the manuals read do not give them.
  - Hidden `.partial` copies: the Logger Consolidator copies to `.NAME.partial`, re-hashes, then renames; the source's macOS immutable flag (uchg),
    copied after the hash check, made the rename fail (`[Errno 1] Operation not permitted`) and left a whole, verified copy. All 149 of them
    (148 `.rd3`, 1 `.cor`) match their sources byte for byte. The viewer reads them in place and says so; a file with fewer traces than its
    header says is shown as truncated (`DAT_0097`: 242 of 2119 traces, as in its source). Viewable lines: 31 -> 168 of 286.
  - `Logger_tools/recover_partials.py` verifies each `.partial` against its source and, with `--apply`, clears the flag and renames it (dry run by default).
**Output changes:** none.

- Processing from the manuals (REFLEXW 10.3 and its 2D guide, MALA GroundVision 1.4), in their order: DC, dewow (one period of the antenna
  frequency), time zero (first zero crossing), Ormsby band-pass, gain (energy decay, gain function or AGC), background removal (mean or
  moving; off by default because it erases a flat frost table). Presets for the flows of Gusmeroli et al. (2015) and Wollschlager et al.
  (2010); the page prints the steps applied and lists the references (`docs/GPR_references.md`). Velocities are the values published for
  frozen ground, thawed sand / gravel and peat / silt active layers, with their sources; the earlier unreferenced list is replaced.
  The time axis now uses the sampling interval (time window / samples), as the header defines it.
- Permafrost settings: the vertical axis is depth by default, with typical velocities to pick from (ice 0.168 m/ns, frozen mineral soil
  0.13, frozen peat 0.10, thawed wet soil 0.07, saturated peat 0.045; replace them with one measured on site). A thaw depth gives the
  thawed layer above it its own velocity, with the frozen ground below, and draws the permafrost table as a dashed line. A deepest
  depth cuts the view. Gain defaults to automatic (AGC).
**Output changes:** none.


**Fixed (core, 2026-10-08)**
- With the shared core: an error in a handler shows a notice instead of greying out the app; damaged set-up tables are shown with
  their columns restored; plain messages for a read-only project folder; cache files about ten times smaller.
  **Output changes:** none.


**Added (projects, renames, report layout)**
- Projects list in Settings (core `projects.R`): new catalogue project, open, delete outputs or the project to the Trash.

**Output changes:** none.

**Added**
- Needs assessment, second batch (medium items), in `R/inversion.R`:
  - Error model: with 40 or more reciprocal pairs the error is fitted against the transfer resistance in 20 equal-count bins,
    as a line or a power law (the better fit), as ResIPy does; otherwise 4 % relative (CPERS), or the stacking error when
    larger. Shown under Survey > Error vs current.
  - Inversion files in every survey export (`inversion/`): pyGIMLi / BERT unified format (`.ohm`, with the relative error),
    R2 / ResIPy `protocol.dat` with `electrodes.csv`, and Res2DInv general array with the electrode heights as a topography
    list; every flagged measurement left out, and `manifest.json` says which and why.
  - Electrode heights from a GNSS file (Survey > Geometry): an Emlid, Leica or DJI export, or the RS app's GNSS points; the
    electrode is the last number in each point's name. Added to `elevations.csv` like any other heights.
- Not done from that batch: temperature correction of resistivity (it needs ground temperatures at depth from GT and applies
  to inverted models of unfrozen ground, not to apparent resistivity), and a reader for Syscal `.bin` files (export them as
  text with Prosys, which is read).
- Reporting (Herring et al. 2023, Table 1; CPERS): each survey keeps the electrode contact, inversion software, inversion
  parameters and misfit (Survey > Details > Processing and reporting, `surveys.csv`), and a checklist there shows which of the
  items a report should state the catalogue has.
- QC rule `negative_ip` (QC page: Flag negative chargeability): chargeability or phase below zero, flag-only; in no profile
  by default. A check of the IP decay curve is not added yet: the AGI IP windows are kept (`ip_1`, `ip_2` ...) but not yet
  mapped to their gates, and there are no IP surveys in the sample archive to check it on.
- Paste and Import in every set-up table: rows copied from Excel, or a CSV or Excel file with its columns matched to the
  table's by heading, added to the table or used instead of it.
- Workbench interface (preview), `workbench/` on core `workbench.R`: an additional, more detailed view of the same project with
  every process of the Standard interface, in ERT's kanagawa colours.
  - Every Standard page runs inside the Workbench on the Standard server (`server(embedded = TRUE)`): archive, map, survey, QC,
    set-up tables, reference and settings. They are listed under Pages and open as tabs.
  - Data: the tree lists every survey with measurements by year. A survey is a spreadsheet with a row per measurement and a
    column per value (electrodes A, B, M and N, apparent resistivity, V/I, current, voltage, error, contact resistance, position,
    time and flags), its pseudosection drawn above it as points coloured by the value chosen (on the Survey page's colours).
    A flag shows on the value its rule tested (an electrode flag on the electrode, a manual flag on the whole measurement).
    The flags are those the set-up as saved gives, compared with the last rebuild: a saved change shows before the rebuild
    (saved) and a flag the set-up no longer gives shows as coming back. The inspector shows the measurement's file, quadrupole,
    array and geometric factor, its position, and each flag with its rule, row of qc_profiles.csv and limit.
  - Selecting works as in the other Workbenches: cells, measurements (a number), columns (a heading), drag, shift and cmd/ctrl,
    keys; a click on the pseudosection selects the nearest measurement and a shift-drag every one in a box.
  - Corrections, through the set-up tables: **Flag** (`manual_flags.csv`: the measurements as runs, 5-20,31; R or Delete),
    **Unflag** (takes them out of the survey's manual flags, and turns back on the electrodes turned off for this survey that
    they use), **Electrodes off** (`electrode_status.csv`, for the survey or for its transect over a period, starting from the
    electrodes in the selected cells), and links to the QC page, the survey's manual flags and its details.
  - Import data holds the folders with a scan and the set-up check; Rebuild is the Standard rebuild.
- Set-up tables page: every table in config/ (surveys, QC profiles, manual flags, electrodes turned off, transects, sites,
  projects, elevations, file rules, time zones) with the editor shared by all the apps (core `editor.R`). Manual flags, file
  rules, sites, projects and time zones had no editor in the app before.
- Choosing the interface: **Workbench** in the Standard title bar (it opens the survey shown on the Survey page), `?ui=workbench`
  / `?ui=standard` in the address, else `OVID_UI`, else the `ui` setting. Standard is the default.

**Changed**
- Rebuild asks first when the set-up check finds something that would be ignored or misapplied (Review, Rebuild anyway, Cancel);
  a rebuild anyway is recorded in its log. Tables are checked as they are edited (core rules).
- Fixed: an emptied qc_profiles.csv stopped the rebuild (the built-in profiles are used, and said so); a catalogue zip named
  just ".zip" could remove every imported catalogue. Guardrails: see core.
- Rebuild happens in the background (core `runner.R`): the app stays usable, a box at the bottom right shows the step, the
  survey file or survey being worked on, and Cancel.
- Every run leaves a log in `output/logs/`, and the lifebuoy in the top bar saves a troubleshooting zip (core). Tests now also read real sample files and click through every page in a browser.
- Each cached step is keyed on the code it runs (core `code_fingerprint()`, `STEP_HASH`), not on every file: an edit elsewhere no longer redoes it. The first run after this redoes everything once.
- Survey duration uses core `fmt_span()`: under 2 min in seconds, then minutes to 0.1, then hours and days.
- A rebuild redoes only what changed. A survey's quality checks are redone when its measurements, its details (type, site,
  transect, date) or the rows of `qc_profiles.csv`, `manual_flags.csv` and `electrode_status.csv` that can apply to it change;
  the others are read back from `<project>/cache/qc`. A pseudosection preview is drawn again only when its measurements, flags
  or title change (`cache/previews`); before, every preview was drawn on every rebuild. On the demo archive (31 surveys) a
  rebuild with nothing changed takes 0.8 s instead of 6.5 s, and a manual flag, an electrode turned off or a site rule redoes
  one survey (about 1.2 s).
- `run_manifest.csv` counts `surveys_checked`, `surveys_reused` and `previews_reused`, and the message after a rebuild says what
  was redone, for example "Redone: 1 of 31 surveys; the rest was unchanged and reused."
- The Standard pages are built by `std_pages()` (with `std_sources()` for the folders), and both interfaces build their editors
  from one list (`SETUP_TABLES`); the Standard interface looks and works as before.

**Fixed**
- With no survey files yet, the app stopped at start-up instead of opening with an empty catalogue (found by the click-through tests).
- A rebuild applies the `site:` and `transect:` rows of `qc_profiles.csv` and the transect-wide rows of `electrode_status.csv`
  with the site, transect and date entered for each survey, as the QC page does. Before, a rebuild did not see the entered
  values: those rows applied only on the QC page, and `months:` rows went by the instrument's start time even when a date had
  been entered.
- After the project folder was changed on Settings, *back to my catalogue* (from an imported catalogue) went to the folder the
  app had started with.

**Output changes**
- Flags change only in a project with `site:` or `transect:` rows, transect-wide electrode rows, or `months:` rows for a survey
  whose entered date is in another month than its start time: a rebuild now flags what the QC page flags. None on the demo
  archive. A rebuild that reuses the caches writes the same catalogue, flags and previews as one from scratch.


## 0.4.0 (2026-10-06), needs core 1.14.0

**Added**
- Every row of `qc_profiles.csv` has a `rule_id`; each survey's `flags.csv` names the row behind each flag and ends with
  `rule_id`, `app` and `run_id` (ERT has no WMO codes).

**Output changes**
- Three columns at the end of each survey's `flags.csv`. Flags are unchanged.

## 0.3.0 (2026-10-06), needs core 1.13.0

**Added**
- QC rules `moving_median` (per depth level, 5 points, 7 % of log10 apparent resistivity; Herring et al. 2023) and `bad_electrode`
  (more than 25 % of an electrode's measurements flagged; CPERS), both flag-only and in the defaults of new projects only.
- Electrodes turned off (`electrode_status.csv`, by survey or by transect over a period), with a control on the QC page; their
  measurements are flagged and `electrodes.csv` marks them off.
- `applies_to` can be `site:`, `transect:` or `months:`; the most specific row of a rule wins.

**Output changes**
- None for an existing project until the new rules or electrode rows are added (checked on the archive). With both rules on in
  the frozen-ground profile, the median survey keeps 90 % of its measurements instead of 99.5 %.

## 0.2.0 (2026-10-04)
- Catalogue, metadata, QC profiles and viewing for SuperSting and IRIS surveys; stays a viewer (no inversion).

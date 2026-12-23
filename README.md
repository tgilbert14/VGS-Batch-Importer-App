## ***VGS-Batch-Importer***

This R Shiny application was built as an ETL pipeline to ingest batch historical excel datasheets into a SQLite database. [Generic Data Sheets](www/Generic%20Sheets%20for%20Data%20Import/NestedFreq_GC_LineIntercept_HistoricalDataEntry_2025.xlsm) were build with QA validations built in. This example allows for site, point ground cover, line intercept, and nested frequency data for multiple transects to be ingested for multiple sheets at a time.

This app is specifically set to connect to a local [VGS](https://vgs.arizona.edu/) database. It can be adapted to be used for a variety of different digital data sheets that contain historical data in different formats. Basic structure works like so; reads data, parses data based on keys set in script (e.g., "SiteID" to find site name) and selected inputs from UI, organizes data, connects to local SQL database, creates and executes SQL insert statements to create site, site metadata, locations, protocols for event data (includes event groups and events in each eventgroup), then inserts sample data into each event. Various QA/QC checks are built in to prevent corrupt data from being inserted. Code can be seen at <https://github.com/tgilbert14/VGS-Batch-Importer-App>

------------------------------------------------------------------------

## ***⚠️ BIG CHANGE — 2026-08-07 hardening (read this if an import misbehaves)***

The import engine's sync bookkeeping changed fundamentally. If an import suddenly behaves differently than you remember, this is why — and here is the escape hatch:

-   **What changed**: imports used to stamp a hardcoded `SyncKey = 33` (which put them below the sync watermark). Now every run mints a fresh key from `SyncTracking`, runs in one transaction, and takes a file backup first. Power Mode no longer writes anything (true dry run). The post-import site merge is scoped to the run's own sites and tombstones its deletes.
-   **When does an import upload?** Not by itself. Imported records are local (`SyncState` 1), and VGS 5 only sends field records with `SyncState` 0 or 4. In VGS 5, move each site from the Local folder to its portal folder and then sync. A visit that was merged into a site that is on the portal already stays local too, and there is no move that sends it. The import names those sites at the end.
-   **If something looks wrong**: the pre-import database backup is at `C:/ProgramData/VGSData/backups/VGS50_preimport_<timestamp>.db` — put it back with VGSLite 3.1 or later: **Go back to a backup** lists it, with VGS 5 closed. That undoes the import and keeps the change counter right. Copying the file over `VGS50.db` yourself is safe only if VGS 5 has not synced since the import: it also lowers the counter, and VGS 5 then may not send what you enter next.
-   **To run the OLD app behavior**: `git checkout pre-hardening` (a tag preserving the pre-hardening code, including its bugs). The hardening landed in commit `7b2538b`; `git revert` individual pieces from there if a targeted fix is needed.
-   **Old imports with SyncKey 33**: they need the same move to a portal folder. The former repair in [Functions/locatorSyncState_update.R](Functions/locatorSyncState_update.R) could not make them upload. It is now a report that lists what is still local and changes nothing.

------------------------------------------------------------------------

## ***Data Safety (2026 hardening)***

Every import now runs through a safety seam ([Functions/db_safety.R](Functions/db_safety.R)):

-   **VGS 5 must be closed**: an import does not start while VGS 5 is open.
-   **Backup first**: a timestamped, checked copy of `VGS50.db` (made with SQLite's own backup) is written to `ProgramData/VGSData/backups` before any write. The newest 10 are kept. Dry runs keep 2 of their own (`VGS50_dryrun_*`), so they never push out a real one.
-   **One transaction per import**: any error rolls the database back to exactly its pre-import state — no more partial site/protocol trees, and no more "re-run in a clean database" recovery workflow.
-   **Correct sync stamping**: every imported row is stamped with a fresh `SyncKey` one above the highest `LastTransaction` and `CurrentSyncKey` in `SyncTracking`.
-   **Careful site merge**: site names are not unique in VGS. A new site is merged into an older one only if exactly one older site has the same name in the same pasture, allotment, district and forest folder. Otherwise it stays separate and is listed on screen and in the log (`SITE NOT MERGED`). Two older sites are never merged. A visit that is in VGS twice after the import (same site, date and protocol) is listed too. All different notes are kept, joined with ` | `.
-   **Double plants**: the same plant twice in one quadrat (for example when two old codes in SpeciesReplace become one new code) is reported in Power Mode and stops a real import.
-   **Tombstoned deletes**: site merges now write `TombStone` rows so deletions propagate to the server, and every post-import update is scoped to the rows this import created.
-   **Power Mode = true dry run**: the full import + validation executes, then the whole transaction is rolled back. Nothing is committed; the log and QA/QC workbook capture every error.
-   **Survey import is gated off** until its answer (`InquiryDatum`) writer exists — it used to insert empty scaffolds.

Tests (throwaway databases with invented data — never the real database):

    Rscript tests/test-db-safety.R
    Rscript tests/test-after-import.R
    Rscript tests/test-checks.R
    Rscript tests/test-app-import.R

To run the app on a copy of the database, set the environment variable `VGS_DB_PATH` to that file before you start it.

The UI also got a field-archaeology refresh (topo-lined hero, notebook sidebar, terminal-style import log, and a safety-net footer) — fully offline-safe: sweetalert2 is vendored in `www/vendor/` instead of loading from a CDN, which used to silently break every mode toggle on offline/CDN-blocked field laptops. The shrimp button remains, and now wiggles.

------------------------------------------------------------------------

## ***Applications Details***

![*Main UI View*](assets/mainUI.jpg)

The app interface has options to select protocols available for ingest. It has various options depending on the import:

-   **Power Mode**: *This check box bypasses errors by generating and opening a excel workbook to review. The errors are then fixed and eventually the import happens with this setting turned off.*

-   **Species Replace**: *This check box enables a [SpeciesReplace.xlsx](www/SpeciesReplace.xlsx) file that can be used to mass update species codes for every file instead of going into each individual file and changing it individually. This is exceptionally helpful when a USDA code has had an update or a client uses the wrong code consistency.*

-   **Select Protocol for Import**: *Sampling protocols (quanitative data collection through VGS) are hard-coded for the selection drop down list. Surveys (qualative data collection through VGS) were designed later and query the local VGS database on your local machine to offer drop down selections for what surveys are available on the device to import data to.*

-   **Batch Import Data**: *This prompts a pop up window to select the batch import files to import (multiple .xlsx files can be imported at once).*

-   **Species Count**: *This button queries that VGS database and counts the species at each site to provide an overview of the data that was collected.*

-   **Species Check**: *This button brings a pop up that lets the client select a list of states that the sites are located. It then compares the plant codes in the database to USDA plant lists by each state (www/sp_lists_USDA) to check for inconsistencies and data entry errors. The plant lists are not in this repository. The app says so if a list is missing, or if it holds the plants of another state.*

-   **Look Up Site Names**: *This opens the USFS pasture list, so that you can look up the USFS name of a site (numeric based off of Region-Forest-Ranger District-Allotment-Pasture-SiteID). It does not change any name. That part was never finished.*

-   **Survey Log Input?**: *This new feature offers survey (qualitative data) import with pre-built surveys. This section is still under development.*

-   **🦐**: *This is a help button that provides general workflow for batch importing data with this app.*

------------------------------------------------------------------------

## App Screenshots

##### *Power Mode* ⏬

![](assets/powerMode.jpg)
------------------------------------------------------------------------
##### *Species Replace* ⏬

![](assets/speciesReplace.jpg)
------------------------------------------------------------------------
##### *Species Count* ⏬

![](assets/speciesCount.jpg)
------------------------------------------------------------------------
##### *Species Check* ⏬

![](assets/speciesCheck.jpg)
------------------------------------------------------------------------
*This app also generates a log text file stored in the 'www/' folder to track code flow and debug import issues.* ⏬

![*www/r_output.txt log*](assets/logExample.jpg)

------------------------------------------------------------------------

*Contact me \@ [tsgilbert\@arizona.edu](mailto:tsgilbert@arizona.edu) for questions, feedback, suggestions, or if you want to collaborate!*

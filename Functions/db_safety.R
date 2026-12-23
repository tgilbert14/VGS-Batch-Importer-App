# ==========================================================================
# db_safety.R — the data-safety seam for every batch import.
# Modeled on the sibling VGSLite revamp (R/db_helpers.R + R/db_ops.R).
#
# Guarantees:
#   0. Nothing is written while VGS 5 is open.
#   1. A timestamped backup of VGS50.db exists before any write.
#   2. The whole import runs in ONE transaction — any stop()/error rolls the
#      database back to exactly its pre-import state (no partial trees).
#   3. Every imported row is stamped with a FRESH SyncKey: the desktop only
#      uploads rows with SyncKey >= its server watermark, so a hardcoded key
#      (the old `SyncKey = 33`) silently strands imports below the watermark
#      forever. We read SyncTracking (the highest of LastTransaction and
#      CurrentSyncKey), stamp Key+1 on the batch, and advance the counter on
#      commit — exactly what the desktop's own SaveChanges does (Common
#      VGSDBContext/VGSContext.cs).
#
# The key alone does not upload anything: imports are SyncState 1 (local) and
# the portal only gets SyncState 0 or 4. A site and its data upload after the
# site is moved in VGS 5 from the Local folder to a portal folder.
# ==========================================================================

## Is VGS 5 (VGS.exe) running on this computer?
vgs_is_running <- function() {
  if (.Platform$OS.type != "windows") return(FALSE)
  tasklist <- file.path(Sys.getenv("SystemRoot", "C:/Windows"), "System32", "tasklist.exe")
  out <- tryCatch(suppressWarnings(
    system2(tasklist, c("/NH", "/FO", "CSV"), stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0))
  any(grepl('^"VGS\\.exe"', out, ignore.case = TRUE))
}

vgs_stop_if_running <- function() {
  if (vgs_is_running()) {
    stop("VGS 5 is open. Close it, then try again. Nothing was changed.", call. = FALSE)
  }
}

## Timestamped copy of the database, made with SQLite's own backup (a plain
## file copy can be torn if another program writes at that moment) and checked
## before it gets its final name. Keeps the newest `keep` backups with the same
## label in ProgramData/VGSData/backups.
vgs_backup_db <- function(db_path = db_loc, keep = 10, label = "preimport") {
  if (!file.exists(db_path)) {
    stop("Database not found at ", db_path, " — open VGS 5 at least once first.")
  }
  vgs_stop_if_running()
  backup_dir <- file.path(dirname(db_path), "backups")
  if (!dir.exists(backup_dir)) dir.create(backup_dir, recursive = TRUE)
  stem <- file.path(backup_dir, paste0(
    "VGS50_", label, "_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  dest <- paste0(stem, ".db")
  n <- 1
  while (file.exists(dest)) {
    n <- n + 1
    dest <- paste0(stem, "_", n, ".db")   ## sorts after the first
  }

  partial <- paste0(dest, ".partial")
  on.exit(unlink(partial), add = TRUE)
  copied <- tryCatch({
    from <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
    to <- DBI::dbConnect(RSQLite::SQLite(), partial)
    RSQLite::sqliteCopyDatabase(from, to)
    identical(DBI::dbGetQuery(to, "PRAGMA quick_check")[[1]], "ok")
  }, error = function(e) {
    message("Backup error: ", conditionMessage(e))
    FALSE
  }, finally = {
    if (exists("from", inherits = FALSE)) DBI::dbDisconnect(from)
    if (exists("to", inherits = FALSE)) DBI::dbDisconnect(to)
  })
  if (!isTRUE(copied) || !file.rename(partial, dest)) {
    stop("Could not write a good backup to ", dest, " — import aborted, nothing was changed.")
  }

  old <- sort(list.files(backup_dir, pattern = paste0("^VGS50_", label, "_.*\\.db$"),
                         full.names = TRUE), decreasing = TRUE)
  old <- setdiff(old, dest)
  if (length(old) >= keep) unlink(old[keep:length(old)])
  message("Backup written: ", dest)
  invisible(dest)
}

## Mint the fresh SyncKey for this import run. Call once at the start of the
## import, inside the transaction. Uses the highest number of all LastTransaction
## and CurrentSyncKey rows: some databases have two LastTransaction rows, one of
## them stuck at 1, and taking the first row could give a key far too low.
vgs_begin_import <- function(con = mydb) {
  k <- DBI::dbGetQuery(con,
    "SELECT Status, Key FROM SyncTracking WHERE Status IN ('LastTransaction', 'CurrentSyncKey')")
  k <- k[!is.na(k$Key), ]
  if (!any(k$Status == "LastTransaction")) {
    stop("SyncTracking has no LastTransaction row — is this a real VGS50.db?")
  }
  vgs_import_sync_key <<- max(as.numeric(k$Key)) + 1
  message("Import SyncKey for this run: ", vgs_import_sync_key)
  invisible(vgs_import_sync_key)
}

## The SyncKey every insert/update in the current run must stamp.
import_sync_key <- function() {
  if (!exists("vgs_import_sync_key") || is.null(vgs_import_sync_key)) {
    stop("import_sync_key(): vgs_begin_import() was not called — refusing to ",
         "stamp a stale key (this is how imports get stranded below the sync watermark).")
  }
  vgs_import_sync_key
}

## Advance the watermark so the desktop's next save uses a higher key than
## ours. Call at the end of the import, inside the same transaction. Raises
## every LastTransaction row that is lower, and never lowers one.
vgs_finish_import <- function(con = mydb) {
  DBI::dbExecute(con, paste0(
    "UPDATE SyncTracking SET Key = ", import_sync_key(),
    " WHERE Status = 'LastTransaction' AND Key < ", import_sync_key()))
  invisible(TRUE)
}

## Run a whole import: refuse while VGS 5 is open, lock the database so nothing
## else can write, back it up, then run `code` with a fresh SyncKey. Any error
## (the importers validate with stop()) puts everything back as it was.
## dry_run = TRUE (Power Mode) does all of it and then rolls back on purpose.
vgs_run_import <- function(code, dry_run = FALSE, con = mydb, db_path = db_loc) {
  vgs_stop_if_running()
  tryCatch(DBI::dbExecute(con, "BEGIN IMMEDIATE"), error = function(e) {
    stop("Another program is using the VGS database. Close VGS 5, then try again. ",
         "Nothing was changed. (", conditionMessage(e), ")", call. = FALSE)
  })
  finished <- FALSE
  on.exit(if (!finished) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE), add = TRUE)
  ## dry runs keep their own two backups, so that they never push out the
  ## backup made before a real import
  if (dry_run) {
    vgs_backup_db(db_path, keep = 2, label = "dryrun")
  } else {
    vgs_backup_db(db_path)
  }
  vgs_begin_import(con)
  force(code)
  vgs_finish_import(con)
  if (dry_run) {
    print("POWER MODE dry run complete — all writes rolled back, database unchanged.")
  } else {
    DBI::dbExecute(con, "COMMIT")
    finished <- TRUE
  }
  invisible(TRUE)
}

## Write a TombStone row for a delete so the deletion propagates to the
## server on the next sync (the desktop writes one for every delete).
## PKString stays NULL for GUID-keyed tables (it is nvarchar(20), used only
## by string-keyed tables like Species) — verified against the live schema.
vgs_tombstone <- function(con, table_name, pk_blob_literal) {
  DBI::dbExecute(con, paste0(
    "INSERT INTO TombStone (PK_TombStone, PK, TableName, SyncKey) VALUES (",
    GUID(), ", ", pk_blob_literal, ", '", table_name, "', ",
    import_sync_key(), ")"))
  invisible(TRUE)
}

## Escape a value for inclusion in a single-quoted SQL literal.
sql_escape <- function(x) gsub("'", "''", as.character(x))

## Parse a spreadsheet date cell robustly: Excel serial numbers AND common
## text formats. The old as.Date(as.numeric(x)) produced the literal string
## 'NA 00:00:00' whenever the cell was text-formatted — which then landed in
## Protocol.Date and broke every downstream event lookup silently.
parse_import_date <- function(x) {
  x <- trimws(as.character(x))
  d <- suppressWarnings(as.Date(as.numeric(x), origin = "1899-12-30"))
  if (is.na(d)) {
    for (fmt in c("%m/%d/%Y", "%Y-%m-%d", "%m-%d-%Y", "%d/%m/%Y", "%m/%d/%y")) {
      d <- suppressWarnings(as.Date(x, format = fmt))
      if (!is.na(d)) break
    }
  }
  if (is.na(d)) {
    stop("Could not parse the date cell '", x,
         "' — format the sheet's Date as a real date or m/d/yyyy text. Import rolled back.")
  }
  d
}

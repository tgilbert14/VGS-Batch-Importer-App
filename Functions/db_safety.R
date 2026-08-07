# ==========================================================================
# db_safety.R — the data-safety seam for every batch import.
# Modeled on the sibling VGSLite revamp (R/db_helpers.R + R/db_ops.R).
#
# Guarantees:
#   1. A timestamped file backup of VGS50.db exists before any write.
#   2. The whole import runs in ONE transaction — any stop()/error rolls the
#      database back to exactly its pre-import state (no partial trees).
#   3. Every imported row is stamped with a FRESH SyncKey: the desktop only
#      uploads rows with SyncKey >= its server watermark, so a hardcoded key
#      (the old `SyncKey = 33`) silently strands imports below the watermark
#      forever. We read SyncTracking(Status='LastTransaction'), stamp Key+1 on
#      the batch, and advance the counter on commit — exactly what the
#      desktop's own SaveChanges does (Common VGSDBContext/VGSContext.cs).
# ==========================================================================

## Timestamped consistent copy of the database file (journal mode is delete,
## so a plain file copy of a quiescent DB is consistent). Keeps the newest
## `keep` backups in ProgramData/VGSData/backups.
vgs_backup_db <- function(db_path = db_loc, keep = 10) {
  if (!file.exists(db_path)) {
    stop("Database not found at ", db_path, " — open VGS 5 at least once first.")
  }
  backup_dir <- file.path(dirname(db_path), "backups")
  if (!dir.exists(backup_dir)) dir.create(backup_dir, recursive = TRUE)
  dest <- file.path(backup_dir, paste0(
    "VGS50_preimport_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".db"))
  if (!file.copy(db_path, dest, overwrite = FALSE)) {
    stop("Could not write backup to ", dest, " — import aborted.")
  }
  old <- sort(list.files(backup_dir, pattern = "^VGS50_preimport_.*\\.db$",
                         full.names = TRUE), decreasing = TRUE)
  if (length(old) > keep) unlink(old[(keep + 1):length(old)])
  message("Backup written: ", dest)
  invisible(dest)
}

## Mint the fresh SyncKey for this import run (watermark + 1). Call once at
## the start of the import, inside the transaction.
vgs_begin_import <- function(con = mydb) {
  k <- DBI::dbGetQuery(con,
    "SELECT Key FROM SyncTracking WHERE Status = 'LastTransaction'")
  if (nrow(k) == 0 || is.na(k$Key[1])) {
    stop("SyncTracking has no LastTransaction row — is this a real VGS50.db?")
  }
  vgs_import_sync_key <<- as.numeric(k$Key[1]) + 1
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
## ours. Call at the end of the import, inside the same transaction.
vgs_finish_import <- function(con = mydb) {
  DBI::dbExecute(con, paste0(
    "UPDATE SyncTracking SET Key = ", import_sync_key(),
    " WHERE Status = 'LastTransaction' AND Key < ", import_sync_key()))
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

# Headless smoke test for the data-safety seam (Functions/db_safety.R).
# Runs against a throwaway fixture DB — NEVER the real VGS50.db.
#   Rscript tests/test-db-safety.R
# (any Rscript with DBI/RSQLite works, e.g. the VGSLite bundled R-Portable)

repo <- tryCatch(dirname(dirname(normalizePath(sys.frame(1)$ofile))), error = function(e) getwd())
if (!file.exists(file.path(repo, "app.R"))) repo <- getwd()
setwd(repo)

suppressMessages({ library(DBI); library(RSQLite); library(uuid) })

fails <- 0
check <- function(desc, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", "|", desc, "\n")
  if (!ok) fails <<- fails + 1
}
expect_error <- function(desc, expr) {
  ok <- tryCatch({ expr; FALSE }, error = function(e) TRUE)
  cat(if (ok) "PASS" else "FAIL", "|", desc, "\n")
  if (!ok) fails <<- fails + 1
}

## fixture: a fake VGS50.db with the tables the seam touches
db_loc <- tempfile(fileext = ".db")
mydb <- dbConnect(RSQLite::SQLite(), db_loc)
dbExecute(mydb, "CREATE TABLE SyncTracking (PK_SyncTracking TEXT, Status TEXT, Key INTEGER)")
dbExecute(mydb, "INSERT INTO SyncTracking VALUES ('st1','CurrentSyncKey',95),('st2','LastTransaction',100)")
dbExecute(mydb, "CREATE TABLE TombStone (PK_TombStone BLOB, PK BLOB, PKString TEXT, TableName TEXT, SyncKey INTEGER)")

source("Functions/VGS_functions_R.R")   # GUID()
source("Functions/db_safety.R")

## --- SyncKey minting -----------------------------------------------------
expect_error("import_sync_key() refuses to run before vgs_begin_import()",
             import_sync_key())
check("vgs_begin_import mints watermark+1 (100 -> 101)",
      vgs_begin_import(mydb) == 101)
check("import_sync_key() returns the minted key",
      import_sync_key() == 101)
check("watermark unchanged until finish",
      dbGetQuery(mydb, "SELECT Key FROM SyncTracking WHERE Status='LastTransaction'")$Key == 100)
vgs_finish_import(mydb)
check("vgs_finish_import advances LastTransaction to the minted key",
      dbGetQuery(mydb, "SELECT Key FROM SyncTracking WHERE Status='LastTransaction'")$Key == 101)

## --- TombStone -----------------------------------------------------------
vgs_tombstone(mydb, "Site", GUID())
ts <- dbGetQuery(mydb, "SELECT TableName, SyncKey, PKString FROM TombStone")
check("vgs_tombstone writes a Site tombstone at the run key",
      nrow(ts) == 1 && ts$TableName == "Site" && ts$SyncKey == 101 && is.na(ts$PKString))

## --- backup --------------------------------------------------------------
b <- vgs_backup_db(db_loc, keep = 2)
check("backup file created", file.exists(b))
check("backup lives in a backups/ dir next to the db",
      basename(dirname(b)) == "backups")

## --- transaction rollback (the whole point) ------------------------------
dbExecute(mydb, "CREATE TABLE Site (PK_Site TEXT, SiteID TEXT, SyncKey INTEGER)")
tryCatch(
  dbWithTransaction(mydb, {
    dbExecute(mydb, "INSERT INTO Site VALUES ('s1','A',101)")
    stop("simulated mid-import failure")
  }), error = function(e) NULL)
check("a failed import rolls back its inserts",
      nrow(dbGetQuery(mydb, "SELECT * FROM Site")) == 0)

## --- date parsing --------------------------------------------------------
check("Excel serial date parses", format(parse_import_date("43629"), "%Y-%m-%d") == "2019-06-13")
check("m/d/Y text date parses",   format(parse_import_date("6/15/2019"), "%Y-%m-%d") == "2019-06-15")
check("ISO text date parses",     format(parse_import_date("2019-06-15"), "%Y-%m-%d") == "2019-06-15")
expect_error("garbage date stops (never a literal 'NA')", parse_import_date("June-ish"))

## --- sql escaping --------------------------------------------------------
check("sql_escape doubles single quotes", sql_escape("O'Neil's") == "O''Neil''s")

dbDisconnect(mydb)
cat("\n", if (fails == 0) "ALL CHECKS PASS" else paste(fails, "CHECK(S) FAILED"), "\n", sep = "")
if (fails > 0) quit(status = 1, save = "no")

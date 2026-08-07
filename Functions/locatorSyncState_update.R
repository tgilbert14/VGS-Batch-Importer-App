## locatorSyncState_update — REPAIR TOOL for imports stranded by the old
## hardcoded SyncKey (33).
##
## HISTORY: this script used to bump SyncKey on EVERY locator in the database,
## which (a) mass re-uploaded pre-existing, server-known locators on the next
## sync — able to overwrite newer portal-side edits with stale local copies —
## and (b) repaired ONLY Locator, so the portal received locators whose parent
## Site rows were still stranded below the sync watermark (dangling FKs).
##
## New imports don't need this: db_safety.R stamps a fresh watermark key on
## every inserted row at import time. This tool exists only to repair OLD
## imports that are stuck at the legacy key and have therefore never synced.
##
## It is OPT-IN: nothing runs unless you set repair_stranded_imports <- TRUE
## before sourcing, and it repairs ALL imported tables, scoped strictly to
## rows still sitting at the legacy key with local SyncState.

LEGACY_STRANDED_KEY <- 33

if (exists("repair_stranded_imports") && isTRUE(repair_stranded_imports)) {

  ## fresh watermark key for the repair itself
  k <- dbGetQuery(mydb, "SELECT Key FROM SyncTracking WHERE Status='LastTransaction'")$Key
  repair_key <- as.numeric(k[1]) + 1

  tables <- c("Site", "Locator", "SiteClass", "SiteClassLink",
              "Protocol", "EventGroup", "Event", "Sample", "Inquiry")
  total <- 0
  for (tb in tables) {
    n <- dbExecute(mydb, paste0(
      "UPDATE ", tb, " SET SyncKey = ", repair_key,
      " WHERE SyncKey = ", LEGACY_STRANDED_KEY, " AND SyncState = 1"))
    if (n > 0) print(paste0("Re-stamped ", n, " stranded ", tb, " row(s)"))
    total <- total + n
  }

  ## advance the watermark so the desktop's next save stays above the repair
  dbExecute(mydb, paste0(
    "UPDATE SyncTracking SET Key = ", repair_key,
    " WHERE Status = 'LastTransaction' AND Key < ", repair_key))

  print(paste0("Repair complete: ", total,
               " row(s) re-stamped to SyncKey ", repair_key,
               " — they will upload on the next sync."))
} else {
  print(paste0(
    "locatorSyncState_update: nothing to do. New imports are stamped correctly ",
    "at insert time. To repair OLD imports stranded at SyncKey ",
    LEGACY_STRANDED_KEY, ", set  repair_stranded_imports <- TRUE  and re-source."))
}

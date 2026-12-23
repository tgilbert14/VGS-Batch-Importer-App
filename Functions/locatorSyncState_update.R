## locatorSyncState_update — REPORT: which data is still local?
## Reads only. Changes nothing.
##
## HISTORY: this used to be a repair tool for old imports with the hardcoded
## SyncKey 33. It gave them a new SyncKey and said "they will upload on the next
## sync". That was wrong. Imported records are local (SyncState 1), and VGS 5
## sends field records only with SyncState 0 or 4, whatever their SyncKey. So a
## new SyncKey alone does nothing, and the repair was removed.
##
## What does upload them: move the site in VGS 5 from the Local folder to a
## portal folder. VGS then gives the records their state and number itself.
##
## Run it from the app folder, with or without RStudio:
##   Rscript Functions/locatorSyncState_update.R

library(DBI)

local({
  if (exists("mydb") && dbIsValid(mydb)) {
    con <- mydb
  } else {
    db_path <- Sys.getenv("VGS_DB_PATH", "C:/ProgramData/VGSData/VGS50.db")
    if (!file.exists(db_path)) stop("VGS database not found at ", db_path)
    con <- dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
    on.exit(dbDisconnect(con))
  }

  print("Records by table: local = not sent to the portal, portal = exchanged with it")
  tables <- c("SiteClass", "SiteClassLink", "Site", "Locator", "Protocol",
              "EventGroup", "Event", "Sample")
  counts <- do.call(rbind, lapply(tables, function(tb) {
    dbGetQuery(con, paste0("SELECT '", tb, "' AS TableName,
      COALESCE(SUM(SyncState = 1), 0) AS Local,
      COALESCE(SUM(SyncState IN (0, 4)), 0) AS Portal FROM ", tb))
  }))
  print(counts)

  local_sites <- dbGetQuery(con, "SELECT SiteID, COUNT(DISTINCT PK_Event) AS Events FROM Site
    LEFT JOIN Event ON FK_Site = PK_Site WHERE Site.SyncState = 1 GROUP BY PK_Site ORDER BY SiteID")
  print(paste0(nrow(local_sites), " local site(s)"))
  if (nrow(local_sites) > 0) {
    print(local_sites, row.names = FALSE)
    print("These sites and their data are NOT on the portal. To send them: in VGS 5 move each site from the Local folder to its portal folder and then sync.")
  }

  ## local visits at a site that is on the portal already (an import that was
  ## merged into it): moving the site is no answer here
  mixed <- dbGetQuery(con, "SELECT SiteID, substr(Protocol.Date, 1, 10) AS Date, COUNT(DISTINCT PK_Event) AS Events
    FROM Event INNER JOIN Site ON PK_Site = FK_Site
    INNER JOIN EventGroup ON PK_EventGroup = FK_EventGroup
    INNER JOIN Protocol ON PK_Protocol = FK_Protocol
    WHERE Site.SyncState IN (0, 4) AND Event.SyncState = 1
    GROUP BY PK_Site, PK_Protocol ORDER BY SiteID, Date")
  if (nrow(mixed) > 0) {
    print("Local visits at sites that are on the portal:")
    print(mixed, row.names = FALSE)
    print("These visits are NOT sent although their site is on the portal. Check in VGS 5 after a sync whether they arrived and ask VGS support if they did not.")
  }
})

# Shared by the tests: an invented VGS database in a temporary file.
# NEVER the real VGS50.db. Not a test itself.

repo <- Sys.getenv("IMPORTER_REPO", "")   # to test another copy of the app
if (repo == "") {
  this_file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  repo <- if (length(this_file) == 1) dirname(dirname(normalizePath(this_file))) else getwd()
}
if (!file.exists(file.path(repo, "app.R"))) stop("Run this from the project folder: Rscript tests/<file>.R")

suppressMessages({ library(DBI); library(RSQLite); library(uuid) })

fails <- 0
check <- function(desc, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", "|", desc, "\n")
  if (!ok) fails <<- fails + 1
}
error_text <- function(expr) tryCatch({ expr; "" }, error = conditionMessage)
finish <- function() {
  cat("\n", if (fails == 0) "ALL CHECKS PASS" else paste(fails, "CHECK(S) FAILED"), "\n", sep = "")
  if (fails > 0) quit(status = 1, save = "no")
}
quietly <- function(expr) invisible(utils::capture.output(suppressWarnings(suppressMessages(expr))))

LOCAL <- "X'11111111111111111111111111111111'"
key <- function() paste0("X'", toupper(gsub("-", "", uuid::UUIDgenerate())), "'")

new_database <- function(path = tempfile(fileext = ".db")) {
  con <- dbConnect(RSQLite::SQLite(), path)
  invisible(dbExecute(con, "PRAGMA synchronous = OFF"))   # quick: it is thrown away
  k <- "uniqueidentifier"
  sync <- "SyncKey INTEGER NOT NULL, SyncState INT NOT NULL"
  for (q in c(
    "CREATE TABLE SyncTracking (PK_SyncTracking TEXT, Status TEXT, Key INTEGER)",
    paste("CREATE TABLE TombStone (PK_TombStone", k, "NOT NULL, PK", k, ", PKString nvarchar(20), TableName TEXT NOT NULL, SyncKey INTEGER NOT NULL)"),
    paste("CREATE TABLE SiteClass (PK_SiteClass", k, "PRIMARY KEY NOT NULL, FK_Species_SiteClass TEXT, CK_ParentClass", k, ", ClassID TEXT, ClassName TEXT, Description TEXT,", sync, ")"),
    paste("CREATE TABLE Site (PK_Site", k, "PRIMARY KEY NOT NULL, FK_Species_Site TEXT NOT NULL DEFAULT 'SITE_KEY', FK_Species_SiteStatus TEXT NOT NULL DEFAULT 'SST_ACTIVE',
      FK_Species_ElevUnits TEXT NOT NULL DEFAULT 'UNIT_FEET', SiteID nvarchar(100), Notes TEXT, Slope INT, Aspect INT, Elevation INT, DateEstablished datetime,", sync, ")"),
    paste("CREATE TABLE SiteClassLink (PK_SiteClassLink", k, "PRIMARY KEY NOT NULL, FK_Site", k, "NOT NULL, FK_SiteClass", k, "NOT NULL,", sync, ")"),
    paste("CREATE TABLE Locator (PK_Locator", k, "PRIMARY KEY NOT NULL, FK_Species_Locator TEXT NOT NULL DEFAULT 'LOC_MARKER', FK_Site", k, "NOT NULL, LocatorID TEXT, Description TEXT,
      Date datetime, IsPrimary bit NOT NULL, DDLat float, DDLong float, LocatorElevation INT,", sync, ")"),
    paste("CREATE TABLE PhotoDoc (PK_PhotoDoc", k, "PRIMARY KEY NOT NULL, FK_Site", k, ", FK_Locator", k, ",", sync, ")"),
    paste("CREATE TABLE ContactLink (PK_ContactLink", k, "PRIMARY KEY NOT NULL, FK_Site", k, ", FK_Protocol", k, ",", sync, ")"),
    paste("CREATE TABLE Protocol (PK_Protocol", k, "PRIMARY KEY NOT NULL, FK_Type_Protocol", k, ", Bailiwick TEXT, ProtocolName TEXT, Date datetime NOT NULL, DateEnd datetime, Notes TEXT,", sync, ")"),
    paste("CREATE TABLE EventGroup (PK_EventGroup", k, "PRIMARY KEY NOT NULL, FK_Type_EventGroup", k, ", FK_Protocol", k, "NOT NULL, Attributes TEXT, GroupName TEXT, DisplayOrder INT, DefaultFormID", k, ",", sync, ")"),
    paste("CREATE TABLE Event (PK_Event", k, "PRIMARY KEY NOT NULL, FK_Type_Event", k, ", FK_Site", k, ", FK_SiteClass", k, ", FK_EventGroup", k, "NOT NULL, EventName TEXT, Attributes TEXT,
      PageNumber INT, EntryOrder INT, DefaultEventID", k, ",", sync, ")"),
    paste("CREATE TABLE Sample (PK_Sample", k, "PRIMARY KEY NOT NULL, FK_Event", k, "NOT NULL, FK_Species TEXT, Transect INT NOT NULL, SampleNumber INT NOT NULL, Element TEXT, SubElement TEXT,
      FieldSymbol TEXT, SpeciesQualifier TEXT, FieldQualifier TEXT, cParameter TEXT, cParameter2 TEXT, cParameter3 TEXT, nValue float, nValue2 float, nValue3 float,
      cValue TEXT, cValue2 TEXT, cValue3 TEXT,", sync, ")"),
    "CREATE TABLE Species (PK_Species TEXT PRIMARY KEY, SpeciesName TEXT, CommonName TEXT, NewSynonym TEXT, List TEXT)",
    paste("CREATE TABLE TypeList (PK_Type", k, "PRIMARY KEY NOT NULL, List TEXT, ListItem TEXT, Attributes TEXT)"),
    "CREATE VIEW AncestryCombinedPath AS SELECT PK_Site, '' AS Ancestry FROM Site",
    ## two LastTransaction rows, one stuck at 1, as in some real databases
    "INSERT INTO SyncTracking VALUES ('a','LastTransaction',1),('b','LastTransaction',100),('c','CurrentSyncKey',95)",
    paste0("INSERT INTO SiteClass VALUES (", LOCAL, ",NULL,NULL,NULL,'Local',NULL,0,2)"),
    "INSERT INTO Species VALUES ('AGCR','Agropyron cristatum','crested wheatgrass',NULL,'NRCS'),('POPR','Poa pratensis','Kentucky bluegrass',NULL,'NRCS'),
      ('FEID','Festuca idahoensis','Idaho fescue',NULL,'NRCS'),('G_LITT','Litter','Litter',NULL,'GC'),('G_ROCK3','Rock','Rock',NULL,'GC')"
  )) dbExecute(con, q)
  con
}

## path = c("Forest", "District", "Allotment", "Pasture") below the Local folder
add_folders <- function(con, path, parent = LOCAL, sync_state = 1) {
  for (name in path) {
    pk <- key()
    dbExecute(con, paste0("INSERT INTO SiteClass VALUES (", pk, ",NULL,", parent, ",NULL,?,NULL,50,", sync_state, ")"), params = list(name))
    parent <- pk
  }
  parent
}
add_site <- function(con, name, folder = NULL, notes = NA, sync_key = 50, sync_state = 0, slope = NA) {
  pk <- key()
  dbExecute(con, paste0("INSERT INTO Site (PK_Site, SiteID, Notes, Slope, SyncKey, SyncState) VALUES (", pk, ",?,?,?,?,?)"),
            params = list(name, notes, slope, sync_key, sync_state))
  if (!is.null(folder)) {
    dbExecute(con, paste0("INSERT INTO SiteClassLink VALUES (", key(), ",", pk, ",", folder, ",", sync_key, ",", sync_state, ")"))
  }
  pk
}
## one visit with one form group; events = names of its forms
add_visit <- function(con, site, events, date = "2015-07-01 00:00:00", sync_key = 50, sync_state = 0,
                      group = "", event = "", notes = NA, protocol = "Test protocol") {
  p <- key(); g <- key()
  dbExecute(con, paste0("INSERT INTO Protocol VALUES (", p, ",NULL,NULL,?,?,NULL,?,?,?)"),
            params = list(protocol, date, notes, sync_key, sync_state))
  dbExecute(con, paste0("INSERT INTO EventGroup VALUES (", g, ",NULL,", p, ",?,'Group',1,NULL,?,?)"),
            params = list(group, sync_key, sync_state))
  e <- vapply(events, function(name) {
    pk <- key()
    dbExecute(con, paste0("INSERT INTO Event VALUES (", pk, ",NULL,", site, ",NULL,", g, ",?,?,1,1,NULL,?,?)"),
              params = list(name, event, sync_key, sync_state))
    pk
  }, "")
  list(protocol = p, group = g, events = e)
}
add_samples <- function(con, event, transects, samples = 1, elements = 1, species = "POPR", sync_key = 50, sync_state = 0) {
  rows <- expand.grid(e = elements, s = samples, t = transects)
  for (i in seq_len(nrow(rows))) {
    dbExecute(con, paste0("INSERT INTO Sample (PK_Sample, FK_Event, FK_Species, Transect, SampleNumber, Element, nValue, SyncKey, SyncState)
      VALUES (", key(), ",", event, ",?,?,?,?,1,?,?)"), params = list(species, rows$t[i], rows$s[i], rows$e[i], sync_key, sync_state))
  }
}
ask <- function(con, ...) dbGetQuery(con, paste0(...))[[1]]

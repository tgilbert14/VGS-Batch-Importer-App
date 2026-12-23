# The two steps after an import: merging sites (Functions/notes_update.R) and
# form settings (Functions/attribute_update.R). Invented data in a temporary database.
#   Rscript tests/test-after-import.R

local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  source(file.path(if (length(f) == 1) dirname(f) else "tests", "helper-fixture.R"), local = globalenv())
})
suppressMessages({ library(dplyr) })
source(file.path(repo, "Functions/VGS_functions_R.R"))
source(file.path(repo, "Functions/db_safety.R"))

RUN <- 101   # the number this import gets
mydb <- NULL
start <- function() {
  if (!is.null(mydb)) dbDisconnect(mydb)
  mydb <<- new_database()
  quietly(vgs_begin_import(mydb))
  vgs_import_sync_key <<- RUN
  sites_left_separate <<- character(0)
}
merge_now <- function() quietly(source(file.path(repo, "Functions/notes_update.R"), local = new.env()))
new_site <- function(name, folder, ...) add_site(mydb, name, folder, sync_key = RUN, sync_state = 1, ...)
site_count <- function() ask(mydb, "SELECT COUNT(*) FROM Site")
here <- c("Big National Forest", "West Ranger District", "Elk Allotment", "North Pasture")

## --- merging -------------------------------------------------------------
start()
north <- add_folders(mydb, here)
old <- add_site(mydb, "T1", north, notes = "Gate locked")
new <- new_site("T1 (2018-07)", north, notes = "Bull in pasture", slope = 12)
visit <- add_visit(mydb, new, "Point Ground Cover", sync_key = RUN, sync_state = 1)
dbExecute(mydb, paste0("INSERT INTO PhotoDoc VALUES (", key(), ",", new, ",NULL,", RUN, ",1)")) -> n
dbExecute(mydb, paste0("INSERT INTO ContactLink VALUES (", key(), ",", new, ",NULL,", RUN, ",1)")) -> n
for (p in 1:2) dbExecute(mydb, paste0("INSERT INTO Locator (PK_Locator, FK_Site, IsPrimary, DDLat, DDLong, SyncKey, SyncState) VALUES (",
                                      key(), ",", new, ",1,4", p, ",-120,", RUN, ",1)")) -> n
merge_now()
check("a new site goes into the one older site with that name in the same folder", site_count() == 1)
check("the older site is the one that stays", ask(mydb, "SELECT quote(PK_Site) FROM Site") == old)
check("both notes are kept, with a separator",
      ask(mydb, "SELECT Notes FROM Site") == "Gate locked | T1 - Bull in pasture")
check("the older site gets the slope it did not have", ask(mydb, "SELECT Slope FROM Site") == 12)
for (tb in c("Event", "PhotoDoc", "ContactLink", "Locator")) {
  check(paste(tb, "moves to the site that stays"), all(ask(mydb, "SELECT quote(FK_Site) FROM ", tb) == old))
}
check("one primary point is left", ask(mydb, "SELECT SUM(IsPrimary) FROM Locator") == 1)
check("the deleted site and its folder link are on the deletion list",
      identical(sort(ask(mydb, "SELECT TableName FROM TombStone")), c("Site", "SiteClassLink")))

start()
north <- add_folders(mydb, here)
south <- add_folders(mydb, c("Big National Forest", "West Ranger District", "Deer Allotment", "South Pasture"))
add_site(mydb, "T1", north) -> x
add_site(mydb, "T1", south) -> y
new_site("T1 (2018-07)", north) -> n
merge_now()
check("an older site of the same name in another folder is left alone",
      site_count() == 2 && y %in% ask(mydb, "SELECT quote(PK_Site) FROM Site"))

start()
north <- add_folders(mydb, here)
south <- add_folders(mydb, c("Big National Forest", "West Ranger District", "Deer Allotment", "South Pasture"))
add_site(mydb, "T1", south) -> x
new_site("T1 (2018-07)", north) -> n
merge_now()
check("a new site is not merged into another allotment, and is listed",
      site_count() == 2 && length(sites_left_separate) == 1 && grepl("^T1: ", sites_left_separate))

start()
north <- add_folders(mydb, here)
for (i in 1:2) add_site(mydb, "New Site", north, notes = "x") -> x
for (m in c("2017-07", "2018-07")) new_site(paste0("New Site (", m, ")"), north) -> n
merge_now()
check("two older sites in one folder: none of them is touched, the new one stays separate and is listed",
      ask(mydb, "SELECT COUNT(*) FROM Site WHERE SyncKey = 50") == 2 && site_count() == 3 && length(sites_left_separate) == 1)

start()
north <- add_folders(mydb, here)
add_site(mydb, "T1") -> x                      # in no folder
new_site("T1 (2018-07)", north) -> n
merge_now()
check("an older site in no folder: not merged, listed", site_count() == 2 && length(sites_left_separate) == 1)

start()
unknown <- add_folders(mydb, c("Unknown Forest", "Unknown Ranger District", "Unknown Allotment", "Unknown Pasture"))
add_site(mydb, "T1", unknown) -> x
new_site("T1 (2018-07)", unknown) -> n
merge_now()
check("allotment not known: not merged, listed", site_count() == 2 && length(sites_left_separate) == 1)

start()
north <- add_folders(mydb, here)
portal <- add_folders(mydb, here, parent = add_folders(mydb, "Region 6", sync_state = 0), sync_state = 0)
old <- add_site(mydb, "T1", portal)
new_site("T1 (2018-07)", north) -> n
merge_now()
check("the same folder names in the portal tree count as the same place", site_count() == 1)

start()
north <- add_folders(mydb, here)
for (d in c("2009-07", "2014-08", "2018-07")) {
  new_site(paste0("T1 (", d, ")"), north, notes = c("2009-07" = "Gate locked", "2014-08" = "Bull in pasture", "2018-07" = "Gate locked")[[d]]) -> n
}
merge_now()
check("three visits to one new site become one site", site_count() == 1 && length(sites_left_separate) == 0)
check("no note is lost and there is no NA", ask(mydb, "SELECT Notes FROM Site") == "T1 - Gate locked | T1 - Bull in pasture")

start()
north <- add_folders(mydb, here)
for (nm in c("T1 (upper) (2018-07)", "T1 (lower) (2018-07)")) new_site(nm, north) -> n
merge_now()
check("only the date is taken off a name", identical(sort(ask(mydb, "SELECT SiteID FROM Site")), c("T1 (lower)", "T1 (upper)")))
check("a site without notes gets no NA", !any(grepl("NA", ask(mydb, "SELECT Notes FROM Site"))))

start()
north <- add_folders(mydb, here)
add_site(mydb, "T1", north, slope = 5) -> x
new_site("T1 (2018-07)", north, slope = 30) -> n
check("a different slope still stops the import", grepl("conflict with merge - Slope", error_text(merge_now())))

## --- form settings -------------------------------------------------------
start()
ServerKey <- "USFS R6-RR"
s1 <- add_site(mydb, "Old", NULL)
before <- add_visit(mydb, s1, c("Frequency (by quadrat)", "Point Ground Cover"), group = "old settings")
add_samples(mydb, before$events[1], 1:6)
s2 <- new_site("New", NULL)
now <- add_visit(mydb, s2, "Frequency (by quadrat)", group = "from the form", sync_key = RUN, sync_state = 1)
add_samples(mydb, now$events[1], 1:6, sync_key = RUN, sync_state = 1)
lines <- add_visit(mydb, s2, "Line Intercept (feet)", group = "line settings", sync_key = RUN, sync_state = 1)
add_samples(mydb, lines$events[1], 1:7, sync_key = RUN, sync_state = 1)
quietly(source(file.path(repo, "Functions/attribute_update.R"), local = new.env()))
settings <- function(v) ask(mydb, "SELECT Attributes FROM EventGroup WHERE PK_EventGroup = ", v$group)
check("settings of an older visit are not changed", settings(before) == "old settings")
check("the line intercept form of the import is not changed", settings(lines) == "line settings")
check("the frequency form of the import gets six transects", grepl("<Value>6</Value>", settings(now)))
check("and the number of this import", ask(mydb, "SELECT SyncKey FROM EventGroup WHERE PK_EventGroup = ", now$group) == RUN)
ServerKey <- NULL
check("a survey import has no ServerKey and does not stop here",
      error_text(quietly(source(file.path(repo, "Functions/attribute_update.R"), local = new.env()))) == "")

dbDisconnect(mydb)
finish()

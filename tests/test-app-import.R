# Whole imports through the app itself (app.R, without a browser): Rogue River
# sheets with invented data, the form of www/Protocols, a temporary database.
# Needs all packages of the app. Takes about a minute.
#   Rscript tests/test-app-import.R

local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  source(file.path(if (length(f) == 1) dirname(f) else "tests", "helper-fixture.R"), local = globalenv())
})

## a copy of the app, so that its log and reports do not land in the project
app <- tempfile("app"); dir.create(file.path(app, "www"), recursive = TRUE)
quietly(file.copy(file.path(repo, c("app.R", "Functions", "scripts")), app, recursive = TRUE))
db <- file.path(app, "test.db")
Sys.setenv(VGS_DB_PATH = db)

## the database: folders, one older site, and the Rogue River form
con <- new_database(db)
form <- xml2::read_xml(file.path(repo, "www/Protocols/USFS R6/USFS R6 Rogue River Standard_8_31_2023/USFS R6 Rogue River Standard_8_31_2023.vgsp"))
form <- xml2::xml_text(xml2::xml_find_first(form, "//Definitions[DefinitionType='PROTOCOL']/DefinitionXML"))
form <- sub("\\]\\]>\\s*$", "", sub("^<!\\[CDATA\\[", "", form))
quietly(dbExecute(con, paste0("INSERT INTO TypeList VALUES (", key(), ",'PROTOCOL','USFS R6 Rogue River Standard',?)"), params = list(form)))
elk <- add_folders(con, c("Big National Forest", "West Ranger District", "Elk Allotment", "North Pasture"))
deer <- add_folders(con, c("Deer Allotment", "South Pasture"), parent = ask(con, "SELECT quote(CK_ParentClass) FROM SiteClass WHERE ClassName = 'Elk Allotment'"))
old_site <- add_site(con, "T1", elk, notes = "Gate locked")
add_site(con, "T2", deer) -> x

## a sheet: site page and one page per belt (plant code, qualifier, 2 names, 20 quadrats, sum)
make_sheet <- function(name, date, belts, litter = 0, allotment = "Elk", pasture = "North", litter_percent = 0, forest = "Big", labels = 2) {
  page <- matrix(NA_character_, 14, 6)
  page[, 1] <- c("Site ID", "Date", "Elevation", "Slope", "Aspect", "Site Notes", "Event Notes", "Latitude", "Longitude", rep(NA, 5))
  page[1:6, 2] <- c(name, date, "4000", "10", "180", "Fence down in the pasture")
  page[8:9, 2] <- c("42.1", "-122.9")
  ## the folder names: labels in column 2, or in column 1 as in the 2025 sheets
  page[11:14, labels] <- c("Pasture", "Allotment", "Forest", "Ranger District")
  page[11:14, labels + 1] <- c(pasture, allotment, forest, "West")
  page[4:9, 4] <- c("Litter", "Rock", "Vegetation", "Pavement", "Moss", "Soil")
  page[4, 5:6] <- c(litter, litter_percent); page[10, 5:6] <- c(litter, litter_percent)
  pages <- list(SiteMetaData = as.data.frame(page))
  for (b in seq_along(belts)) {
    rows <- lapply(names(belts[[b]]), function(code) c(code, NA, "name", "name", replace(rep(NA, 20), belts[[b]][[code]], 1), 1))
    pages[[paste("Belt", b)]] <- as.data.frame(do.call(rbind, c(
      list(c("Enter Species Code", rep("x", 24)), c("Code", "Qualifier", "Species", "Common", 1:20, "Sum")), rows)))
  }
  path <- file.path(app, paste0(paste(name, gsub("/", "-", date), allotment), ".xlsx"))
  openxlsx::write.xlsx(pages, path, colNames = FALSE)
  path
}
openxlsx::write.xlsx(data.frame(x = 1), file.path(app, "www/pasture_data.xlsx"))
openxlsx::write.xlsx(data.frame(OldCode = c("AGROP", "AGRT"), NewCode = c("AGCR", "AGCR")), file.path(app, "www/SpeciesReplace.xlsx"))

## start the app. Pop ups and the file window are replaced by these:
setwd(app)
suppressWarnings(suppressMessages(source("app.R", local = globalenv())))
popups <- character(0)
shinyalert <- function(title = "", text = "", ...) popups <<- c(popups, paste(title, text))
Sys.sleep <- function(...) NULL
file.show <- function(...) NULL
View <- function(...) NULL
closeAllConnections <- function() NULL   # would close the test's own output
onStop <- function(...) NULL                # would remove these replacements
choose.files <- function(...) files
vgs_is_running <- function() FALSE

import <- function(these, power = FALSE, replace = FALSE) {
  files <<- these; popups <<- character(0)
  mydb <<- dbConnect(RSQLite::SQLite(), dbname = db_loc)   # a session closes it at its end
  quietly(shiny::testServer(server, {
    session$setInputs(mode = power, qaqc = replace, devMode = FALSE, Protocol = "NULL")
    session$setInputs(Protocol = "USFS R6 Rogue River Standard", ServerKey = "USFS R6-RR", Protocol_2 = "NULL")
    session$setInputs(create = 1)
    try(output$status, silent = TRUE)
  }))
  while (sink.number() > 0) sink()
}
log_text <- function() paste(readLines(file.path(app, "www/r_output.txt"), warn = FALSE), collapse = "\n")
count <- function(table) ask(con, "SELECT COUNT(*) FROM ", table)

## --- a clean import ------------------------------------------------------
import(c(make_sheet("T1", "7/1/2018", list(list(POPR = 1:3), list(FEID = 5)), litter = 160),
         make_sheet("T1", "7/1/2009", list(list(POPR = 2)))))
check("the import ends with success", any(grepl("Batch Import Complete", popups)) && !any(grepl("failed", popups)))
check("both visits are at the older site with the same name in the same folder",
      count("Protocol") == 2 && all(ask(con, "SELECT quote(FK_Site) FROM Event") == old_site))
check("its notes are kept and nothing is added twice",
      ask(con, "SELECT Notes FROM Site WHERE PK_Site = ", old_site) == "Gate locked | T1 - Fence down in the pasture")
check("elevation, slope and aspect are at the site",
      identical(unlist(dbGetQuery(con, paste0("SELECT Elevation, Slope, Aspect FROM Site WHERE PK_Site = ", old_site))), c(Elevation = 4000L, Slope = 10L, Aspect = 180L)))
check("one GPS point, primary", count("Locator") == 1 && ask(con, "SELECT IsPrimary FROM Locator") == 1)
samples <- dbGetQuery(con, "SELECT EventName, COUNT(*) AS n FROM Sample JOIN Event ON PK_Event = FK_Event GROUP BY EventName")
check("frequency and ground cover records are in", identical(samples$n, c(5L, 160L)))
check("a visit without ground cover imports, and its notes say so",
      sum(grepl("No Ground Cover data", ask(con, "SELECT Notes FROM Protocol"))) == 1)
check("everything has the number above the highest counter", all(ask(con, "SELECT SyncKey FROM Sample") == 101) &&
      all(ask(con, "SELECT Key FROM SyncTracking WHERE Status = 'LastTransaction'") == 101))

import(make_sheet("T5", "7/1/2018", list(list(POPR = 1), list(POPR = 1)), litter_percent = 100))
points <- dbGetQuery(con, "SELECT Transect, COUNT(*) AS n FROM Sample JOIN Event ON PK_Event = FK_Event JOIN Site ON PK_Site = FK_Site
  WHERE SiteID = 'T5' AND EventName = 'Point Ground Cover' GROUP BY 1 ORDER BY 1")
check("a sheet with percentages gets 80 points in every belt", identical(points$Transect, 1:2) && all(points$n == 80))

## --- no forest in the sheet ----------------------------------------------
import(c(make_sheet("T6", "7/1/2018", list(list(POPR = 1)), forest = NA), make_sheet("T7", "7/1/2018", list(list(POPR = 1)), forest = NA)))
check("two sheets without a forest share one Unknown Forest folder",
      any(grepl("Batch Import Complete", popups)) && ask(con, "SELECT COUNT(*) FROM SiteClass WHERE ClassName = 'Unknown Forest'") == 1)

## --- same name, other places --------------------------------------------
import(c(make_sheet("T2", "7/1/2018", list(list(POPR = 1:2))),
         make_sheet("T2", "7/1/2018", list(list(FEID = 1:4)), allotment = "Moose", pasture = "East")))
check("sites with one name in three allotments stay three sites", ask(con, "SELECT COUNT(*) FROM Site WHERE SiteID = 'T2'") == 3)
check("the last message and the log name them", any(grepl("NOT merged.*T2", popups)) && grepl("SITE NOT MERGED - T2", log_text()))
place <- dbGetQuery(con, "SELECT ClassName, FK_Species, COUNT(*) AS n FROM Sample JOIN Event ON PK_Event = FK_Event JOIN Site ON PK_Site = Event.FK_Site
  JOIN SiteClassLink ON SiteClassLink.FK_Site = PK_Site JOIN SiteClass ON PK_SiteClass = SiteClassLink.FK_SiteClass WHERE SiteID = 'T2' GROUP BY 1, 2 ORDER BY 1")
check("two sites with one name and date in one run each get their own records",
      identical(place$ClassName, c("East Pasture", "North Pasture")) && identical(place$FK_Species, c("FEID", "POPR")) && identical(place$n, c(4L, 2L)))

## --- sheets with the folder labels in column 1 (2025) ---------------------
import(make_sheet("T8", "7/1/2018", list(list(POPR = 1)), allotment = "Bear", labels = 1))
place_of <- function(name) ask(con, "SELECT A.ClassName || ' < ' || F.ClassName FROM Site JOIN SiteClassLink ON FK_Site = PK_Site
  JOIN SiteClass P ON P.PK_SiteClass = FK_SiteClass JOIN SiteClass A ON A.PK_SiteClass = P.CK_ParentClass
  JOIN SiteClass D ON D.PK_SiteClass = A.CK_ParentClass JOIN SiteClass F ON F.PK_SiteClass = D.CK_ParentClass WHERE SiteID = '", name, "'")
check("labels in column 1: the site is in its allotment, not in Unknown", identical(place_of("T8"), "Bear Allotment < Big National Forest"))

## --- the same file again, and a site that is on the portal ---------------
folders_before <- count("SiteClass")
import(make_sheet("T8", "7/1/2018", list(list(POPR = 1)), allotment = "Bear", labels = 1))
check("a visit that is imported again is named", any(grepl("TWICE.*T8: 2018-07-01", popups)) && !any(grepl("NOT merged|will NOT be sent", popups)))
quietly(for (tb in c("SiteClass", "SiteClassLink", "Site")) dbExecute(con, paste("UPDATE", tb, "SET SyncState = 0 WHERE SyncState = 1")))
import(make_sheet("T8", "7/1/2019", list(list(POPR = 1)), allotment = "Bear", labels = 1))
check("a visit merged into a portal site: said that it is not sent", any(grepl("will NOT be sent.*T8", popups)))
check("and no empty folders are left behind", count("SiteClass") == folders_before)
import(make_sheet("T9", "7/1/2018", list(list(POPR = 1)), allotment = "Bear", labels = 1))
check("a new site goes to the Local folder, not to a portal folder of the same name",
      ask(con, "SELECT SUM(C.SyncState) FROM Site JOIN SiteClassLink ON FK_Site = PK_Site JOIN SiteClass C ON PK_SiteClass = FK_SiteClass WHERE SiteID = 'T9'") == 1)

## --- two old codes become one plant --------------------------------------
double <- make_sheet("T3", "7/1/2018", list(list(AGROP = c(2, 7), AGRT = c(7, 9))))
before <- c(count("Site"), count("Sample"), count("SiteClass"))
import(double, power = TRUE, replace = TRUE)
check("Power Mode reports the plant, its quadrat and both old codes",
      grepl("AGCR is entered more than once in quadrat 7 - sheet has AGROP and AGRT for NF belt#1", log_text(), fixed = TRUE))
check("Power Mode saves nothing", identical(before, c(count("Site"), count("Sample"), count("SiteClass"))) && any(grepl("dry run", popups)))
import(double, replace = TRUE)
check("a real import stops on it, says why and does not end with success",
      any(grepl("Import failed.*AGCR is entered more than once", popups)) && !grepl("Batch Import Complete", tail(popups, 1)))
check("and saves nothing", identical(before, c(count("Site"), count("Sample"), count("SiteClass"))))

## --- the other buttons ---------------------------------------------------
press <- function(button) {
  popups <<- character(0)
  mydb <<- dbConnect(RSQLite::SQLite(), dbname = db_loc)
  quietly(shiny::testServer(server, {
    session$setInputs(mode = FALSE, qaqc = FALSE, devMode = FALSE, Protocol = "NULL")
    do.call(session$setInputs, setNames(list(1), button))
  }))
}
press("usda_check")
check("Species Check says that there are no plant lists", any(grepl("No USDA plant lists", popups)))
openxlsx::write.xlsx(data.frame(PASTURE_NA = "NORTH"), file.path(app, "www/Export.xlsx"))
quietly(dbExecute(con, "UPDATE SiteClass SET SyncState = 0 WHERE ClassName = 'North Pasture'"))
names_before <- ask(con, "SELECT SiteID FROM Site")
press("site.update")
check("the site name button says that no name was changed", any(grepl("No site names were changed", popups)) &&
      !any(grepl("Updated", popups)) && identical(names_before, ask(con, "SELECT SiteID FROM Site")))

## --- VGS 5 is open -------------------------------------------------------
vgs_is_running <- function() TRUE
import(make_sheet("T4", "7/1/2018", list(list(POPR = 1))))
check("no import while VGS 5 is open, with a clear message",
      any(grepl("VGS 5 is open. Close it", popups)) && ask(con, "SELECT COUNT(*) FROM Site WHERE SiteID LIKE 'T4%'") == 0)

dbDisconnect(con)
finish()

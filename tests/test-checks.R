# The checks: double plants, USDA state lists, the ground cover part of the QAQC
# workbook, and the report of local data. Invented data in temporary folders.
#   Rscript tests/test-checks.R

local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  source(file.path(if (length(f) == 1) dirname(f) else "tests", "helper-fixture.R"), local = globalenv())
})
suppressMessages(suppressWarnings({ library(tidyverse); library(openxlsx) }))
source(file.path(repo, "Functions/VGS_functions_R.R"))
source(file.path(repo, "Functions/data_validation.R"))
source(file.path(repo, "Functions/usda_state_lists.R"))

## --- labels in a sheet ---------------------------------------------------
sheet <- tibble(a = c("Transect Name:", "Date:", NA), b = c("C1", "42000", "bull in pasture"), c = c(NA, NA, "x"))
check("a label in another column than the second is found", unlist(find_label(sheet, "Date:", location = "right")) == "42000")
sheet <- tibble(a = NA, b = c("bull in pasture", "Pasture"), c = c("x", "North"))
check("a note with the word pasture is not the Pasture label", unlist(find_label(sheet, "Pasture", location = "right", col = 2)) == "North")
sheet <- tibble(a = c("Site Notes", "Pasture", "Forest"), b = c("bull in pasture", "North", NA), c = NA)
check("labels in column 1 are found, also with the word in a note in column 2", unlist(find_label(sheet, "Pasture", location = "right")) == "North")
check("a label with an empty cell next to it counts as not found", grepl("Nothing found called", find_label(sheet, "Forest", location = "right")))
check("a label that is not there is reported", grepl("Nothing found called", find_label(sheet, "Allotment", location = "right", col = 2)))

## --- double plants -------------------------------------------------------
found <- find_double_plants(codes = c("AGTR", "AGTR", "POPR", "AGTR"), old_codes = c("AGROP", "AGRT", "POPR", "AGROP"),
                            places = c(3, 3, 3, 4))
check("two old codes that become one plant in a quadrat are found, with the quadrat and both codes",
      length(found) == 1 && grepl("AGTR.*quadrat 3 - sheet has AGROP and AGRT", found))
check("the same plant in two quadrats is fine", length(find_double_plants(c("A", "A"), c("A", "A"), 1:2)) == 0)
check("the same code with another qualifier is another plant",
      length(find_double_plants(c("A", "A"), c("A", "A"), c(1, 1), c("NULL", "seedling"))) == 0)
check("no records, no message", length(find_double_plants(character(0), character(0), integer(0), character(0))) == 0)

## --- USDA lists ----------------------------------------------------------
lists <- file.path(tempfile(), "lists")
dir.create(lists, recursive = TRUE)
write_list <- function(state, fips) write.csv(data.frame(symbol = c("POPR", "POPR"), synonym_symbol = c("", "POPRX"), scientific_name = "Poa",
  common_name = "bluegrass", fips_code = fips), file.path(lists, paste0(state, ".csv")), row.names = FALSE)
write_list("Oregon", "US41"); write_list("Indiana", "US17")
check("current and old codes are read", identical(read_state_codes("Oregon", lists)$code, c("POPR", "POPRX")))
check("a missing list is named", grepl("no USDA plant list for Nevada", error_text(read_state_codes(c("Oregon", "Nevada"), lists))))
check("a list of another state is refused and named",
      grepl("Indiana.csv holds the plants of Illinois", error_text(read_state_codes("Indiana", lists))))

## --- QAQC workbook -------------------------------------------------------
app_path <- tempfile("app"); dir.create(file.path(app_path, "www"), recursive = TRUE)
writeLines(c("[1] \"Moving to File 1 : a.xlsx\"", "[1] \"Finished\""), file.path(app_path, "www/r_output.txt"))
write.xlsx(data.frame(OldCode = "A", NewCode = "B"), file.path(app_path, "www/SpeciesReplace.xlsx"))
file.show <- function(...) NULL
shown <- character(0)
shinyalert <- function(title, text = "", ...) shown <<- c(shown, paste(title, text))
power_mode <- FALSE; ServerKey <- "USFS R6-RR"
form <- function(samples) paste0("<ID>SamplesPerTransect</ID>\r\n<Label>x</Label>\r\n<Value>", samples, "</Value>")
points <- function(n) paste0("<ID>PointsPerSample</ID>\r\n<Label>x</Label>\r\n<Value>", n, "</Value>")

mydb <- new_database()
visit <- function(site, transects = 1:2, per_quadrat = 3, group = form(5), event = points(3), protocol = "Planned", ...) {
  v <- add_visit(mydb, site, c("Frequency (by quadrat)", "Point Ground Cover"), group = group, event = event, protocol = protocol, ...)
  add_samples(mydb, v$events[1], 1:2)
  add_samples(mydb, v$events[2], transects, 1:5, seq_len(per_quadrat), species = "G_LITT")
}
for (i in 1:2) visit(add_site(mydb, "Same name"))                     # 15 points per transect, as planned
visit(add_site(mydb, "Short"), per_quadrat = 2)                       # 10 instead of 15
visit(add_site(mydb, "Empty"), transects = integer(0))
for (i in 1:3) visit(add_site(mydb, paste("Usual", i)), per_quadrat = 4, group = "", event = "", protocol = "No plan")
visit(add_site(mydb, "Unusual"), per_quadrat = 1, group = "", event = "", protocol = "No plan")
vgs_species_list <- dbGetQuery(mydb, "SELECT PK_Species FROM Species WHERE List = 'NRCS'")
vgs_species_list_least <- data.frame(PK_Species = character(0), NewSynonym = character(0))

home <- setwd(app_path)
problem <- error_text(quietly(source(file.path(repo, "Functions/species_qaqc_check.R"), local = new.env())))
setwd(home)
check(paste("the workbook is made, also without the USDA lists", problem), problem == "" &&
      file.exists(file.path(app_path, "www/data_qaqc_workbook_USFSR6_RR.xlsx")))
check("and it says that the lists are missing", any(grepl("State plant check skipped.*California", shown)))
gc <- tryCatch(read.xlsx(file.path(app_path, "www/Conflicts/possible_data_errors_gc.xlsx")), error = function(e) NULL)
check("only visits that differ from their form, or from what is usual for it, are reported",
      identical(sort(gc$SiteID), c("Empty", "Short", "Unusual")))
check("expected points come from the form settings",
      gc$Expected.gc.points[gc$SiteID == "Short"] == 30 && gc$Points.per.transect[gc$SiteID == "Short"] == 15)

## --- Bridger-Teton: a belt without ground cover ---------------------------
bt_site <- add_site(mydb, "BT", sync_state = 1); other_site <- add_site(mydb, "BT", sync_state = 1)
bt <- lapply(c(bt_site, other_site), add_visit, con = mydb, events = c("Frequency (by quadrat)", "Point Ground Cover"),
             protocol = "USFS R4 BTNF Range Monitoring", notes = "Summary sheet")
sheet <- matrix(NA_character_, 9, 24, dimnames = list(NULL, paste0("...", 1:24)))
sheet[c(1, 3, 5, 6:9), 2] <- c("Symbol", "POPR", "Ground Cover", "Vegetation", "Bare Soil", "Litter", "Rock")
sheet[3, 4] <- "1"
historical_raw_data <- as_tibble(sheet)
active_sheets <- c("Cover", "Nested Frequency Line 2"); x <- 2; batch_file <- 1
site_PK <- bt_site; site_name <- "BT"; event_date <- "2015-07-01 00:00:00"
vgs_species_list_more <- dbGetQuery(mydb, "SELECT PK_Species, SpeciesName, CommonName FROM Species")
sql_escape <- function(x) gsub("'", "''", x)
import_sync_key <- function() 101
inserted <- list()
insert_data <- function(FK_Event, method, ...) inserted[[method]] <<- FK_Event
problem <- error_text(quietly(source(file.path(repo, "scripts/USFS R4/R4_BT.R"))))
note <- function(v) ask(mydb, "SELECT Notes FROM Protocol WHERE PK_Protocol = ", v$protocol)
check(paste("the note about missing ground cover is saved, behind the note that was there", problem),
      note(bt[[1]]) == "Summary sheet - No Ground Cover data for Belt #2.")
check("not at another site with the same name and date", note(bt[[2]]) == "Summary sheet")
check("the frequency data goes to the visit of this site", identical(inserted$NF, toupper(bt[[1]]$events[[1]])))

## --- report of local data ------------------------------------------------
site <- add_site(mydb, "Still local", LOCAL, sync_key = 33, sync_state = 1)
all_rows <- function() lapply(c("Site", "SiteClassLink", "SyncTracking"), function(t) dbGetQuery(mydb, paste("SELECT * FROM", t)))
rows <- all_rows()
repair_stranded_imports <- TRUE     # the switch of the former repair does nothing now
text <- capture.output(source(file.path(repo, "Functions/locatorSyncState_update.R")))
check("the report names the local site and says that it is not sent",
      any(grepl("Still local", text)) && any(grepl("NOT on the portal", text)))
check("the report changes nothing", identical(rows, all_rows()))

dbDisconnect(mydb)
finish()

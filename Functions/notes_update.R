## notes update, site merge ->
## merge site metadata and locators, delete the merged-away site.
##
## SAFETY: only sites created by THIS import (the fresh import_sync_key()
## stamp) are ever merged away. A new site goes into an older site only if
## exactly one older site has the same name AND is in the same place in the
## folder tree. Site names are not unique in VGS, so if that cannot be told the
## new site stays separate and is listed in the log and on screen. Two older
## sites are never merged with each other. The older (server-known) site always
## survives. Deletes write TombStone rows so they propagate to the server, and
## every mutation stamps the run's SyncKey.
## Runs inside the import transaction started in app.R.

run_key <- import_sync_key()
notes_separator <- " | "

## the import's "Name (yyyy-mm)" convention: take off that date only, so that
## "T1 (upper) (2018-07)" becomes "T1 (upper)" and not "T1". Names with other
## text in brackets and no date are cut at the first bracket, as before.
clean.name <- "CASE WHEN SiteID GLOB '* ([0-9][0-9][0-9][0-9]-[0-9][0-9])'
  THEN SUBSTR(SiteID, 1, LENGTH(SiteID) - 10)
  ELSE SUBSTR(SiteID, 1, INSTR(SiteID, '(') - 2) END"

## get rid of the date and put the site name in front of the site notes.
## Scoped: only sites with a '(' AND created by this run
site.notes.q <- paste0("UPDATE Site
SET Notes = ", clean.name, " || CASE WHEN TRIM(COALESCE(Notes, '')) IN ('', 'NA')
      THEN '' ELSE ' - ' || Notes END,
    SyncKey = ", run_key, "
WHERE INSTR(SiteID, '(') > 0
  AND SyncKey = ", run_key, ";")
dbExecute(mydb, site.notes.q)

print("Site Notes Updated")

## then getting rid of dates for site names and special characters
site.id.q <- paste0("UPDATE Site
SET SiteID = REPLACE(REPLACE(REPLACE(REPLACE(", clean.name, ",
  '#', ''), '&', '-'), '$', ''), '%', '')
WHERE INSTR(SiteID, '(') > 0
  AND SyncKey = ", run_key, ";")
dbExecute(mydb, site.id.q)

print("SiteID Names Updated")

## ---- where is a site in the folder tree? ----
site.folders <- dbGetQuery(mydb, "SELECT quote(PK_SiteClass) as PK, quote(CK_ParentClass) as Parent, ClassName FROM SiteClass")
site.links <- dbGetQuery(mydb, "SELECT quote(FK_Site) as Site, quote(FK_SiteClass) as Folder FROM SiteClassLink")

## names of the four folders the importer makes (pasture, allotment, ranger
## district, forest), from the site's own folder upwards
folder_names <- function(folder) {
  found <- character(0)
  while (length(found) < 4 && folder %in% site.folders$PK) {
    row <- match(folder, site.folders$PK)
    found <- c(found, tolower(trimws(site.folders$ClassName[row])))
    folder <- site.folders$Parent[row]
  }
  found
}

## text for each folder a site is in. A site with no folder, or whose allotment
## is not known, gives nothing: its place cannot be compared.
site_places <- function(pk) {
  places <- character(0)
  for (folder in site.links$Folder[site.links$Site == pk]) {
    path <- folder_names(folder)
    if (length(path) == 4 && !anyNA(path) && !grepl("^unknown", path[2])) {
      places <- c(places, paste(path, collapse = " < "))
    }
  }
  unique(places)
}

## ---- joining notes ----
## keeps every distinct note. Leaves out empty notes, the text NA, and a note
## that is already there as a whole or is only the site name in front of another
join_notes <- function(notes) {
  notes <- trimws(notes[!is.na(notes)])
  notes <- unique(notes[!notes %in% c("", "NA")])
  repeated <- vapply(seq_along(notes), function(i) {
    others <- notes[-i]
    any(startsWith(others, paste0(notes[i], " - "))) ||
      notes[i] %in% trimws(unlist(strsplit(others, notes_separator, fixed = TRUE)))
  }, logical(1))
  notes <- notes[!repeated]
  if (length(notes) == 0) NA_character_ else paste(notes, collapse = notes_separator)
}

## ---- merging one new site into the site that stays ----
site_row <- function(pk) {
  dbGetQuery(mydb, paste0("SELECT Notes, FK_Species_Site, FK_Species_SiteStatus, FK_Species_ElevUnits, Slope, Aspect, Elevation, DateEstablished
FROM Site WHERE PK_Site = ", pk))
}

merge_site <- function(site.name, from, to) {
  old <- site_row(to)
  new <- site_row(from)

  ## stop app if any site col conflicts (the whole import rolls back)
  for (cn in setdiff(names(old), "Notes")) {
    if (!is.na(old[[cn]]) && !is.na(new[[cn]]) && old[[cn]] != new[[cn]]) {
      stop(paste0(site.name, " has conflict with merge - ", cn, " (", old[[cn]], " and ", new[[cn]], ")"))
    }
    ## the survivor gets what it did not have yet
    if (is.na(old[[cn]]) && !is.na(new[[cn]])) {
      dbExecute(mydb, paste0("UPDATE Site SET ", cn, " = ?, SyncKey = ", run_key, " WHERE PK_Site = ", to),
                params = list(new[[cn]]))
    }
  }
  notes <- join_notes(c(old$Notes, new$Notes))
  if (!identical(notes, old$Notes) && !is.na(notes)) {
    dbExecute(mydb, paste0("UPDATE Site SET Notes = ?, SyncKey = ", run_key, " WHERE PK_Site = ", to),
              params = list(notes))
  }

  ## move locators. A point that is already on the survivor is not kept twice,
  ## and the survivor keeps one primary point.
  loc.q <- "SELECT quote(PK_Locator) as PK, IsPrimary, DDLat, DDLong FROM Locator WHERE FK_Site = "
  loc.to <- dbGetQuery(mydb, paste0(loc.q, to))
  loc.from <- dbGetQuery(mydb, paste0(loc.q, from, " ORDER BY IsPrimary DESC"))
  has.primary <- any(loc.to$IsPrimary == 1)
  for (i in seq_len(nrow(loc.from))) {
    same <- which(loc.to$DDLat == loc.from$DDLat[i] & loc.to$DDLong == loc.from$DDLong[i])
    if (length(same) > 0) {
      dbExecute(mydb, paste0("UPDATE PhotoDoc SET FK_Locator = ", loc.to$PK[same[1]], ", SyncKey = ", run_key,
                             " WHERE FK_Locator = ", loc.from$PK[i]))
      vgs_tombstone(mydb, "Locator", loc.from$PK[i])
      dbExecute(mydb, paste0("DELETE FROM Locator WHERE PK_Locator = ", loc.from$PK[i]))
    } else {
      dbExecute(mydb, paste0("UPDATE Locator SET FK_Site = ", to, ", IsPrimary = ", as.integer(!has.primary),
                             ", SyncKey = ", run_key, " WHERE PK_Locator = ", loc.from$PK[i]))
      has.primary <- TRUE
      print(paste0("Moved Locator - PK_Site = ", to))
    }
  }

  ## move everything else that hangs on the site
  for (tb in c("Event", "PhotoDoc", "ContactLink")) {
    dbExecute(mydb, paste0("UPDATE ", tb, " SET FK_Site = ", to, ", SyncKey = ", run_key, " WHERE FK_Site = ", from))
  }

  ## clean up the merged-away site and its folder links.
  ## TombStone first — deletes without one NEVER propagate to the server.
  scl <- dbGetQuery(mydb, paste0("SELECT quote(PK_SiteClassLink) as PK FROM SiteClassLink WHERE FK_Site = ", from))
  for (pk in scl$PK) {
    vgs_tombstone(mydb, "SiteClassLink", pk)
  }
  dbExecute(mydb, paste0("DELETE FROM SiteClassLink WHERE FK_Site = ", from))
  vgs_tombstone(mydb, "Site", from)
  dbExecute(mydb, paste0("DELETE FROM Site WHERE PK_Site = ", from))
  print(paste0("Merged Duplicate Site ", site.name, " - PK_Site = ", to))
}

## ---- go through the sites of this import ----
all.sites <- dbGetQuery(mydb, "SELECT quote(PK_Site) as PK_Site, SiteID, SyncKey, SyncState FROM Site ORDER BY rowid")
is.new <- all.sites$SyncKey == run_key & all.sites$SyncState == 1
new.sites <- all.sites[is.new, ]
old.sites <- all.sites[!is.new, ]

## new sites that stay, with their place: more visits of this import to the
## same site (another date) are merged into the first one
kept <- data.frame(PK_Site = character(), SiteID = character(), Place = character(), stringsAsFactors = FALSE)

## global, so that app.R can show it: new sites that were NOT merged
sites_left_separate <<- character(0)
## and the older sites on the portal that got data of this import. Their site is
## not in the Local folder, so the new visits are not sent by moving it
merged_to_portal <<- character(0)

s <- 1
while (s <= nrow(new.sites)) {
  pk <- new.sites$PK_Site[s]
  site.name <- new.sites$SiteID[s]
  place <- site_places(pk)[1]

  older <- old.sites$PK_Site[old.sites$SiteID %in% site.name]
  older.here <- older[vapply(older, function(o) !is.na(place) && place %in% site_places(o), logical(1))]
  same.run <- kept[kept$SiteID %in% site.name, ]
  same.run.here <- same.run[same.run$Place %in% place & !is.na(place), ]

  why <- ""
  if (length(older.here) == 1) {
    merge_site(site.name, from = pk, to = older.here)
    if (old.sites$SyncState[old.sites$PK_Site == older.here] %in% c(0, 4)) {
      print(paste0("MERGED INTO A PORTAL SITE, the new visit is local and will not be sent - ", site.name))
      merged_to_portal <<- unique(c(merged_to_portal, site.name))
    }
  } else if (nrow(same.run.here) > 0) {
    merge_site(site.name, from = pk, to = same.run.here$PK_Site[1])
  } else {
    if (length(older.here) > 1) {
      why <- paste0(length(older.here), " older sites have this name in the same folder")
    } else if (is.na(place) && length(older) + nrow(same.run) > 0) {
      why <- "another site has this name and the allotment is not known"
    } else if (length(older) > 0) {
      why <- "an older site has this name but is in another folder or in no known folder"
    }
    kept <- rbind(kept, data.frame(PK_Site = pk, SiteID = site.name, Place = place, stringsAsFactors = FALSE))
  }
  if (why != "") {
    message.s <- paste0(site.name, ": ", why)
    print(paste0("SITE NOT MERGED - ", message.s))
    sites_left_separate <<- c(sites_left_separate, message.s)
  }
  s <- s + 1
}
sites_left_separate <<- unique(sites_left_separate)

## folders that this import made and that a merge has emptied (up to 4 levels)
for (level in 1:4) {
  dbExecute(mydb, paste0("DELETE FROM SiteClass WHERE SyncKey = ", run_key, " AND SyncState = 1
  AND PK_SiteClass NOT IN (SELECT FK_SiteClass FROM SiteClassLink WHERE FK_SiteClass IS NOT NULL)
  AND PK_SiteClass NOT IN (SELECT CK_ParentClass FROM SiteClass WHERE CK_ParentClass IS NOT NULL)
  AND PK_SiteClass NOT IN (SELECT FK_SiteClass FROM Event WHERE FK_SiteClass IS NOT NULL)"))
}

## a file that is imported again adds its visit again: tell the person
visits.twice <- dbGetQuery(mydb, paste0("SELECT DISTINCT SiteID, substr(P.Date, 1, 10) as Date, P.ProtocolName
FROM Protocol P
INNER JOIN EventGroup G ON G.FK_Protocol = P.PK_Protocol
INNER JOIN Event E ON E.FK_EventGroup = G.PK_EventGroup
INNER JOIN Site S ON S.PK_Site = E.FK_Site
INNER JOIN Event E2 ON E2.FK_Site = E.FK_Site
INNER JOIN EventGroup G2 ON G2.PK_EventGroup = E2.FK_EventGroup
INNER JOIN Protocol P2 ON P2.PK_Protocol = G2.FK_Protocol
WHERE P.SyncKey = ", run_key, " AND P.SyncState = 1 AND P2.PK_Protocol <> P.PK_Protocol
AND substr(P2.Date, 1, 10) = substr(P.Date, 1, 10) AND P2.ProtocolName = P.ProtocolName"))
## global, so that app.R can show it
visits_twice <<- if (nrow(visits.twice) == 0) character(0) else
  paste0(visits.twice$SiteID, ": ", visits.twice$Date, ", ", visits.twice$ProtocolName)
for (visit in visits_twice) print(paste0("VISIT IS THERE TWICE - ", visit))

print("Site merge(s) complete...")

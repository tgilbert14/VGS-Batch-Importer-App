## notes update, site merge ->
## merge site metadata and locators, delete old site.
##
## SAFETY (rewritten): every statement is scoped so it can only touch rows
## involved in THIS import (the fresh import_sync_key() stamp), pre-existing
## sites are always the merge SURVIVOR, deletes write TombStone rows so they
## propagate to the server, and every mutation stamps the run's SyncKey.
## Runs inside the import transaction started in app.R.

run_key <- import_sync_key()

## updated version to get rid of date and add to site notes.
## Scoped: only sites with a '(' (the import's "Name (date)" convention) AND
## created by this run — the old version had NO WHERE clause and prepended
## ' - ' to the Notes of every site in the database.
site.notes.q <- paste0("UPDATE Site
SET Notes = SUBSTR(SiteID, 1, INSTR(SiteID, '(') - 2) || ' - ' || COALESCE(Notes, ''),
    SyncKey = ", run_key, "
WHERE INSTR(SiteID, '(') > 0
  AND SyncKey = ", run_key, ";")
dbExecute(mydb, site.notes.q)

print("Site Notes Updated")

## then getting rid of dates for site names and special characters
## (same scoping: only this run's sites carry the '(date)' suffix convention)
site.id.q <- paste0("UPDATE Site
SET SiteID = REPLACE(REPLACE(REPLACE(REPLACE(SUBSTR(SiteID, 1,
INSTR(SiteID, '(') - 2), '#', ''), '&', '-'), '$', ''), '%', '')
WHERE INSTR(SiteID, '(') > 0
  AND SyncKey = ", run_key, ";")
dbExecute(mydb, site.id.q)

print("SiteID Names Updated")

## merge sites with same name — but ONLY duplicate groups that involve at
## least one site imported by this run. Within each group the PRE-EXISTING
## site (older SyncKey) sorts first and becomes the survivor, so historical
## data merges INTO the server-known site, never the other way around.
site.info.q <- paste0("SELECT quote(PK_Site) as PK_Site, SiteID, Notes, FK_Species_Site, FK_Species_SiteStatus, FK_Species_ElevUnits, Slope, Aspect, Elevation, DateEstablished, SyncKey
FROM Site
WHERE SiteID IN (
    SELECT SiteID
    FROM Site
    GROUP BY SiteID
    HAVING COUNT(*) > 1
       AND MAX(SyncKey) = ", run_key, "
)
ORDER BY SiteID, SyncKey, PK_Site;")

duplicated.sites.4.merge <- dbGetQuery(mydb, site.info.q)

## list of each site
site.dup.list <- unique(duplicated.sites.4.merge$SiteID)

s=1
## go through each duplicated site and merge data into single site
while (s <= length(site.dup.list)) {

  print(paste0("Duplicate Site -> prepping to merge: ",site.dup.list[s]))

  ## compare each column for conflicts
  site.2.merge <- duplicated.sites.4.merge[duplicated.sites.4.merge$SiteID==site.dup.list[s],]
  row=1
  ## go through each row in the site.2.merge (could be 2, 3 , or more...)
  while (row < nrow(site.2.merge)) {
    ## columns to check for merge: skip PK_Site, SiteID, and the SyncKey we added
    check_cols <- setdiff(names(site.2.merge), c("PK_Site", "SiteID", "SyncKey"))
    for (cn in check_cols) {
      ## looking at duplicate values that are not NA
      s.value <- unique(site.2.merge[cn]) %>%
        filter(unique(!is.na(site.2.merge[cn])))

      ## stop app if any site col conflicts (except notes = append!)
      ## (the whole import rolls back — nothing is half-merged)
      if (nrow(s.value)>1 && cn != "Notes") {
        stop(paste0(site.dup.list[s]," has conflict with merge - ",cn))
      }

      ## if notes conflict and there is an additional site to merge, merge notes
      if (nrow(s.value)>1 && cn == "Notes" && !is.na(site.2.merge$Notes[row+1])) {
        # Remove the common part from note2 (fixed=TRUE: notes are not regex)
        note2_unique <- gsub(s.value$Notes[1], "", s.value$Notes[row+1], fixed = TRUE)
        combined_notes <- trimws(paste(s.value$Notes[1], note2_unique, sep = ""))
        col.q <- paste0("Update Site Set Notes='", sql_escape(combined_notes),
                        "', SyncKey=", run_key,
                        " Where PK_Site=", site.2.merge$PK_Site[1])
        dbExecute(mydb, col.q)
      }

      ## update the survivor to carry all relevant metadata
      if (nrow(s.value) > 0 && cn != "Notes") {
        col.q <- paste0("Update Site Set ", cn, "='", sql_escape(s.value[[1]][1]),
                        "', SyncKey=", run_key,
                        " Where PK_Site=", site.2.merge$PK_Site[1])
        dbExecute(mydb, col.q)
      }
    }

    ## move events from site 2 (row+1) if present to the survivor
    if (!is.na(site.2.merge$PK_Site[row+1])) {
      move.event.q <- paste0("Update Event Set FK_Site= ",site.2.merge$PK_Site[1],
                             ", SyncKey=", run_key,
                             " Where FK_Site=",site.2.merge$PK_Site[row+1])
      dbExecute(mydb, move.event.q)
      print(paste0("Merged Duplicate SitesID - PK_Site = ",site.2.merge$PK_Site[1]))

      ## check locators for the survivor before merging more ->
      get.loc.q <- paste0(
        "Select * from Locator Where FK_Site=",site.2.merge$PK_Site[1])
      loc.data <- dbGetQuery(mydb, get.loc.q)
      ## if at least 1 primary already, the incoming locator is secondary
      new.loc.primary <- 1
      if (nrow(loc.data)>0 && max(loc.data$IsPrimary) == 1) {
        new.loc.primary <- 0
      }

      ## locators of the site being merged away ->
      get.loc.q.2 <- paste0(
        "Select quote(PK_Locator) as PK, DDLat, DDLong from Locator Where FK_Site=",site.2.merge$PK_Site[row+1])
      loc.data.2 <- dbGetQuery(mydb, get.loc.q.2)
      ## rows of site 2 NOT already present on the survivor (the old code had
      ## this setdiff inverted, which orphaned site 2's locators)
      new.loc.check <- nrow(setdiff(loc.data.2[c("DDLat","DDLong")], loc.data[c("DDLat","DDLong")]))

      if (nrow(loc.data.2) > 0) {
        if (new.loc.check > 0) {
          ## new coordinates: move locators to the survivor ->
          move.loc.q <- paste0(
            "Update Locator Set FK_Site=",site.2.merge$PK_Site[1],
            ", IsPrimary=",new.loc.primary,
            ", SyncKey=", run_key,
            " Where FK_Site=",site.2.merge$PK_Site[row+1])
          dbExecute(mydb, move.loc.q)
          print(paste0("Moved Locator - PK_Site = ",site.2.merge$PK_Site[1]))
        } else {
          ## same coordinates already on the survivor: delete the duplicates
          ## (with TombStones) instead of leaving them dangling on a dead site
          for (pk in loc.data.2$PK) {
            vgs_tombstone(mydb, "Locator", pk)
          }
          dbExecute(mydb, paste0("Delete from Locator Where FK_Site=",site.2.merge$PK_Site[row+1]))
        }
      }

      ## clean up the merged-away site's folder links (tombstoned)
      scl <- dbGetQuery(mydb, paste0(
        "Select quote(PK_SiteClassLink) as PK from SiteClassLink Where FK_Site=",site.2.merge$PK_Site[row+1]))
      for (pk in scl$PK) {
        vgs_tombstone(mydb, "SiteClassLink", pk)
      }
      dbExecute(mydb, paste0("Delete from SiteClassLink Where FK_Site=",site.2.merge$PK_Site[row+1]))

      ## delete pk_site (row+1) after moving its data to the survivor.
      ## TombStone first — deletes without one NEVER propagate to the server.
      vgs_tombstone(mydb, "Site", site.2.merge$PK_Site[row+1])
      delete.site.q <- paste0("Delete from Site Where PK_Site= ",site.2.merge$PK_Site[row+1])
      dbExecute(mydb, delete.site.q)
      print(paste0("Empty Site Deleted (tombstoned) - PK_Site = ",site.2.merge$PK_Site[row+1]))
    }
    ## check for 3 or more duplicate sites...
    row=row+1
  }
  ## move to next duplicate sites to merge
  s=s+1
}

print("Site merge(s) complete...")

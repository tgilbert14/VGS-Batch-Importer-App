## Historical Data importer
## set environment
# setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

## table to save added unique species for QA/QC
# species_added<<- data.frame(sp=character(),qualifier=character(),from=character())

## [[ 1st function ]]
## READ IMPORT DATA FUNCTION ---------------------------------------------------
## >This function reads in all excel tabs and saves them, sends them to next
##  function(s) for import data process. Primarily gets raw data and passes it
##  on to functions over and over until all data selected is imported...
read_import_data <<- function(Protocol, ServerKey, Protocol_2 = "NULL") {
  
  ## saving serverKey to global environment
  #ServerKey<<- ServerKey
  
  ## read SpeciesReplace.xlsx again for every import - the LPI step keeps it in
  ## the global environment, so changes to the file used to be missed
  suppressWarnings(rm(list = "sp_replace_file", envir = .GlobalEnv))

  ## get species list from database
  vgs_species_list_q <- "SELECT PK_Species from Species where List = ?list"
  q <- sqlInterpolate(mydb, vgs_species_list_q, list = "NRCS")
  vgs_species_list <<- dbGetQuery(mydb, q)

  ## ground-cover category list too: GC pseudo-codes (G_LITT, G_$..., WATER)
  ## live on their own list and must be validated there — the old code
  ## discriminated by nchar(Species)==13, which false-stopped real GC codes
  ## of other lengths and never validated the hardcoded GC mappings at all
  vgs_species_list_gc <<- dbGetQuery(mydb,
    sqlInterpolate(mydb, vgs_species_list_q, list = "GC"))
  vgs_species_list_all <<- unique(c(vgs_species_list$PK_Species,
                                    vgs_species_list_gc$PK_Species))

  ## get full species list from database
  vgs_species_list_q2 <- paste0("SELECT PK_Species, SpeciesName, CommonName from Species where List = 'NRCS'")
  vgs_species_list_more <<- dbGetQuery(mydb, vgs_species_list_q2)
  
  ## get full species list from database
  vgs_species_list_q3 <- paste0("SELECT PK_Species, NewSynonym from Species where List = 'NRCS'
                                AND NewSynonym IS NOT NULL AND NewSynonym != ''")
  vgs_species_list_least <<- dbGetQuery(mydb, vgs_species_list_q3)
  
  ## Save to parent environment for later
  ServerKey <<- ServerKey
  Protocol <<- Protocol
  Protocol_2 <<- Protocol_2
  output_list <<- data.frame(FileNumber = numeric(), CompletedFileList = character())
  
  ## choosing files to import - built to handle multiple
  data_file <<- choose.files(
    default = "pick excel file(s)",
    multi = T, caption = "Select Historical Batch Data Files(s) to Import"
  )
  
  
  ## variable to check if user selected anything 'the void'
  the_void <- character(0)
  
  if (identical(data_file, the_void)) {
    ## alert for data import start -> if identical, no data selected
    shinyalert("No Data Selected", "Refresh the page and choose a file!",
               imageUrl = "https://portal.vgs.arizona.edu/Content/Images/VGS_DarkGreen.png",
               imageWidth = 100, imageHeight = 100, type = "error", immediate = T,
               timer = 3500
    )
    ## wait 5 seconds, then stop the script
    Sys.sleep(5)
    stop(paste0("No Data Selected - Choose a file!"))
  }
  
  ## if NOT IN Power Mode
  if (power_mode == FALSE) {
    ## alert for data import start ->
    shinyalert("...is crunching your data now", "Please wait, looking for data keys",
               imageUrl = "https://portal.vgs.arizona.edu/Content/Images/VGS_DarkGreen.png",
               imageWidth = 100, imageHeight = 100, type = "success", closeOnClickOutside = T,
               showConfirmButton = F, immediate = TRUE
    )
  }
  ## if IN Power Mode
  if (power_mode == TRUE) {
    ## alert for data import start ->
    shinyalert("...is running in POWER MODE", "All data will try to be forced into the VGS database",
               imageUrl = "https://portal.vgs.arizona.edu/Content/Images/VGS_DarkGreen.png",
               imageWidth = 100, imageHeight = 100, type = "success", closeOnClickOutside = T,
               showConfirmButton = F, timer = 3500, immediate = T
    )
  }
  
  ## reading in sheets to list
  historical_data <<- list()
  ## go through each batch file starting w/ 1
  batch_file <<- 1
  while (batch_file < length(data_file) + 1) {
    # cat("----->")
    f_name <- paste0(data_file[batch_file])
    file_on <<- basename(f_name)
    
    print(paste0("Moving to File ", batch_file, " : ", file_on))
    
    #print("Setting 'add_to_belt' var to NA")
    ## var to update belt # per file
    add_to_belt<<- NA
    
    #print(paste0(add_to_belt," = add_to_belt"))

    shinyalert(paste0("Working on file #", batch_file, "/", length(data_file)), file_on,
               type = "success", immediate = T, showConfirmButton = T
    )
    
    ## read specific batch file
    active_sheets <- excel_sheets(data_file[batch_file])
    
    ## don't care about VGS species list tab / ref sheets
    active_sheets <- active_sheets[active_sheets != "VGSDefaultSpeciesList"]
    active_sheets <- active_sheets[active_sheets != "Species Richness"]
    active_sheets <- trimws(active_sheets)
    
    ## reorder active sheets for R4 BT to make sure site is created 1st!
    if (ServerKey == "USFS R4-BT") {
      reorder_sheets <- active_sheets[active_sheets != "LPI All Lines (500 points)"]
      reorder_sheets <- reorder_sheets[reorder_sheets != "Line Intercept (All Lines)"]
      reorder_sheets <- reorder_sheets[reorder_sheets != "Production- 3 Transects"]
      reorder_sheets <- reorder_sheets[reorder_sheets != "Production- 4 Transects"]
      
      reorder_sheets <- append(reorder_sheets, "LPI All Lines (500 points)")
      reorder_sheets <- append(reorder_sheets, "Line Intercept (All Lines)")
      reorder_sheets <- append(reorder_sheets, "Production- 3 Transects")
      reorder_sheets <- append(reorder_sheets, "Production- 4 Transects")
      active_sheets <- reorder_sheets
    }
    
    # Loop through each sheet and read the data into a data frame.
    # RESET the list per file: it used to persist across batch files while
    # being consumed by POSITION below — a workbook with a different sheet
    # set silently imported the PREVIOUS file's data.
    historical_data <- list()
    for (sheet_name in active_sheets) {
      suppressMessages(historical_data[[sheet_name]] <- read_excel(data_file[batch_file], sheet = sheet_name, col_names = F, trim_ws = T))
      print(paste0("Saving ", sheet_name))
    }

    active_sheets <<- active_sheets
    ## go through each sheet 'x'
    x <<- 1

    while (x < (length(active_sheets) + 1)) {
      ## get all info from each excel sheet -> by NAME, never by position
      data_import <<- historical_data[[active_sheets[x]]]
      
      ## messages for testing
      print(paste("Length of this data tabs =",length(active_sheets)))
      print(paste("x =",x))
      #print(head(data_import))
      
      ## function for key info and data import
      batch_import(historical_raw_data = data_import)
      ## move to next tab
      x <<- x + 1
      
      ## move site to correct folder or create parent folders
      print("next excel tab...")
      
      ## reset data frame - do not need, in function so value is not saved to global
      #rm(data_import)
      
    }
    
    print("next batch file...")
    ## clearing variables so not reused...
    suppressWarnings(rm(hi))
    suppressWarnings(rm(hi2))
    suppressWarnings(rm(whole_num_check))
    suppressWarnings(rm(whole_num_check_confirm))
    suppressWarnings(rm(tot_num_belts))
    suppressWarnings(rm(sum_per_gc))
    suppressWarnings(rm(Sum_of_nesteds))
    suppressWarnings(rm(trim_sheet_name))
    suppressWarnings(rm(site_name))
    suppressWarnings(rm(belt_num))
    suppressWarnings(rm(belt_numbers))
    suppressWarnings(rm(belts))
    suppressWarnings(rm(checked_PK_Event_gc))
    suppressWarnings(rm(checked_PK_Event_nf))
    suppressWarnings(rm(col_as_num))
    suppressWarnings(rm(cols.num))
    suppressWarnings(rm(Element_raw))
    suppressWarnings(rm(elevation))
    suppressWarnings(rm(event_date))
    suppressWarnings(rm(find_event_guid))
    suppressWarnings(rm(first_belt))
    suppressWarnings(rm(first_SampleNumber_raw))
    suppressWarnings(rm(insert_site))
    suppressWarnings(rm(is_whole_number))
    suppressWarnings(rm(lat))
    suppressWarnings(rm(long))
    suppressWarnings(rm(new))
    suppressWarnings(rm(rounded_hits))
    suppressWarnings(rm(SampleNumber_raw))
    suppressWarnings(rm(site_notes))
    suppressWarnings(rm(site_notes_1))
    suppressWarnings(rm(site_notes_2))
    suppressWarnings(rm(site_PK))
    suppressWarnings(rm(slope))
    
    ## saving completed files for output
    #output_list[batch_file, 1] <<- batch_file
    #output_list[batch_file, 2] <<- data_file[[batch_file]]

    ## move to next batch file
    batch_file <<- batch_file + 1
    
    
    if (batch_file == length(data_file) + 1) {
      print("**Batch Import Complete**")
    }
  }
}
## end of read import data function --------------------------------------------


## [[ 2nd function ]]
## BATCH IMPORT DATA FUNCTION --------------------------------------------------
## >This function reads the saved excel sheets and parses data depending on tab
##  name or tab info. Parses data differently depending on ServerKey/organization.
##  Sends parsed data to create site function if relevant, otherwise sources to
##  other files (scrips folder) that parse data and sends to relevant insert
##  data function based on ServerKey/organization.
batch_import <<- function(historical_raw_data) {
  ## saving globally
  historical_raw_data <<- historical_raw_data
  
  ## SET KEY DATA --------------------------------------------------------------
  ## Site MetaData by ROW
  
  ## separate key data out by chunks -> alter to find specific keys for batch import
  ## alter the grep "pattern" in quotes to help find correct rows
  
  ## only does this is there is site meta data - formatting to all uppercase to check
  ## if it is the first sheet/tab or it is a specific sheet tab name "Site Metadata",etc...
  SiteCheck_R6_RR <- toupper(active_sheets[x]) == toupper("SiteMetaData")
  ## meta data is on Nested Freq sheet for these specific ones
  SiteCheck_R4_BT <- toupper(active_sheets[x]) == toupper("Nested Frequency Line 1")
  
  ## THIS SECTION IS FOR META-DATA/FOLDER CREATION/SITE CREATION/LOCATORS -->
  if (SiteCheck_R6_RR == TRUE || SiteCheck_R4_BT == TRUE) {
    print(paste0("Reading ", active_sheets[x]))
    print(paste0("Found SiteData info for file ", batch_file, " -> ", active_sheets[x]))
    print(paste0("Identifying keys for ", active_sheets[x]))
    
    ## reset variables for folder schema
    suppressWarnings(list(
      rm(to_create_rd),
      rm(to_create_forest),
      rm(to_create_allotment),
      rm(to_create_pasture),
      rm(pasture),
      rm(allotment),
      rm(forest),
      rm(ranger_district),
      rm(pasture),
      rm(allotment),
      rm(forest),
      rm(ranger_district)
    ))
    
    ## finding meta data ->
    ## (the files in scripts/ run in the global environment, NOT local = T:
    ## create_site() needs the folder names they find, and the belt tabs need
    ## the ground cover values and belt count of the tabs before)
    if (ServerKey == "USFS R6-RR") {
      source("scripts/USFS R6/R6_RR_site_info.R")
    }
    if (ServerKey == "USFS R4-BT") {
      source("scripts/USFS R4/R4_BT_site_info.R")
    }
    if (ServerKey == "NRCS AZ") {
      source("scripts/NRCS AZ/NRCS_AZ_site_info.R")
    }
    
    ## variable manipulation ---->
    ##update to account for QAQC checks for new excel version
    elevation<<- elevation[elevation!="pass-value numeric or left blank"]
    slope<<- slope[slope!="pass-value numeric or left blank"]
    aspect<<- aspect[aspect!="pass-value numeric or left blank"]
    
    
    ## making all values NULL if NA
    if (is.na(aspect) || length(aspect) == 0) {
      aspect <- "NULL"
    }
    if (is.na(slope) || length(slope) == 0) {
      slope <- "NULL"
    }
    if (is.na(elevation) || length(elevation) == 0) {
      elevation <- "NULL"
    }
    ## if lat or long missing -> set to "NULL"
    if (is.na(lat) || is.na(long)) {
      lat <- "NULL"
      long <- "NULL"
    }
    ## End of variable manipulation
    
    ## get rid of problematic characters for site name
    site_name <<- gsub("'", "", site_name, fixed = T)
    site_name <<- gsub("&", "-", site_name, fixed = T)
    
    print(paste0("Inserting data from ", active_sheets[x]," for ",site_name))
    
    ## create site and data event
    Protocol2<- Protocol_2
    ## Protocol2 IS NULL sometimes and gives warning - supressing it cuz I hate it...
    suppressWarnings(create_site(
      ProtocolName = Protocol, ProtocolName_2 = Protocol2, SiteID = site_name,
      Event_Date = event_date, Elevation = elevation, Slope = slope, Aspect = aspect,
      DDLat = lat, DDLong = long, EventNotes = EventNotes, Notes = site_notes
    ))
  }
  
  ## OTHER TABS ---- other than the first and not "site Meta Data" tabs
  ## if not site meta data of on site metadata page
  if (x != 1) {
    
    print(paste0("Moving to/checking ", active_sheets[x]))
    
    ## RR key - nested freq - check protocols as well
    if (ServerKey == "USFS R6-RR" &&
        (Protocol == "USFS R6 Rogue River Standard" || Protocol_2 == "USFS R6 Rogue River Standard")) {
      
      ## inserting freq data
      if (grepl("Belt",active_sheets[x], ignore.case = TRUE)) {
        base::source("scripts/USFS R6/R6_RR_freq.R")
      }
      ## looking for specific LI tab
      if (grepl("LineIntercept",active_sheets[x], ignore.case = TRUE)) {
        base::source("scripts/USFS R6/R6_RR_lineIntercept.R")
      }
      
    }
    
    ## BTNF key
    if (ServerKey == "USFS R4-BT") {
      ## insert freq and ground cover
      base::source("scripts/USFS R4/R4_BT.R")
    }
    
    ## NRCS AZ
    if (ServerKey == "NRCS AZ") {
      ## not done yet...
      base::source("scripts/NRCS AZ/NRCS_AZ.R")
    }
    
    print(paste0("Finished ", active_sheets[x]))
    
  }
  
  ## reset this var
  rm(historical_raw_data)
}
## end of batch import data function -------------------------------------------


## [[ 3rd function ]]
## CREATE SITE FUNCTION --------------------------------------------------------
create_site <<- function(SiteID, Notes, ProtocolName, ProtocolName_2, Event_Date, EventNotes = "NULL", DDLat = "NULL", DDLong = "NULL", IsPrimary = 1, Slope = "NULL", Aspect = "NULL", Elevation = "NULL", DateEstablished = "NULL", SyncKey = import_sync_key(), SyncState = 1, FK_Species_Site = "'SITE_KEY'", FK_Species_SiteStatus = "'SST_ACTIVE'", FK_Species_ElevUnits = "'UNIT_FEET'", FK_Species_Locator = "'LOC_MARKER'", LocatorID = "NULL", L_Description = "NULL", L_Date = "NULL", LocatorElevation = "NULL", L_SyncKey = import_sync_key(), L_SyncState = 1, DateEnd = "NULL", Bailiwick = "NULL", FK_SiteClass = "NULL") {
  ## adding quotes if data present
  if (site_notes != "NULL" || is.na(site_notes) || length(site_notes) == 0) {
    site_notes <- paste0("'", site_notes, "'")
  }
  
  ## extract num from slope/aspect/elevation if has value
  if (Slope != "NULL") {
    digit.slope <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", Slope))) ## keep decimals/sign — the old [^0-9] strip multiplied 3.5 into 35
    Slope <- digit.slope
  }
  if (Aspect != "NULL") {
    digit.aspect <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", Aspect)))
    Aspect <- digit.aspect
  }
  if (Elevation != "NULL") {
    digit.elevation <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", Elevation)))
    Elevation <- digit.elevation
  }
  
  if ((is.na(as.numeric(Aspect))&&Aspect!="NULL")  || (is.na(as.numeric(Slope))&&Slope!="NULL") || (is.na(as.numeric(Elevation))&&Elevation!="NULL"))  {
    print("Error! Aspect, Slope or Elevation contain an unexpected symbol")
    stop("Error! Aspect, Slope or Elevation contain an unexpected symbol")
  }
  
  ## Guid for site pk
  PK_Site <- GUID()
  ## save for another function - siteClassLink
  site_PK <<- PK_Site
  ## insert site sql statement
  insert_site <<- paste0("INSERT INTO Site
           (PK_Site
           ,FK_Species_Site
           ,FK_Species_SiteStatus
           ,FK_Species_ElevUnits
           ,SiteID
           ,Notes
           ,Slope
           ,Aspect
           ,Elevation
           ,DateEstablished
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Site, ",
            ", FK_Species_Site, ",
            ", FK_Species_SiteStatus, ",
            ", FK_Species_ElevUnits, ",
            '", SiteID, "',
            ", site_notes, ",
            ", Slope, ",
            ", Aspect, ",
            ", Elevation, ",
            ", DateEstablished, ",
            ", SyncKey, ",
            ", SyncState, ")")
  
  
  ## insert site into site table - in unassigned bin
  dbExecute(mydb, insert_site)
  
  ## update messages for function
  print(paste0("Site created -> ", site_name))
  
  ## Adding locator is exists - both not NULL
  if (DDLat != "NULL" && DDLong != "NULL") {
    ## Guid for locator pk
    PK_Locator <- GUID()
    
    ## formatting ----
    if (L_Description != "NULL") {
      L_Description <- paste0("'", L_Description, "'")
    }
    if (LocatorID != "NULL") {
      LocatorID <- paste0("'", LocatorID, "'")
    }
    if (L_Date != "NULL") {
      L_Date <- paste0("'", L_Date, "'")
      ## format datetime
      L_Date <- as.character(L_Date)
    }
    ## end formatting ----
    
    insert_loc <- paste0("INSERT INTO Locator
  (PK_Locator
    ,FK_Species_Locator
    ,FK_Site
    ,LocatorID
    ,Description
    ,Date
    ,IsPrimary
    ,DDLat
    ,DDLong
    ,LocatorElevation
    ,SyncKey
    ,SyncState)
  VALUES (", PK_Locator, ",", FK_Species_Locator, ",", PK_Site, ",", LocatorID, ",", L_Description, ",", L_Date, ",", IsPrimary, ",", DDLat, ",", DDLong, ",", LocatorElevation, ",", L_SyncKey, ",", L_SyncState, ")")
    
    ## insert locator into locator table
    dbExecute(mydb, insert_loc)
    
    ## update messages for function
    print(paste0("Locator created -> ", site_name))
  }
  ## End of Locator ------------------------------------------------------------
  
  ## update messages for function
  print(paste0("Creating Folder Schema for Site"))
  
  # ## query site to get PK_Site for insert -->
  # site_check_q<- paste0("Select quote(PK_Site) from Site
  # Where SiteID = '",site_name,"'")
  #
  # ## execute query
  # site_pk<- dbGetQuery(mydb, site_check_q)
  # ## PK_Site for siteClassLink insert
  # site_PK<- site_pk$`quote(PK_Site)`
  
  ## query VGS db to see folders that are there already
  ## (without portal folders, SyncState 0 and 4: a new site is local, and is
  ## moved to its portal folder in VGS 5)
  siteClassCheck <- paste0("Select quote(PK_SiteClass), quote(CK_ParentClass), ClassName from SiteClass
                           where SyncState NOT IN (0, 4)")
  
  folder_check <- dbGetQuery(mydb, siteClassCheck)
  
  ## creating folders up to 4 layered schema, largest folder 1st 'Parent Folder'-->
  ## if it does not have nothing found and exists = then insert/create folder
  
  ## variables to make folder check easier
  to_create_rd <- (!grepl("Nothing found called", ranger_district) && nchar(ranger_district) > 0 &&
                     !grepl(paste0(ranger_district, " was found in the last column, there is nothing to the right of it!"), ranger_district) &&
                     !grepl(paste0(ranger_district, " was found in the last column, there is nothing to the left of it!"), ranger_district))
  
  to_create_forest <- (!grepl("Nothing found called", forest) && nchar(forest) > 0 &&
                         !grepl(paste0(forest, " was found in the last column, there is nothing to the right of it!"), forest) &&
                         !grepl(paste0(forest, " was found in the last column, there is nothing to the left of it!"), forest))
  
  to_create_allotment <- (!grepl("Nothing found called", allotment) && nchar(allotment) > 0 &&
                            !grepl(paste0(allotment, " was found in the last column, there is nothing to the right of it!"), allotment) &&
                            !grepl(paste0(allotment, " was found in the last column, there is nothing to the left of it!"), allotment))
  
  to_create_pasture <- (!grepl("Nothing found called", pasture) && nchar(pasture) > 0 &&
                          !grepl(paste0(pasture, " was found in the last column, there is nothing to the right of it!"), pasture) &&
                          !grepl(paste0(pasture, " was found in the last column, there is nothing to the left of it!"), pasture))
  
  ## formatting names/labels with more info
  ## then if user added already get rid of it and trim white space
  pasture <- paste0(pasture, " Pasture")
  pasture <- str_to_title(pasture)
  pasture <- gsub("(Pasture).*\\1", "\\1", pasture)
  pasture <- trimws(pasture)
  
  allotment <- paste0(allotment, " Allotment")
  allotment <- str_to_title(allotment)
  allotment <- gsub("(Allotment).*\\1", "\\1", allotment)
  allotment <- trimws(allotment)
  
  ranger_district <- paste0(ranger_district, " Ranger District")
  ranger_district <- str_to_title(ranger_district)
  ranger_district <- gsub("(Ranger District).*\\1", "\\1", ranger_district)
  ranger_district <- trimws(ranger_district)
  
  forest <- paste0(forest, " National Forest")
  forest <- str_to_title(forest)
  forest <- gsub("(National Forest).*\\1", "\\1", forest)
  forest <- trimws(forest)
  
  ## get rid of problematic characters for SQL
  pasture <- gsub("'", "", pasture, fixed = T)
  pasture <- gsub("&", "-", pasture, fixed = T)
  
  allotment <- gsub("'", "", allotment, fixed = T)
  allotment <- gsub("&", "-", allotment, fixed = T)
  
  ranger_district <- gsub("'", "", ranger_district, fixed = T)
  ranger_district <- gsub("&", "-", ranger_district, fixed = T)
  
  forest <- gsub("'", "", forest, fixed = T)
  forest <- gsub("&", "-", forest, fixed = T)
  
  
  ## creates folder under "local" folder - Default to Local
  parent <- paste0("X'11111111111111111111111111111111'")
  
  ## FOREST --------------------------------------------------------------------
  ## if value exists
  if (to_create_forest == TRUE) {
    ## check if folder exits already
    check <- folder_check %>%
      filter(ClassName == paste0(forest))
    ## if it does not exist - then create
    if (nrow(check) == 0) {
      ## update messages for function
      print(paste0("Creating Forest Folder"))
      create_schema(ClassName = paste0("'", forest, "'"), CK_ParentClass = parent, SitePK = "NULL")
    } ## if exists then leave as it...
  } else {
    (print(paste0("Forest Folder Already Exists")))
  }
  ## if blank
  if (to_create_forest == FALSE) {
    forest <- "Unknown Forest"
    ## only create if does not exist (a second one stopped the import)
    if (!(forest %in% folder_check$ClassName)) {
      ## update messages for function
      print(paste0("Creating Unknown Forest Folder"))
      create_schema(ClassName = paste0("'", forest, "'"), CK_ParentClass = parent, SitePK = "NULL")
    }
  }
  ## END OF FOREST -------------------------------------------------------------
  
  ## query db for new siteClass folders
  folder_check <- dbGetQuery(mydb, siteClassCheck)
  
  ## filter to parent
  check_forest <- folder_check %>%
    filter(ClassName == paste0(forest)) %>%
    ## more folders with this name: use the one in the "local" folder, else the first
    arrange(`quote(CK_ParentClass)` != "X'11111111111111111111111111111111'") %>%
    slice(1)
  ## assign parent to current folder
  parent <- check_forest$`quote(PK_SiteClass)`
  
  ## RANGER DISTRICT------------------------------------------------------------
  ## if value exists (TRUE)
  if (to_create_rd == TRUE) {
    ## check if folder exits
    check <- folder_check %>%
      filter(ClassName == paste0(ranger_district))
    ## filter parent has correct parent folder (ranger district)
    check_2 <- check %>%
      filter(`quote(CK_ParentClass)` == check_forest$`quote(PK_SiteClass)`)
    ## if it does not exist - then create
    if (nrow(check_2) == 0) {
      ## update messages for function
      print(paste0("Creating RD Folder"))
      create_schema(ClassName = paste0("'", ranger_district, "'"), CK_ParentClass = parent, SitePK = "NULL")
    } else {
      (print(paste0("RD Folder Already Exists")))
    }
  }
  
  ## if blank
  if (to_create_rd == FALSE) {
    ## check if folder exits
    forest <- "Unknown RD"
    ## check if folder exits
    check_u <- folder_check %>%
      filter(ClassName == paste0(ranger_district))
    ## filter parent has correct parent folder (ranger district)
    check_u2 <- check_u %>%
      filter(`quote(CK_ParentClass)` == check_forest$`quote(PK_SiteClass)`)
    ## only create if does not exist
    if (nrow(check_u2) == 0) {
      ## update messages for function
      print(paste0("Creating Unknown RD Folder"))
      create_schema(ClassName = paste0("'", ranger_district, "'"), CK_ParentClass = parent, SitePK = "NULL")
    }
  }
  ## END OF RANGER DISTRICT ----------------------------------------------------
  
  ## query db for new siteClass folders
  folder_check <- dbGetQuery(mydb, siteClassCheck)
  ## parent
  check_f <- folder_check %>%
    filter(ClassName == paste0(ranger_district))
  ## filter parent has correct parent folder (ranger district)
  check_f2 <- check_f %>%
    filter(`quote(CK_ParentClass)` == check_forest$`quote(PK_SiteClass)`)
  
  ## assign parent to current folder
  parent <- check_f2$`quote(PK_SiteClass)`
  
  # if (test_mode == "allotment") {
  #   #check_rd<<- check_rd
  #   parent<<- parent
  #   check<<- check
  #   forest<<- forest
  #   allotment<<- allotment
  #   folder_check<<- folder_check
  #   stop("check allotment site insert...")
  # }
  
  
  ## ALLOTMENT -----------------------------------------------------------------
  ## allotment if value
  if (to_create_allotment == TRUE) {
    ## check if folder exits already
    check <- folder_check %>%
      filter(ClassName == paste0(allotment))
    ## now check if there is a folder, it has the same parent/filter to correct one
    check_2 <- check %>%
      filter(`quote(CK_ParentClass)` == check_f2$`quote(PK_SiteClass)`)
    ## if it does not exist - then create
    if (nrow(check_2) == 0) {
      ## update messages for function
      print(paste0("Creating Allotment Folder"))
      create_schema(ClassName = paste0("'", allotment, "'"), CK_ParentClass = parent, SitePK = "NULL")
    } else {
      (print(paste0("Allotment Folder Already Exists")))
    }
  }
  ## allotment if blank
  if (to_create_allotment == FALSE) {
    allotment <- "Unknown Allotment"
    ## check if folder exits already
    check_u <- folder_check %>%
      filter(ClassName == paste0(allotment))
    ## now check if there is a folder, it has the same parent/filter to correct one
    check_u2 <- check_u %>%
      filter(`quote(CK_ParentClass)` == check_f2$`quote(PK_SiteClass)`)
    ## only create if does not exist
    if (nrow(check_u2) == 0) {
      ## update messages for function
      print(paste0("Creating Unknown Allotment Folder"))
      create_schema(ClassName = paste0("'", allotment, "'"), CK_ParentClass = parent, SitePK = "NULL")
    }
  }
  ## END OF ALLOTMENT ----------------------------------------------------------
  
  ## query db for new siteClass folders
  folder_check <- dbGetQuery(mydb, siteClassCheck)
  ## filter to parent
  check <- folder_check %>%
    filter(ClassName == paste0(allotment))
  ## filter parent has correct parent folder (allotment)
  check_2 <- check %>%
    filter(`quote(CK_ParentClass)` == check_f2$`quote(PK_SiteClass)`)
  
  ## assign parent to current folder
  parent <- check_2$`quote(PK_SiteClass)`
  
  # if (test_mode == "pasture") {
  #   #check_rd<<- check_rd
  #   parent<<- parent
  #   check<<- check
  #   forest<<- forest
  #   allotment<<- allotment
  #   ranger_district<<- ranger_district
  #   folder_check<<- folder_check
  #   stop("check pasture site insert...")
  # }
  
  ## PASTURE -------------------------------------------------------------------
  ## pasture if value
  if (to_create_pasture == TRUE) {
    ## check if folder exits already
    check <- folder_check %>%
      filter(ClassName == paste0(pasture))
    ## check if parent PK matches parent of current folder
    check_2 <- check %>%
      filter(`quote(CK_ParentClass)` == check_2$`quote(PK_SiteClass)`)
    ## if it does not exist - then create
    if (nrow(check_2) == 0) {
      ## update messages for function
      print(paste0("Creating Pasture Folder and placing site"))
      create_schema(ClassName = paste0("'", pasture, "'"), CK_ParentClass = parent, SitePK = site_PK, PK_SiteClass = check_2$`quote(PK_SiteClass)`)
      ## if parent folder exists already, still need to put if correct folder
    } else {
      print(paste0("Pasture Folder Already Exists"))
      print(paste0("Placing Site in Folder"))
      update_schema(SitePK = site_PK, PK_SiteClass = check_2$`quote(PK_SiteClass)`)
    }
  }
  ## pasture if blank
  if (to_create_pasture == FALSE) {
    pasture <- "Unknown Pasture"
    check_u <- folder_check %>%
      filter(ClassName == paste0(pasture))
    ## check if parent PK matches parent of current folder
    check_u2 <- check_u %>%
      filter(`quote(CK_ParentClass)` == check_2$`quote(PK_SiteClass)`)
    ## if it does not exist - then create
    if (nrow(check_u2) == 0) {
      ## update messages for function
      print(paste0("Creating Unkown Pasture Folder and placing site"))
      create_schema(ClassName = paste0("'", pasture, "'"), CK_ParentClass = parent, SitePK = site_PK, PK_SiteClass = check_u2$`quote(PK_SiteClass)`)
      ## if parent folder exists already, still need to put if correct folder
    } else {
      print(paste0("Placing Site in Folder"))
      update_schema(SitePK = site_PK, PK_SiteClass = check_u2$`quote(PK_SiteClass)`)
    }
  }
  ## END OF PASTURE ------------------------------------------------------------
  ## end of folder creation
  
  print("Finding Protocol in .db")
  ## Protocols Section
  ## inserting protocol 1 -->
  
  PK_Protocol <- GUID()
  print(paste0("Making ", ProtocolName, " for - ", PK_Protocol))
  
  ## query to get correct FK_Type_Protocol from typelist by looking for ProtocolName
  find_protocol <- paste0("Select quote(PK_Type), Attributes from typelist
                          where ListItem LIKE'%", ProtocolName, "%'")
  
  TypeList_info <- DBI::dbGetQuery(mydb, find_protocol)
  
  FK_Type_Protocol <- TypeList_info$`quote(PK_Type)`
  FK_Type_Protocol <- tolower(FK_Type_Protocol)
  
  if (length(FK_Type_Protocol) == 0) {
    shinyalert("Missing Protocol!", paste0("Import protocol ", ProtocolName, " into VGS first and try again"),
               type = "error", immediate = T
    )
    Sys.sleep(5)
  }
  
  ## check if found protocol - boots out of VGS
  ## print message
  if (length(FK_Type_Protocol) == 0) print(paste0(ProtocolName, " not in VGS -> import protocol first"))
  ## stop app
  if (length(FK_Type_Protocol) == 0) stop(paste0(ProtocolName, " not in VGS -> import protocol first"))
  
  Attributes_raw <- TypeList_info$Attributes
  
  ## variable manipulation -----------------------------------------------------
  if (EventNotes != "NULL") {
    EventNotes <- paste0("'", EventNotes, "'")
  }
  if (DateEnd != "NULL") {
    DateEnd <- paste0("'", DateEnd, "'")
  }
  if (Bailiwick != "NULL") {
    Bailiwick <- paste0("'", Bailiwick, "'")
  }
  if (FK_SiteClass != "NULL") {
    FK_SiteClass <- paste0("'", FK_SiteClass, "'")
  }
  ## End of variable manipulation
  
  # print("")
  
  insert_protocol <- paste0("INSERT INTO Protocol
  (PK_Protocol
    ,FK_Type_Protocol
    ,Bailiwick
    ,ProtocolName
    ,Date
    ,DateEnd
    ,Notes
    ,SyncKey
    ,SyncState)
  VALUES
  (", PK_Protocol, ",", FK_Type_Protocol, ",", Bailiwick, ",'", ProtocolName, "','", Event_Date, "',", DateEnd, ",", EventNotes, ",", SyncKey, ",", SyncState, ")")
  
  ## log statment
  print(paste0("insert protocol"))
  
  # if (test_mode == "protocol") {
  #   insert_protocol<<-insert_protocol
  #   sink()
  #   closeAllConnections()
  #   print(insert_protocol)
  #   stop("stop here to review")
  # }
  
  ## insert protocol into protocol table
  dbExecute(mydb, insert_protocol)
  
  ## update messages for function
  print(paste0("Creating Protocol Event for ", Event_Date))
  
  ## then create EventGroups and Events-----------------------------------------
  ## need attributes from typelist -> query from protocol insert
  match_formIDs <- gregexpr("\\bFormID\\b", Attributes_raw) # \\b is word boundary
  match_groupNames <- gregexpr("\\bFormName\\b", Attributes_raw)
  match_attributes <- gregexpr("\\bFormAttributesXML\\b", Attributes_raw)
  match_FK_Type_EventGroups <- gregexpr("\\bFK_Type_EventGroup\\b", Attributes_raw)
  match_displayOrders <- gregexpr("\\bDisplayOrder\\b", Attributes_raw)
  # match_isActive<- gregexpr("\\bIsActive\\b", Attributes_raw)
  ## clearing all_forms variable if exists
  suppressWarnings(rm(all_formIDs))
  suppressWarnings(rm(all_groupNames))
  suppressWarnings(rm(all_attributes))
  suppressWarnings(rm(all_FK_Type_EventGroups))
  suppressWarnings(rm(all_displayOrders))
  suppressWarnings(rm(PK_EventGroup_GUIDS))
  ## lists to store variables of attributes
  all_formIDs <- list()
  all_groupNames <- list()
  all_attributes <- list()
  all_FK_Type_EventGroups <- list()
  all_displayOrders <- list()
  PK_EventGroup_GUIDS <- list()
  # all_isActive<- list()
  
  i <- 1
  while (i < length(match_formIDs[[1]]) + 1) {
    all_formIDs[i] <- substr(Attributes_raw, match_formIDs[[1]][i] + 7, match_formIDs[[1]][i + 1] - 3)
    all_groupNames[i] <- paste0("'", substr(Attributes_raw, match_groupNames[[1]][i] + 9, match_groupNames[[1]][i + 1] - 3), "'")
    all_attributes[i] <- paste0("'", substr(Attributes_raw, match_attributes[[1]][i] + 18, match_attributes[[1]][i + 1] - 3), "'")
    all_FK_Type_EventGroups[i] <- substr(Attributes_raw, match_FK_Type_EventGroups[[1]][i] + 19, match_FK_Type_EventGroups[[1]][i + 1] - 3)
    all_displayOrders[i] <- as.numeric(substr(Attributes_raw, match_displayOrders[[1]][i] + 13, match_displayOrders[[1]][i + 1] - 3))
    # all_isActive[i]<- substr(Attributes_raw, match_isActive[[1]][i]+9, match_isActive[[1]][i+1]-3)
    ## formatting xlm -->
    all_attributes[i] <- gsub("&lt;", "<", all_attributes[i], fixed = T)
    all_attributes[i] <- gsub("&gt;", ">", all_attributes[i], fixed = T)
    all_attributes[i] <- gsub("[\r\n]", "", all_attributes[i], fixed = T)
    all_attributes[i] <- gsub("amp;", "", all_attributes[i], fixed = T)
    all_attributes[i] <- gsub("'", "", all_attributes[i], fixed = T)
    
    # all_groupNames[i] <- gsub("&lt;", "<", all_groupNames[i], fixed = T)
    # all_groupNames[i] <- gsub("&gt;", ">", all_groupNames[i], fixed = T)
    # all_groupNames[i] <- gsub("[\r\n]", "", all_groupNames[i], fixed = T)
    all_groupNames[i] <- gsub("amp;", "", all_groupNames[i], fixed = T)
    # all_groupNames[i] <- gsub("'", "", all_groupNames[i], fixed = T)
    
    
    ## query for protocol correct guid for PK_Protocol
    protocol_check <- paste0("Select quote(PK_Protocol) from Protocol
           where PK_Protocol = ", PK_Protocol)
    
    protocol_pk_check <- dbGetQuery(mydb, protocol_check)
    protocol_pk_check <- tolower(protocol_pk_check)
    substr(protocol_pk_check, 2, 2) <- toupper(substr(protocol_pk_check, 2, 2))
    
    ## GUIDS in attributes are the wrong format ->
    # PK_Protocol=paste0("X'1c988e6a3dea4741b8065235a92b00b0'")
    if (i %% 2 == 1) { ## if i is odd insert data (the old hardcoded 1..25 list silently truncated protocols at 13 event groups)

      PK_EventGroup_GUIDS[i] <- GUID()

      insert_eventGroup <- paste0("INSERT INTO EventGroup
           (PK_EventGroup
           ,FK_Type_EventGroup
           ,FK_Protocol
           ,Attributes
           ,GroupName
           ,DisplayOrder
           ,DefaultFormID
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_EventGroup_GUIDS[[i]], ",", Hex(all_FK_Type_EventGroups[[i]]), ",", protocol_pk_check[[1]], ",'", all_attributes[[i]], "',", all_groupNames[[i]], ",", all_displayOrders[[i]], ",", Hex(all_formIDs[[i]]), ",", SyncKey, ",", SyncState, ")")
      
      ## log statment
      print(paste0("insert event group to protocol"))
      
      # if (test_mode == "eventG") {
      #   insert_eventGroup<<-insert_eventGroup
      #   sink()
      #   closeAllConnections()
      #   print(insert_eventGroup)
      #   stop("stop here to review")
      # }
      
      ## insert eventGroups into eventGroup table
      dbExecute(mydb, insert_eventGroup)
    }
    i <- i + 2
  }
  ## End of EventGroups
  
  ## Insert Events in each EventGroup/Events -----------------------------------
  ## need attributes from typelist -> query from protocol insert
  match_ParentFormIDs <- gregexpr("\\bParentFormID\\b", Attributes_raw)
  match_EventAttributes <- gregexpr("\\bEventAttributesXML\\b", Attributes_raw)
  match_FK_Type_Events <- gregexpr("\\FK_Type_Event\\b", Attributes_raw)
  match_PageNumbers <- gregexpr("\\PageNumber\\b", Attributes_raw)
  match_EntryOrders <- gregexpr("\\EntryOrder\\b", Attributes_raw)
  match_EventNames <- gregexpr("\\EventName\\b", Attributes_raw)
  match_DefaultEventIDs <- gregexpr("\\DefaultEventID\\b", Attributes_raw)
  ## prepping list - removing if exists
  suppressWarnings(rm(all_ParentformIDs))
  suppressWarnings(rm(all_EventAttributes))
  suppressWarnings(rm(all_FK_Type_Events))
  suppressWarnings(rm(all_PageNumbers))
  suppressWarnings(rm(all_EntryOrders))
  suppressWarnings(rm(all_EventNames))
  suppressWarnings(rm(all_DefaultEventIDs))
  ## lists to store variables of attributes
  all_ParentformIDs <- list()
  all_EventAttributes <- list()
  all_FK_Type_Events <- list()
  all_PageNumbers <- list()
  all_EntryOrders <- list()
  all_EventNames <- list()
  all_DefaultEventIDs <- list()
  
  i <- 1
  while (i < length(match_ParentFormIDs[[1]]) + 1) {
    all_EventAttributes[i] <- paste0("'", substr(Attributes_raw, match_EventAttributes[[1]][i] + 19, match_EventAttributes[[1]][i + 1] - 3), "'")
    all_FK_Type_Events[i] <- substr(Attributes_raw, match_FK_Type_Events[[1]][i] + 14, match_FK_Type_Events[[1]][i + 1] - 3)
    all_ParentformIDs[i] <- substr(Attributes_raw, match_ParentFormIDs[[1]][i] + 13, match_ParentFormIDs[[1]][i + 1] - 3)
    all_PageNumbers[i] <- substr(Attributes_raw, match_PageNumbers[[1]][i] + 11, match_PageNumbers[[1]][i + 1] - 3)
    all_EntryOrders[i] <- substr(Attributes_raw, match_EntryOrders[[1]][i] + 11, match_EntryOrders[[1]][i + 1] - 3)
    all_EventNames[i] <- paste0("'", substr(Attributes_raw, match_EventNames[[1]][i] + 10, match_EventNames[[1]][i + 1] - 3), "'")
    all_DefaultEventIDs[i] <- substr(Attributes_raw, match_DefaultEventIDs[[1]][i] + 15, match_DefaultEventIDs[[1]][i + 1] - 3)
    ## formatting xlm
    all_EventAttributes[i] <- gsub("&lt;", "<", all_EventAttributes[i], fixed = T)
    all_EventAttributes[i] <- gsub("&gt;", ">", all_EventAttributes[i], fixed = T)
    all_EventAttributes[i] <- gsub("[\r\n]", "", all_EventAttributes[i], fixed = T)
    all_EventAttributes[i] <- gsub("amp;", "", all_EventAttributes[i], fixed = T)
    all_EventAttributes[i] <- gsub("'", "", all_EventAttributes[i], fixed = T)
    
    # all_EventNames[i] <- gsub("&lt;", "<", all_EventNames[i], fixed = T)
    # all_EventNames[i] <- gsub("&gt;", ">", all_EventNames[i], fixed = T)
    # all_EventNames[i] <- gsub("[\r\n]", "", all_EventNames[i], fixed = T)
    # all_EventNames[i] <- gsub("amp;", "", all_EventNames[i], fixed = T)
    # all_EventNames[i] <- gsub("'", "", all_EventNames[i], fixed = T)
    
    i <- i + 2
  }
  
  ## KEYED map FormID -> PK_EventGroup, built from the GROUP loop itself.
  ## (The old positional bind_cols of two unique() lists attached events to
  ## the wrong EventGroup whenever the template ordered events differently
  ## than groups, and crashed outright on unequal counts.)
  eg_idx <- which(!sapply(PK_EventGroup_GUIDS, is.null))
  eventGroup_match <- data.frame(
    PK_EG = unlist(PK_EventGroup_GUIDS[eg_idx]),
    Parent_Guid = unlist(all_formIDs[eg_idx]),
    stringsAsFactors = FALSE)

  ## after inserting site -> query .db
  ## retrieve PK value ---
  site_check <- paste0("Select quote(PK_site) from site
                        where PK_Site = ", PK_Site)
  site_pk_check <- dbGetQuery(mydb, site_check)
  site_pk_check <- tolower(site_pk_check)
  substr(site_pk_check, 2, 2) <- toupper(substr(site_pk_check, 2, 2))


  i <- 1
  while (i < length(all_ParentformIDs) + 1) {
    if (i %% 2 == 1) { ## if i is odd insert data (no more hardcoded 1..25 cap)

      PK_Event <- GUID()

      ## Look in attributes to see what Form is above the event to get correct PK_EventGroup GUID
      ## ParentFormID tells which EventGroup they belong in (exact match, not grep)
      find_position <- which(eventGroup_match$Parent_Guid == all_ParentformIDs[[i]])
      if (length(find_position) != 1) {
        stop(paste0("Event ", i, " (", all_EventNames[[i]], ") matched ",
                    length(find_position), " EventGroups by ParentFormID — ",
                    "template attributes are inconsistent; import rolled back."))
      }
      FK_EventGroup <- eventGroup_match$PK_EG[find_position]
      
      ## query for protocol correct guid - PK_EventGroup
      eventG_check <- paste0("Select quote(PK_EventGroup) from EventGroup
                        where PK_EventGroup = ", FK_EventGroup)
      eventG_pk_check <- dbGetQuery(mydb, eventG_check)
      eventG_pk_check <- tolower(eventG_pk_check)
      substr(eventG_pk_check, 2, 2) <- toupper(substr(eventG_pk_check, 2, 2))
      
      insert_events <- paste0("INSERT INTO Event
         (PK_Event
         ,FK_Type_Event
         ,FK_Site
         ,FK_SiteClass
         ,FK_EventGroup
         ,EventName
         ,Attributes
         ,PageNumber
         ,EntryOrder
         ,DefaultEventID
         ,SyncKey
         ,SyncState)
   VALUES
         (", PK_Event, ",", Hex(all_FK_Type_Events[i]), ",", site_pk_check[[1]], ",", FK_SiteClass, ",", eventG_pk_check[[1]], ",", all_EventNames[i], ",'", all_EventAttributes[i], "',", all_PageNumbers[i], ",", all_EntryOrders[i], ",", Hex(all_DefaultEventIDs[i]), ",", SyncKey, ",", SyncState, ")")
      
      ## log statment
      print(paste0("insert event to event group"))
      
      # if (test_mode == "events") {
      #   insert_events<<-insert_events
      #   sink()
      #   closeAllConnections()
      #   print(insert_eventGroup)
      #   stop("stop here to review")
      # }
      
      ## insert eventGroups into eventGroup table
      dbExecute(mydb, insert_events)
    }
    i <- i + 2
  }
  ## End of Events -------------------------------------------------------------
  
  
  ## update messages for function
  print(paste0("EventGroups and Events attached to ", ProtocolName))
  ## End of protocol 1
  
  ## inserting protocol, eventgroup, and events - 2 -->
  ## insert another protocol if needed (Example, RR needs Tally & Nested Freq)
  if (Protocol_2 != "NULL") {
    ## repeat as above with new protocol
    PK_Protocol_2 <- GUID()
    print(paste0("Making ", ProtocolName_2, " for - ", PK_Protocol_2))
    ## query to get correct FK_Type_Protocol from typelist by looking for ProtocolName
    find_protocol_2 <- paste0("Select quote(PK_Type), Attributes from typelist
                          where ListItem LIKE'%", ProtocolName_2, "%'")
    
    TypeList_info <- DBI::dbGetQuery(mydb, find_protocol_2)
    
    FK_Type_Protocol <- TypeList_info$`quote(PK_Type)`
    
    if (length(FK_Type_Protocol) == 0) {
      shinyalert("Missing Protocol!", paste0("Import protocol ", ProtocolName_2, " into VGS first and try again"),
                 type = "error", immediate = T
      )
      Sys.sleep(5)
    }
    
    ## check if found protocol
    if (length(FK_Type_Protocol) == 0) print(paste0(ProtocolName_2, " not in VGS -> import first"))
    if (length(FK_Type_Protocol) == 0) stop(paste0(ProtocolName_2, " not in VGS -> import first"))
    
    Attributes_raw <- TypeList_info$Attributes
    
    ## 2nd protocol set same values as 1st
    ## variable manipulation -----------------------------------------------------
    # if (EventNotes !="NULL") {
    #   EventNotes <- paste0("'",EventNotes,"'")
    # }
    # if (DateEnd !="NULL") {
    #   DateEnd <- paste0("'",DateEnd,"'")
    # }
    # if (Bailiwick !="NULL") {
    #   Bailiwick <- paste0("'",Bailiwick,"'")
    # }
    # if (FK_SiteClass !="NULL") {
    #   FK_SiteClass <- paste0("'",FK_SiteClass,"'")
    # }
    ## End of variable manipulation ----
    
    insert_protocol_2 <- paste0("INSERT INTO Protocol
  (PK_Protocol
    ,FK_Type_Protocol
    ,Bailiwick
    ,ProtocolName
    ,Date
    ,DateEnd
    ,Notes
    ,SyncKey
    ,SyncState)
  VALUES
  (", PK_Protocol_2, ",", FK_Type_Protocol, ",", Bailiwick, ",'", ProtocolName_2, "','", Event_Date, "',", DateEnd, ",", EventNotes, ",", SyncKey, ",", SyncState, ")")
    
    ## log statment
    print(paste0("insert protocol"))
    
    # if (test_mode == "protocol_2") {
    #   insert_protocol_2<<-insert_protocol_2
    #   sink()
    #   closeAllConnections()
    #   print(insert_protocol_2)
    #   stop("stop here to review")
    # }
    
    ## insert protocol into protocol table
    dbExecute(mydb, insert_protocol_2)
    
    ## update messages for function
    print(paste0("Creating Protocol Event for ", Event_Date))
    
    ## then create EventGroups ---------------------------------------------------
    ## need attributes from typelist -> query from protocol insert
    match_formIDs <- gregexpr("\\bFormID\\b", Attributes_raw) # \\b is word boundary
    match_groupNames <- gregexpr("\\bFormName\\b", Attributes_raw)
    match_attributes <- gregexpr("\\bFormAttributesXML\\b", Attributes_raw)
    match_FK_Type_EventGroups <- gregexpr("\\bFK_Type_EventGroup\\b", Attributes_raw)
    match_displayOrders <- gregexpr("\\bDisplayOrder\\b", Attributes_raw)
    # match_isActive<- gregexpr("\\bIsActive\\b", Attributes_raw)
    ## clearing all_forms variable if exists
    suppressWarnings(rm(all_formIDs))
    suppressWarnings(rm(all_groupNames))
    suppressWarnings(rm(all_attributes))
    suppressWarnings(rm(all_FK_Type_EventGroups))
    suppressWarnings(rm(all_displayOrders))
    suppressWarnings(rm(PK_EventGroup_GUIDS))
    ## lists to store variables of attributes
    all_formIDs <- list()
    all_groupNames <- list()
    all_attributes <- list()
    all_FK_Type_EventGroups <- list()
    all_displayOrders <- list()
    PK_EventGroup_GUIDS <- list()
    # all_isActive<- list()
    
    i <- 1
    while (i < length(match_formIDs[[1]]) + 1) {
      all_formIDs[i] <- substr(Attributes_raw, match_formIDs[[1]][i] + 7, match_formIDs[[1]][i + 1] - 3)
      all_groupNames[i] <- paste0("'", substr(Attributes_raw, match_groupNames[[1]][i] + 9, match_groupNames[[1]][i + 1] - 3), "'")
      all_attributes[i] <- paste0("'", substr(Attributes_raw, match_attributes[[1]][i] + 18, match_attributes[[1]][i + 1] - 3), "'")
      all_FK_Type_EventGroups[i] <- substr(Attributes_raw, match_FK_Type_EventGroups[[1]][i] + 19, match_FK_Type_EventGroups[[1]][i + 1] - 3)
      all_displayOrders[i] <- as.numeric(substr(Attributes_raw, match_displayOrders[[1]][i] + 13, match_displayOrders[[1]][i + 1] - 3))
      # all_isActive[i]<- substr(Attributes_raw, match_isActive[[1]][i]+9, match_isActive[[1]][i+1]-3)
      ## formatting xlm -->
      all_attributes[i] <- gsub("&lt;", "<", all_attributes[i], fixed = T)
      all_attributes[i] <- gsub("&gt;", ">", all_attributes[i], fixed = T)
      all_attributes[i] <- gsub("[\r\n]", "", all_attributes[i], fixed = T)
      all_attributes[i] <- gsub("amp;", "", all_attributes[i], fixed = T)
      all_attributes[i] <- gsub("'", "", all_attributes[i], fixed = T)
      
      # all_groupNames[i] <- gsub("&lt;", "<", all_groupNames[i], fixed = T)
      # all_groupNames[i] <- gsub("&gt;", ">", all_groupNames[i], fixed = T)
      # all_groupNames[i] <- gsub("[\r\n]", "", all_groupNames[i], fixed = T)
      all_groupNames[i] <- gsub("amp;", "", all_groupNames[i], fixed = T)
      # all_groupNames[i] <- gsub("'", "", all_groupNames[i], fixed = T)
      
      ## query for protocol correct guid for PK_Protocol
      protocol_check_2 <- paste0("Select quote(PK_Protocol) from Protocol
           where PK_Protocol = ", PK_Protocol_2)
      
      protocol_pk_check_2 <- dbGetQuery(mydb, protocol_check_2)
      protocol_pk_check_2 <- tolower(protocol_pk_check_2)
      substr(protocol_pk_check_2, 2, 2) <- toupper(substr(protocol_pk_check_2, 2, 2))
      
      ## GUIDS in attributes are the wrong format ->
      # PK_Protocol=paste0("X'1c988e6a3dea4741b8065235a92b00b0'")
      if (i %% 2 == 1) { ## if i is odd insert data (no more hardcoded 1..25 cap)

        PK_EventGroup_GUIDS[i] <- GUID()
        
        insert_eventGroup <- paste0("INSERT INTO EventGroup
           (PK_EventGroup
           ,FK_Type_EventGroup
           ,FK_Protocol
           ,Attributes
           ,GroupName
           ,DisplayOrder
           ,DefaultFormID
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_EventGroup_GUIDS[[i]], ",", Hex(all_FK_Type_EventGroups[[i]]), ",", protocol_pk_check_2[[1]], ",'", all_attributes[[i]], "',", all_groupNames[[i]], ",", all_displayOrders[[i]], ",", Hex(all_formIDs[[i]]), ",", SyncKey, ",", SyncState, ")")
        
        ## log statment
        print(paste0("insert event group to protocol"))
        
        ## insert eventGroups into eventGroup table
        dbExecute(mydb, insert_eventGroup)
      }
      i <- i + 2
    }
    ## End of EventGroups --------------------------------------------------------
    
    ## Insert Events in each EventGroup ------------------------------------------
    ## need attributes from typelist -> query from protocol insert
    match_ParentFormIDs <- gregexpr("\\bParentFormID\\b", Attributes_raw)
    match_EventAttributes <- gregexpr("\\bEventAttributesXML\\b", Attributes_raw)
    match_FK_Type_Events <- gregexpr("\\FK_Type_Event\\b", Attributes_raw)
    match_PageNumbers <- gregexpr("\\PageNumber\\b", Attributes_raw)
    match_EntryOrders <- gregexpr("\\EntryOrder\\b", Attributes_raw)
    match_EventNames <- gregexpr("\\EventName\\b", Attributes_raw)
    match_DefaultEventIDs <- gregexpr("\\DefaultEventID\\b", Attributes_raw)
    ## prepping list - removing if exists
    suppressWarnings(rm(all_ParentformIDs))
    suppressWarnings(rm(all_EventAttributes))
    suppressWarnings(rm(all_FK_Type_Events))
    suppressWarnings(rm(all_PageNumbers))
    suppressWarnings(rm(all_EntryOrders))
    suppressWarnings(rm(all_EventNames))
    suppressWarnings(rm(all_DefaultEventIDs))
    ## lists to store variables of attributes
    all_ParentformIDs <- list()
    all_EventAttributes <- list()
    all_FK_Type_Events <- list()
    all_PageNumbers <- list()
    all_EntryOrders <- list()
    all_EventNames <- list()
    all_DefaultEventIDs <- list()
    
    i <- 1
    while (i < length(match_ParentFormIDs[[1]]) + 1) {
      all_EventAttributes[i] <- paste0("'", substr(Attributes_raw, match_EventAttributes[[1]][i] + 19, match_EventAttributes[[1]][i + 1] - 3), "'")
      all_FK_Type_Events[i] <- substr(Attributes_raw, match_FK_Type_Events[[1]][i] + 14, match_FK_Type_Events[[1]][i + 1] - 3)
      all_ParentformIDs[i] <- substr(Attributes_raw, match_ParentFormIDs[[1]][i] + 13, match_ParentFormIDs[[1]][i + 1] - 3)
      all_PageNumbers[i] <- substr(Attributes_raw, match_PageNumbers[[1]][i] + 11, match_PageNumbers[[1]][i + 1] - 3)
      all_EntryOrders[i] <- substr(Attributes_raw, match_EntryOrders[[1]][i] + 11, match_EntryOrders[[1]][i + 1] - 3)
      all_EventNames[i] <- paste0("'", substr(Attributes_raw, match_EventNames[[1]][i] + 10, match_EventNames[[1]][i + 1] - 3), "'")
      all_DefaultEventIDs[i] <- substr(Attributes_raw, match_DefaultEventIDs[[1]][i] + 15, match_DefaultEventIDs[[1]][i + 1] - 3)
      ## formatting xlm
      all_EventAttributes[i] <- gsub("&lt;", "<", all_EventAttributes[i], fixed = T)
      all_EventAttributes[i] <- gsub("&gt;", ">", all_EventAttributes[i], fixed = T)
      all_EventAttributes[i] <- gsub("[\r\n]", "", all_EventAttributes[i], fixed = T)
      all_EventAttributes[i] <- gsub("amp;", "", all_EventAttributes[i], fixed = T)
      all_EventAttributes[i] <- gsub("'", "", all_EventAttributes[i], fixed = T)
      
      # all_EventNames[i] <- gsub("&lt;", "<", all_EventNames[i], fixed = T)
      # all_EventNames[i] <- gsub("&gt;", ">", all_EventNames[i], fixed = T)
      # all_EventNames[i] <- gsub("[\r\n]", "", all_EventNames[i], fixed = T)
      # all_EventNames[i] <- gsub("amp;", "", all_EventNames[i], fixed = T)
      # all_EventNames[i] <- gsub("'", "", all_EventNames[i], fixed = T)
      
      i <- i + 2
    }
    
    ## KEYED map FormID -> PK_EventGroup from the group loop (see protocol 1:
    ## the positional bind_cols pairing mis-attached events on reordering)
    eg_idx <- which(!sapply(PK_EventGroup_GUIDS, is.null))
    eventGroup_match <- data.frame(
      PK_EG = unlist(PK_EventGroup_GUIDS[eg_idx]),
      Parent_Guid = unlist(all_formIDs[eg_idx]),
      stringsAsFactors = FALSE)

    ## after inserting site -> query .db
    ## retrieve PK value ---
    site_check <- paste0("Select quote(PK_site) from site
                        where PK_Site = ", PK_Site)
    site_pk_check <- dbGetQuery(mydb, site_check)
    site_pk_check <- tolower(site_pk_check)
    substr(site_pk_check, 2, 2) <- toupper(substr(site_pk_check, 2, 2))

    i <- 1
    while (i < length(all_ParentformIDs) + 1) {
      if (i %% 2 == 1) { ## if i is odd insert data (no more hardcoded 1..25 cap)

        PK_Event <- GUID()

        ## Look in attributes to see what Form is above the event to get correct PK_EventGroup GUID
        ## ParentFormID tells which EventGroup they belong in (exact match)
        find_position <- which(eventGroup_match$Parent_Guid == all_ParentformIDs[[i]])
        if (length(find_position) != 1) {
          stop(paste0("Event ", i, " matched ", length(find_position),
                      " EventGroups by ParentFormID — template attributes are ",
                      "inconsistent; import rolled back."))
        }
        FK_EventGroup <- eventGroup_match$PK_EG[find_position]
        
        ## query for protocol correct guid - PK_EventGroup
        eventG_check <- paste0("Select quote(PK_EventGroup) from EventGroup
                        where PK_EventGroup = ", FK_EventGroup)
        eventG_pk_check <- dbGetQuery(mydb, eventG_check)
        
        eventG_pk_check <- tolower(eventG_pk_check)
        substr(eventG_pk_check, 2, 2) <- toupper(substr(eventG_pk_check, 2, 2))
        
        insert_events <- paste0("INSERT INTO Event
         (PK_Event
         ,FK_Type_Event
         ,FK_Site
         ,FK_SiteClass
         ,FK_EventGroup
         ,EventName
         ,Attributes
         ,PageNumber
         ,EntryOrder
         ,DefaultEventID
         ,SyncKey
         ,SyncState)
   VALUES
         (", PK_Event, ",", Hex(all_FK_Type_Events[i]), ",", site_pk_check[[1]], ",", FK_SiteClass, ",", eventG_pk_check[[1]], ",", all_EventNames[i], ",'", all_EventAttributes[i], "',", all_PageNumbers[i], ",", all_EntryOrders[i], ",", Hex(all_DefaultEventIDs[i]), ",", SyncKey, ",", SyncState, ")")
        
        ## log statment
        print(paste0("insert event to event group"))
        
        ## insert eventGroups into eventGroup table
        dbExecute(mydb, insert_events)
      }
      i <- i + 2
    }
    ## End of Events -----------------------------------------------------------
    ## update messages for function
    print(paste0("EventGroups and Events attached to ", ProtocolName_2))
  }
  ## End of Protocol 2 -----
  
  ## this section takes place only if 1st tab/page of xlsx or labeled as
  ## site meta data
  
  # if (test_mode == "data_page1") stop("stop here to check out raw data form")
  
  ## Start of data inserting after protocols created -> gc data on site meta
  ## data page
  ## specific to R6 RR on first page ->
  if (ServerKey == "USFS R6-RR") {
    ## GC insert for RR
    source("scripts/USFS R6/R6_RR_gc.R")
  }
}
## end of create site function -------------------------------------------------


## [[ 4th function ]]
## INSERT DATA FUNCTION --------------------------------------------------------
## insert statement to add data - nested frequency
insert_data <<- function(data, FK_Event, method, FK_Species, Transect = "NULL", SampleNumber = "NULL", Element = "NULL", SubElement = "NULL", FieldSymbol, SpeciesQualifier = "NULL", FieldQualifier = "NULL", cParameter = "NULL", cParameter2 = "NULL", cParameter3 = "NULL", nValue = "NULL", nValue2 = "NULL", nValue3 = "NULL", cValue = "NULL", cValue2 = "NULL", cValue3 = "NULL", SyncKey, SyncState) {
  
  ## If Nested Freq - reset values for insert for that specific method
  if (method == "NF") {
    # data<- nest_freq_ready
    # method <- "NF"
    # FK_Event <- checked_PK_Event
    # Transect <- belt_num
    # SampleNumber <- "NULL"
    # Element <- "NULL"
    # SubElement <- "NULL"
    # SpeciesQualifier <- "NULL"
    # FieldQualifier <- "NULL"
    # cParameter <- "NULL"
    # cParameter2 <- "NULL"
    # cParameter3 <- "NULL"
    # nValue <- "NULL"
    # nValue2 <- "NULL"
    # nValue3 <- "NULL"
    # cValue <- "NULL"
    # cValue2 <- "NULL"
    # cValue3 <- "NULL"
    # SyncKey <- 33
    # SyncState <- 1
    # power_mode <- FALSE
    
    print(paste("Inserting NF data..."))
    
    ## data validation check function
    data_quality_data_frame(data)
    
    ## codes as they are in the sheet, for the double plant check below
    sheet_codes <- data[[1]]
    
    ## Species replace file if box checked
    if (input$qaqc == TRUE) {
      print("Reading in SpReplace File...")
      ## if does not exist, read file in
      if (!exists("sp_replace_file")) {
        sp_replace_file <- openxlsx::read.xlsx("www/SpeciesReplace.xlsx")
        ## check state of species replace file
        if (length(sp_replace_file$OldCode) != length(sp_replace_file$NewCode)) {
          print("Incomplete SpReplace file, rows don't match...")
          stop("Incomplete SpReplace file, rows don't match...")
        }
      }
      
      print("Checking if sp need to be replaced for NF...")
      
      k <- 1
      ## trying to account for different data sheets (diff col depending on forest)
      if (ServerKey == "USFS R4-BT") {
        ## using data$...2
        while (k < nrow(sp_replace_file) + 1) {
          
          #print(paste("checking",sp_replace_file$OldCode[k]))
          
          data$...2 <- sub(
            pattern = paste0("^", sp_replace_file$OldCode[k], "$"),
            replacement = paste0(sp_replace_file$NewCode[k]),
            x = data$...2
          )
          k <- k + 1
        }
      } else {
        ## using diff col for diff clients
        while (k < nrow(sp_replace_file) + 1) {
          data$...1 <- sub(
            pattern = paste0("^", sp_replace_file$OldCode[k], "$"),
            replacement = paste0(sp_replace_file$NewCode[k]),
            x = data$...1
          )
          k <- k + 1
        }
      }
      ## end of is/else...
      print("Sp Replaced if found...")
    }
    ## End of qaqc species replace file
    
    ## last column is a summary column (for most)
    sample_data <- data[5:(ncol(data) - 1)]
    
    ## same plant twice in one quadrat? (its frequency would be too high)
    filled <- which(!is.na(as.matrix(sample_data)), arr.ind = TRUE)
    double_plants <- find_double_plants(
      codes = data[[1]][filled[, 1]], old_codes = sheet_codes[filled[, 1]],
      places = filled[, 2], qualifiers = data[[2]][filled[, 1]])
    if (length(double_plants) > 0) {
      double_plants <- paste0(double_plants, " for NF belt#", Transect, " - ", file_on)
      for (double_plant in double_plants) print(double_plant)
      ## stop app if not in Power Mode ->
      if (power_mode == FALSE) {
        shinyalert("Species entered twice!", paste(double_plants, collapse = "\n"),
                   type = "error", immediate = T)
        Sys.sleep(15)
        stop(paste(double_plants, collapse = "; "))
      }
    }
    
    d <- 1
    while (d < nrow(data) + 1) {
      ## Error Checking ----
      ## message for data log for species in VGS check
      if (length(grep(paste0("^", toupper(data[d, ][[1]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) print(paste0("Species: ", toupper(data[d, ][[1]]), " not in VGS db for NF belt#", Transect, " - ", file_on))
      ## message for data log for species qualifier length
      if (nchar(data[d, ][2]) > 20) print(paste0("Species: ", toupper(data[d, ][[1]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
      
      ## stop app if not in Power Mode ->
      if (power_mode == FALSE) {
        ## alerts for app stoppages
        ## Species not in VGS .db species list = stop()
        if (length(grep(paste0("^", toupper(data[d, ][[1]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) {
          ## message for data log for species in VGS check
          print(paste0("Species: ", toupper(data[d, ][[1]]), " not in VGS db for belt#", Transect, " - ", file_on))
          ## alert for species
          shinyalert("Species Not in VGS!", paste0(
            "Species: ", toupper(data[d, ][[1]]),
            " not in VGS db for belt#", Transect, " - ", file_on
          ),
          type = "error", immediate = T
          )
          Sys.sleep(15)
        }
        
        if (length(grep(paste0("^", toupper(data[d, ][[1]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) stop(paste0("Species: ", toupper(data[d, ][[1]]), " not in VGS db for NF belt#", Transect, " - ", file_on))
        ## Check length of species qualifier = stop() if over 20 char
        ## print message for qualifier error
        if (nchar(data[d, ][2]) > 20) print(paste0("Species: ", toupper(data[d, ][[1]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
        ## pop up warning
        if (nchar(data[d, ][2]) > 20) {
          shinyalert("Species Qualifier too long!", paste0(
            "Species: ", toupper(data[d, ][[1]]),
            " Qualifier is too long (>20) for belt#",
            Transect, " - ", file_on
          ),
          type = "error",
          immediate = T
          )
          Sys.sleep(20)
        }
        ## stop app
        if (nchar(data[d, ][2]) > 20) stop(paste0("Species: ", toupper(data[d, ][[1]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
      } ## end of if in power mode
      ## End of Error checking ----
      
      ## for each species - format if Species Qualifier is not null
      if (data[d, ][2] != "NULL") {
        ## get rid of problematic symbols
        data[d, ][2] <- gsub('"', "", data[d, ][2], fixed = T)
        data[d, ][2] <- gsub("'", "", data[d, ][2], fixed = T)
        ## add quotes
        data[d, ][2] <- paste0("'", data[d, ][2], "'")
      }
      
      ## each col / sample (starts at column 5)
      s <- 1
      
      while (s < ncol(sample_data) + 1) {
        PK_Sample <- GUID()
        
        ## trim white space for numbers
        Element <- suppressWarnings(as.numeric(str_trim(sample_data[d, s])))

        ## validate BEFORE building SQL: a non-numeric mark (e.g. 'x') used to
        ## pass the raw-cell NA check, become Element=NA, and kill the insert
        ## mid-belt; and NF frames are only ever 0-4.
        if (!is.na(sample_data[d, s]) && (is.na(Element) || !Element %in% 0:4)) {
          stop(paste0("Bad Nested Frequency cell '", sample_data[d, s],
                      "' (species ", toupper(data[d, ][[1]]), ", sample ", s,
                      ") — must be 0-4. Import rolled back."))
        }

        insert_sample <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample, ",", FK_Event, ",'", toupper(data[d, ][[1]]), "',", Transect, ",", s, ",", Element, ",", SubElement, ",'", toupper(data[d, ][[1]]), "',", data[d, ][2], ",", FieldQualifier, ",", cParameter, ",", cParameter2, ",", cParameter3, ",1,", nValue2, ",", nValue3, ",", cValue, ",", cValue2, ",", cValue3, ",", SyncKey, ",", SyncState, ")")
        
        if (!is.na(sample_data[d, s])) {
          
          ## only insert if not in power mode
          if (power_mode == "FALSE") {
            ## for troubleshootin
            #print(paste("Inserting NF code",toupper(data[d, ][[1]]),"on Transect",Transect,"- Sample",s,"- Element",Element,"-",SubElement))
            ## insert NF data
            dbExecute(mydb, insert_sample)
          }
          
        }
        ## move to next sample
        s <- s + 1
      }
      
      ## move to next row/species
      d <- d + 1
    }
    
    ## not inserting None's for now -> more common to have incomplete data than
    ## none's, need to add to excel sheet a way to select 'None'
    
    # ## after all species inserted - go back and check for sys_none
    # s <- 1
    # while (s < ncol(sample_data) + 1) {
    #   ## check if data
    #   is_there_data <- !is.na(sample_data[s])
    #   ## if at least one true -> don't add anything
    #   sys_none_check <- grep("TRUE", is_there_data)
    #   ## if = 0 -> add SYS_NONE to sample# s
    #   if (length(sys_none_check) == 0) {
    #     PK_Sample <- GUID()
    #     
    #     insert_sample <- paste0("INSERT INTO Sample
    #        (PK_Sample
    #        ,FK_Event
    #        ,FK_Species
    #        ,Transect
    #        ,SampleNumber
    #        ,Element
    #        ,SubElement
    #        ,FieldSymbol
    #        ,SpeciesQualifier
    #        ,FieldQualifier
    #        ,cParameter
    #        ,cParameter2
    #        ,cParameter3
    #        ,nValue
    #        ,nValue2
    #        ,nValue3
    #        ,cValue
    #        ,cValue2
    #        ,cValue3
    #        ,SyncKey
    #        ,SyncState)
    #  VALUES
    #        (", PK_Sample, ",", FK_Event, ",'SYS_NONE',", Transect, ",", s, ",1,", SubElement, ",'SYS_NONE',NULL,", FieldQualifier, ",", cParameter, ",", cParameter2, ",", cParameter3, ",1,", nValue2, ",", nValue3, ",", cValue, ",", cValue2, ",", cValue3, ",", SyncKey, ",", SyncState, ")")
    #     
    #     ## only insert if not in power mode
    #     if (power_mode == "FALSE") {
    #       ## insert NF data
    #       dbExecute(mydb, insert_sample)
    #     }
    #     
    #   }
    #   
    #   s <- s + 1
    # }
    
    print("Nested Freq inserted...")
  }
  
  ## If Ground Cover - reset values for insert for that specific method
  if (method == "GC-tally") {
    # data<- gc_ready
    
    ## setting variables for tally insert
    Transect <- 1
    SampleNumber <- 1
    Element <- 0
    
    d <- 1
    while (d < nrow(data) + 1) {
      PK_Sample <- GUID()
      
      ## trim white space for numbers
      nValue <- as.numeric(str_trim(data[d, ][[2]]))
      
      insert_sample <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample, ",", FK_Event, ",'", data[d, ][[1]], "',", Transect, ",", SampleNumber, ",", Element, ",", SubElement, ",'", data[d, ][[1]], "',", SpeciesQualifier, ",", FieldQualifier, ",", cParameter, ",", cParameter2, ",", cParameter3, ",", nValue, ",", nValue2, ",", nValue3, ",", cValue, ",", cValue2, ",", cValue3, ",", SyncKey, ",", SyncState, ")")
      
      ## does not insert if POWER MODE
      if (power_mode == "FALSE") {
        ## insert GC data
        dbExecute(mydb, insert_sample)
      }
      d <- d + 1
    }
    
    print("GC tally inserted...")
  }
  
  ## If Ground Cover - reset values for insert for that specific method
  if (method == "GC") {
    # data<- hi2

    ## validate the mapped GC categories against the DB's GC species list —
    ## FK enforcement is off, so an unmapped/unseeded code (e.g. a target DB
    ## without this org's custom G_$ codes) would insert fine and display as
    ## a BLANK category in VGS 5, silently dropping out of cover math
    gc_codes <- unique(as.character(data))
    gc_missing <- gc_codes[!(toupper(gc_codes) %in% toupper(vgs_species_list_all))]
    if (length(gc_missing) > 0) {
      print(paste0("GC categories not in this VGS db: ", paste(gc_missing, collapse = ", "),
                   " - ", site_name))
      if (power_mode == FALSE) {
        shinyalert("GC category not in VGS!", paste0(
          "Not in this database's GC species list: ", paste(gc_missing, collapse = ", ")),
          type = "error", immediate = T)
        Sys.sleep(10)
        stop(paste0("GC categories missing from target db: ", paste(gc_missing, collapse = ", ")))
      }
    }

    ## randomize ground cover list — from the ARGUMENT (not the global hi2),
    ## seeded on the event so tally-synthesized point order is reproducible
    set.seed(sum(utf8ToInt(as.character(FK_Event))))
    gc_random <- sample(data)
    
    d <- 1
    while (d < length(data) + 1) {
      PK_Sample <- GUID()
      
      if (power_mode == "FALSE") {
        if (is.na(Transect[d]) || is.na(SampleNumber[d]) || is.na(Element[d]) || is.na(gc_random[d])) {
          print("GC insert error - NA's exist -> too many GC points?")
          
          shinyalert("GC Insert Error", "NA's exist, too many GC points?",
                     type = "error",
                     confirmButtonCol = T, confirmButtonText = "Fix me :(",
                     immediate = T
          )
          Sys.sleep(10)
          ## stop app if not in Power Mode ->
          if (power_mode == FALSE) {
            stop(paste0("GC insert error for ", site_name, " - ", belt_num))
          }
          
        }
      }

      insert_sample <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample, ",", FK_Event, ",'", gc_random[d], "',", Transect[d], ",", SampleNumber[d], ",", Element[d], ",", SubElement, ",'", gc_random[d], "',", SpeciesQualifier, ",", FieldQualifier, ",", cParameter, ",", cParameter2, ",", cParameter3, ",1,", nValue2, ",", nValue3, ",", cValue, ",", cValue2, ",", cValue3, ",", SyncKey, ",", SyncState, ")")
      
      ## does not insert if POWER MODE
      ## had to add to create report otherwise app crashes
      if (power_mode == "FALSE") {
        ## insert GC data
        dbExecute(mydb, insert_sample)
      }

      d <- d + 1
    }
    
    print("GC inserted...")
  }
  
  ## not fully tested... in progress
  ## If LPI - reset values for insert for that specific method
  if (method == "LPI") {
    # data<- temp_lpi
    
    ## pulling data frame w/ Transect, Sample, Species, and SubElement
    
    ## data validation check function
    data_quality_data_frame(data)
    
    ## codes as they are in the sheet, for the double plant check below
    sheet_codes <- data$Species
    
    ## Species replace file if box checked
    if (input$qaqc == TRUE) {
      
      ## if does not exist, read file in
      if (!exists("sp_replace_file")) {
        sp_replace_file <- openxlsx::read.xlsx("www/SpeciesReplace.xlsx")
        sp_replace_file <<- sp_replace_file
      }
      
      print("Checking if sp need to be replaced for LPI...")
      
      k <- 1
      ## trying to account for different data sheets (diff col depending on forest)
      #if (ServerKey == "USFS R4-BT") {
      ## always runs for now...
      if (0==0) {
        ## using data$...2
        while (k < nrow(sp_replace_file) + 1) {
          
          data$Species <- sub(
            pattern = paste0("^", sp_replace_file$OldCode[k], "$"),
            replacement = paste0(sp_replace_file$NewCode[k]),
            x = data$Species
          )
          k <- k + 1
        }
      } #else {
      #   ## leave here in case need to update?
      #   while (k < nrow(sp_replace_file) + 1) {
      #     data$...1 <- sub(
      #       pattern = paste0("^", sp_replace_file$OldCode[k], "$"),
      #       replacement = paste0(sp_replace_file$NewCode[k]),
      #       x = data$...1
      #     )
      #     k <- k + 1
      #   }
      # }
      ## end of is/else...
    }
    ## End of qaqc species replace file
    
    ## did the replace list turn two codes at one point into the same plant?
    ## (a plant that the sheet itself has in two layers is left alone)
    replaced <- toupper(data$Species) != toupper(sheet_codes)
    point <- paste0(data$Transect, "-", data$Sample)
    touched <- paste(point, toupper(data$Species)) %in% paste(point, toupper(data$Species))[which(replaced)]
    double_plants <- find_double_plants(
      codes = data$Species[touched], old_codes = sheet_codes[touched],
      places = point[touched], unit = "point (line-point)")
    if (length(double_plants) > 0) {
      double_plants <- paste0(double_plants, " for LPI - ", file_on)
      for (double_plant in double_plants) print(double_plant)
      ## stop app if not in Power Mode ->
      if (power_mode == FALSE) {
        shinyalert("Species entered twice!", paste(double_plants, collapse = "\n"),
                   type = "error", immediate = T)
        Sys.sleep(15)
        stop(paste(double_plants, collapse = "; "))
      }
    }
    
    ## filter to not check for gc - species only (GC are char 13)
    ## validate EVERY code against the union of the NRCS + GC lists —
    ## membership decides which list a code belongs to, never its length
    ## (the old nchar!=13 filter skipped 13-char GC pseudo-codes entirely and
    ## false-stopped legitimate GC codes like G_LITT or WATER)
    sp_check_sp <- unique(data$Species)

    sp_num <- 1
    while (sp_num < length(sp_check_sp) + 1) {

      sp_missing <- !(toupper(sp_check_sp[sp_num]) %in% toupper(vgs_species_list_all))
      if (sp_missing) {
        ## message for sp_check log for species in VGS check
        print(paste0("Species: ", toupper(sp_check_sp[sp_num]), " not in VGS db for LPI - ", file_on))
      }

      ## stop app if not in Power Mode
      if (power_mode == FALSE) {
        ## Species code not in VGS .db species/GC lists = stop()
        if (sp_missing) {
          ## alert for species
          shinyalert("Species Not in VGS!", paste0(
            "Species: ", toupper(sp_check_sp[sp_num]),
            " not in VGS db for LPI - ", file_on
          ), type = "error", immediate = T)
          ## pause and then stop app
          Sys.sleep(15)
          stop(paste0("Species: ", toupper(sp_check_sp[sp_num]), " not in VGS db for LPI - ", file_on))
        }
        ## end of checks to stop app for species
      } ## end of if in power mode
      sp_num <- sp_num + 1
    }
    
    
    d <- 1
    while (d < nrow(data) + 1) {
      
      ## Surface Cover / 'S' options -> Specific to Protocols
      ## if species can be a gc or canopy and if before a basal hit - add 'S'
      
      ## for USFS R4 BTNF - 'L' and 'WL'
      if ((ServerKey == "USFS R4-BT") &&
          (data$Species[d] == "G_$8UEFABAVX9" || data$Species[d] == "G_$R4RTL5LFIN")) {
        cParameter <- paste0("'Surface'")
      } else {
        cParameter <- paste0("NULL")
      }
      # View(data)
      
      ## add ground cover check?? make sure species in sheet is basal?
      
      ## also need to track what is being entered for QA/QC after like Freq...
      
      ## each col / sample insert
      PK_Sample <- GUID()
      
      insert_sample <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample, ",", FK_Event, ",'", data$Species[d], "',", data$Transect[d], ",", data$Sample[d], ",1,", data$SubElement[d], ",'", data$Species[d], "',", SpeciesQualifier, ",", FieldQualifier, ",", cParameter, ",", cParameter2, ",", cParameter3, ",1,", nValue2, ",", nValue3, ",", cValue, ",", cValue2, ",", cValue3, ",", SyncKey, ",", SyncState, ")")
      
      ## only insert if not in power mode
      if (power_mode == "FALSE") {
        
        ## for troubleshootin
        #print(paste("Inserting NF code",toupper(data[d, ][[1]]),"on Transect",Transect,"- Sample",s,"- Element",Element,"-",SubElement))
        
        ## insert LPI data
        dbExecute(mydb, insert_sample)
      }
      
      ## move to next row/species
      d <- d + 1
    }
    
    print("LPI data inserted...")
  }
  
  ## Not tested or updated yet -> pasted from other method...
  ## If Line Intercept...
  if (method == "LI") {
    # data<- temp_lpi
    
    ## need to find FK_event for height just in case you need ->
    ## this is for R6! Need to adjust for each protocol...
    if (ServerKey == "USFS R6-RR") {
      
      term <- "Standard"
      eventName <- "Height (feet)"
      
      find_event_guid <- paste0("Select DISTINCT quote(PK_Event), ProtocolName from Protocol
INNER JOIN EventGroup ON EventGroup.FK_Protocol = Protocol.PK_Protocol
INNER JOIN Event ON Event.FK_EventGroup = EventGroup.PK_EventGroup
INNER JOIN Site ON Site.PK_Site = Event.FK_Site
where ProtocolName LIKE '%",term,"%' AND Protocol.Date = '",event_date, "'
AND Site.PK_Site = ", site_PK, " AND
EventName = '",eventName,"'")
      
      Event_guid_info <- DBI::dbGetQuery(mydb, find_event_guid)
      FK_Event_height <- Event_guid_info$`quote(PK_Event)`[1]
    }
    
    ## checking columns have correct names - if not, correct
    if (names(data)[1] != "Belt" && data[1,1] == "Belt") {
      ## making 1st row (labels) the col headers
      colnames(data) <- data[1, ]
      data <- data[-1, ]
    }
    
    ## update all NA's to NULLs fgor SQL insert
    data <- data %>%
      mutate_all(~ replace(., is.na(.), "NULL"))
    
    d <- 1
    while (d < nrow(data) + 1) {
      
      ## Error Checking ----
      ## message for data log for species in VGS check
      if (length(grep(paste0("^", toupper(data[d, ][[2]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) print(paste0("Species: ", toupper(data[d, ][[2]]), " not in VGS db for NF belt#", Transect, " - ", file_on))
      ## message for data log for species qualifier length
      if (nchar(data[d, ][3]) > 20) print(paste0("Species: ", toupper(data[d, ][[3]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
      
      ## stop app if not in Power Mode ->
      if (power_mode == FALSE) {
        ## alerts for app stoppages
        ## Species not in VGS .db species list = stop()
        if (length(grep(paste0("^", toupper(data[d, ][[2]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) {
          ## message for data log for species in VGS check
          print(paste0("Species: ", toupper(data[d, ][[2]]), " not in VGS db for belt#", Transect, " - ", file_on))
          ## alert for species
          shinyalert("Species Not in VGS!", paste0(
            "Species: ", toupper(data[d, ][[2]]),
            " not in VGS db for belt#", Transect, " - ", file_on
          ),
          type = "error", immediate = T
          )
          Sys.sleep(15)
        }
        
        ## species check
        if (length(grep(paste0("^", toupper(data[d, ][[2]]), "$"), vgs_species_list$PK_Species, value = T)) == 0) stop(paste0("Species: ", toupper(data[d, ][[2]]), " not in VGS db for NF belt#", Transect, " - ", file_on))
        ## Check length of species qualifier = stop() if over 20 char
        ## print message for qualifier error
        if (nchar(data[d, ][3]) > 20) print(paste0("Species: ", toupper(data[d, ][[3]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
        ## pop up warning
        if (nchar(data[d, ][3]) > 20) {
          shinyalert("Species Qualifier too long!", paste0(
            "Species: ", toupper(data[d, ][[2]]),
            " Qualifier is too long (>20) for belt#",
            Transect, " - ", file_on
          ),
          type = "error",
          immediate = T
          )
          Sys.sleep(20)
        }
        ## stop app
        if (nchar(data[d, ][3]) > 20) stop(paste0("Species: ", toupper(data[d, ][[3]]), " Qualifier is too long (Max 20 char) for belt#", Transect, " - ", file_on))
      } ## end of if in power mode
      ## End of Error checking ----
      
      ## for each species - format if Species Qualifier is not null
      if (data[d, ][3] != "NULL") {
        ## get rid of problematic symbols
        data[d, ][3] <- gsub('"', "", data[d, ][3], fixed = T)
        data[d, ][3] <- gsub("'", "", data[d, ][3], fixed = T)
        ## add quotes
        data[d, ][3] <- paste0("'", data[d, ][3], "'")
      }
      
      ## each col / sample insert
      PK_Sample <- GUID()
  
      ## element is incremental, 6-digit zero-padded (sprintf handles any
      ## count — the old if/else chain stopped at 999 and silently reused
      ## the previous element for row 1000+, duplicating ordinals)
      li.element <- sprintf("%06d", d)

      ## nValue3 is the span LENGTH and the contract says it is COMPUTED
      ## (|Stop - Start|), never read from the sheet: many LI datasheets'
      ## "Gap" column means gap-to-NEXT-plant, which displays as a wrong
      ## Length in the VGS 5 LINT panel with no error.
      li.len <- abs(round(as.numeric(data$Stop[d]) - as.numeric(data$Start[d]), 2))
      sheet.gap <- suppressWarnings(round(as.numeric(data$Gap[d]), 2))
      if (!is.na(sheet.gap) && !isTRUE(all.equal(sheet.gap, li.len))) {
        print(paste0("Note: sheet Gap (", sheet.gap, ") != Stop-Start length (",
                     li.len, ") for row ", d, " — using the computed length."))
      }

      insert_sample <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample, ",", FK_Event, ",'", toupper(data$Code[d]), "',", trimws(data$Belt[d]), ",1,'", li.element, "',NULL,'", toupper(data$Code[d]), "',", trimws(data$Qualifier[d]), ",", FieldQualifier, "," ,cParameter, ",", cParameter2, "," ,cParameter3, "," ,trimws(round(as.numeric(data$Start[d]),2)), "," ,trimws(round(as.numeric(data$Stop[d]),2)), "," ,li.len, "," ,cValue, "," ,cValue2, "," ,cValue3, "," ,SyncKey, "," ,SyncState, ")")

      ## only insert if not in power mode
      if (power_mode == "FALSE") {
        
        ## for troubleshootin
        #print(paste("Inserting NF code",toupper(data[d, ][[2]]),"on Transect",Transect,"- Sample",s,"- Element",Element,"-",SubElement))
        
        ## insert LI data
        dbExecute(mydb, insert_sample)
        
        ## if height present, need another insert statement ->
        if (data$Height[d]>0 && data$Height[d] != "NULL") {
          #print(paste0("Height found for LI, Species: ",toupper(data$Code[d])))
          
          ## each col / sample insert
          PK_Sample.h <- GUID()

          insert_sample.h <- paste0("INSERT INTO Sample
           (PK_Sample
           ,FK_Event
           ,FK_Species
           ,Transect
           ,SampleNumber
           ,Element
           ,SubElement
           ,FieldSymbol
           ,SpeciesQualifier
           ,FieldQualifier
           ,cParameter
           ,cParameter2
           ,cParameter3
           ,nValue
           ,nValue2
           ,nValue3
           ,cValue
           ,cValue2
           ,cValue3
           ,SyncKey
           ,SyncState)
     VALUES
           (", PK_Sample.h, ",", FK_Event_height, ",'", toupper(data$Code[d]), "',", trimws(data$Belt[d]), ",1,'", li.element, "',NULL,'", toupper(data$Code[d]), "',", trimws(data$Qualifier[d]), ",", FieldQualifier, "," ,cParameter, ",", cParameter2, "," ,cParameter3, "," ,trimws(round(as.numeric(data$Height[d]),2)), "," ,nValue2, "," ,nValue3, "," ,cValue, "," ,cValue2, "," ,cValue3, "," ,SyncKey, "," ,SyncState, ")")

          ## insert LI-height data
          dbExecute(mydb, insert_sample.h)
        }
        
      } ## end of power mode for inserts
      
      ## move to next row/species
      d <- d + 1
    }
    
    ## get Transect, Sample, Species, Element, nValue, nValue2, nValue3
    
    print("LI data inserted... ")
  }
  
  ## If clipping Production...
  
  ## ...
}
## end of insert data function -------------------------------------------------


## insert statement to create folder schema for site and place site in folder
create_schema <- function(ClassName, CK_ParentClass = "NULL", SitePK, PK_SiteClass = "NULL", FK_Species_SiteClass = "NULL", ClassID = "NULL", Description = "NULL", SyncKey = import_sync_key(), SyncState = 1) {
  PK_SiteClass <- GUID()
  
  insert_siteClass <- paste0("INSERT INTO siteClass
           (PK_SiteClass,
           FK_Species_SiteClass,
           CK_ParentClass,
           ClassID,
           ClassName,
           Description,
           SyncKey,
           SyncState)
     VALUES
           (", PK_SiteClass, ",", FK_Species_SiteClass, ",", CK_ParentClass, ",", ClassID, ",", ClassName, ",", Description, ",", SyncKey, ",", SyncState, ")")
  
  ## insert siteClass
  dbExecute(mydb, insert_siteClass)
  
  ## then insert siteClassLinks
  if (SitePK != "NULL") {
    PK_SiteClassLink <- GUID()
    
    insert_siteClassLink <- paste0("INSERT INTO siteClassLink
           (PK_SiteClassLink,
           FK_Site,
           FK_SiteClass,
           SyncKey,
           SyncState)
     VALUES
           (", PK_SiteClassLink, ",", SitePK, ",", PK_SiteClass, ",", SyncKey, ",", SyncState, ")")
    
    ## insert siteClass
    dbExecute(mydb, insert_siteClassLink)
  }
}


## update schema only
update_schema <- function(SitePK, PK_SiteClass, SyncKey = import_sync_key(), SyncState = 1) {
  ## then insert siteClassLinks
  if (SitePK != "NULL") {
    PK_SiteClassLink <- GUID()
    
    insert_siteClassLink <- paste0("INSERT INTO siteClassLink
           (PK_SiteClassLink,
           FK_Site,
           FK_SiteClass,
           SyncKey,
           SyncState)
     VALUES
           (", PK_SiteClassLink, ",", SitePK, ",", PK_SiteClass, ",", SyncKey, ",", SyncState, ")")
    
    ## insert siteClass
    dbExecute(mydb, insert_siteClassLink)
  }
}

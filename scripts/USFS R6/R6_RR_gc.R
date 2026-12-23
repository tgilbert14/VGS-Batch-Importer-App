## GC tally data USFS R6 - RR

## searching for specific term for specific protocol
term <- "Standard"

## Set FK_Event - Query .db for correct PK_Event ->
find_event_guid <- paste0("Select DISTINCT quote(PK_Event), ProtocolName from Protocol
    INNER JOIN EventGroup ON EventGroup.FK_Protocol = Protocol.PK_Protocol
    INNER JOIN Event ON Event.FK_EventGroup = EventGroup.PK_EventGroup
    INNER JOIN Site ON Site.PK_Site = Event.FK_Site
    where ProtocolName LIKE'%",term,"%' AND Protocol.Date = '",event_date, "'
    AND Site.PK_Site = ", site_PK, "
    AND EventName = 'Point Ground Cover'")

Event_guid_info <- DBI::dbGetQuery(mydb, find_event_guid)
checked_PK_Event_gc <- Event_guid_info$`quote(PK_Event)`[1]

## GC tally data - done on meta-data page
print(paste0("Parsing Data for GC Tally Data..."))

## column check to see which method is being used (hits vs %)
## checking the 'totals' column for each from excel - this was created for
## new style of sheet updated Oct 2024

## check if old sheet or new sheet
## new sheets have 6 columns (old have 5)
if (ncol(data_import) >= 6) {
  ## make sure numeric for new sheet
  data_import$...5 <- as.numeric(data_import$...5)
  data_import$...6 <- as.numeric(data_import$...6)
  
  hits_used <- data_import[10,5]
  percent_used <- data_import[10,6]
} else {
  ## assuming its hits if using old sheet - add hits up
  hits_used <- sum(as.numeric(unlist(data_import[c(4:9),5])))
  percent_used <- 0
}

## a sheet without ground cover: empty totals count as 0, and there is no gc
## data unless a block below fills it (this used to end in an error)
if (is.na(hits_used)) hits_used <- 0
if (is.na(percent_used)) percent_used <- 0
gc_data <- data.frame()

## checking that both hits and gc are not both being used
if ((hits_used > 0 && percent_used > 0)) {
  print("Both GC hits and % both have data.. only use one!")
  stop("Both GC hits and % both have data.. only use one!")
}

## sets dataframe depending on which column is being used
if (hits_used > 0) {
  ## saving gc data only with no column titles - RR specific
  gc_data <- data_import[c(4:9), c(4:5)]
  ## get rid of NA columns with no species listed
  gc_data <- gc_data[!is.na(gc_data$...5),]
  ## and zeros
  gc_data <- gc_data[gc_data$...5 != 0,]
  gc_data <- as.data.frame(gc_data)
}

if (percent_used > 0) {
  ## saving gc data only with no column titles - RR specific
  gc_data <- data_import[c(4:9), c(4,6)]
  ## get rid of NA columns with no species listed
  gc_data <- gc_data[!is.na(gc_data$...6),]
  ## and zeros
  gc_data <- gc_data[gc_data$...6 != 0,]
  gc_data <- as.data.frame(gc_data)
}

## if no gc data
if (nrow(gc_data) == 0) {
  ## set var for later if no gc data - data frame needed for if statement checks
  temp_gc <- data.frame(0, 0)
  ## ALSO reset every cross-script variable the freq script consumes — these
  ## used to stay stale from the PREVIOUS site, which could insert that
  ## site's 80 GC points into THIS site's GC event (silent contamination).
  hi2 <- character(0)
  whole_num_check_confirm <- character(0)
  SampleNumber_raw <- NULL
  Element_raw <- NULL
  gc_is_percent <- FALSE
  print(paste0("No GC data for file ", batch_file))

  ## update PROTOCOL notes to remark no gc data for this event.
  ## (The old query matched PK_Protocol against the EVENT GUID — zero rows,
  ## so the annotation was silently never written.)
  find_protocol_pk <- paste0("Select DISTINCT quote(PK_Protocol) as PK, Protocol.Notes from Protocol
    INNER JOIN EventGroup ON EventGroup.FK_Protocol = Protocol.PK_Protocol
    INNER JOIN Event ON Event.FK_EventGroup = EventGroup.PK_EventGroup
    Where Event.PK_Event = ", checked_PK_Event_gc)
  proto.row <- dbGetQuery(mydb, find_protocol_pk)
  if (nrow(proto.row) > 0) {
    old.notes <- proto.row$Notes[1]
    new.e.notes <- if (!is.na(old.notes) && nzchar(old.notes)) {
      paste0(old.notes, " - No Ground Cover data for this event.")
    } else {
      "No Ground Cover data for this event."
    }
    update_event_notes <- paste0("Update Protocol
               Set Notes = '", gsub("'", "''", new.e.notes), "'
               Where PK_Protocol=", proto.row$PK[1])
    dbExecute(mydb, update_event_notes)
  }
}

## only insert if data present
if (nrow(gc_data) > 0) {
  
  temp_gc <- gc_data
  
  ## Update categories to PK_Species/Fk_Species/Field Symbol
  temp_gc$...4[temp_gc$...4 == "Litter"] <- "G_LITT"
  temp_gc$...4[temp_gc$...4 == "Rock"] <- "G_ROCK3"
  temp_gc$...4[temp_gc$...4 == "Vegetation"] <- "G_VEGE"
  temp_gc[temp_gc == "Pavement"] <- "G_$QGJSWR6KN5"
  temp_gc[temp_gc == "Moss"] <- "G_MOSS"
  temp_gc[temp_gc == "Soil"] <- "G_$YKLSYQARFV"
  
  ## checking if whole number or decimal (hits vs % for gc)
  ## keep this for freq insert for RR R6!!
  whole_num_check<- unique(as.numeric(temp_gc[,2]) == round(as.numeric(temp_gc[,2]),0))
  whole_num_check_confirm<- unique(grep("FALSE", whole_num_check, value = T))
  ## EXPLICIT flag for the freq script's per-belt GC re-insert: % sheets get
  ## exactly 80 converted points (belt 1 only — later belts re-insert in
  ## R6_RR_freq.R). Inferring this from sum==80 misfired when a real hit
  ## tally happened to total 80 (duplicated cover); the sheet itself knows.
  gc_is_percent <- (percent_used > 0)

  ## everything in this if is only done if we think the gc is % rather than total count #
  if (percent_used > 0) {
    print("GC % detected instead of hits")
    
    ## add decimals up - should be 100% - make col numeric
    col_as_num<- sapply(temp_gc[2], as.numeric)
    ## added in case there is only 1 ground cover item being used
    if (length(col_as_num)>1) {
      sum_per_gc<- colSums(col_as_num)
    } else {
      sum_per_gc<- col_as_num[[1]]
    }
    
    ## if not totaled to 100% give message
    if (sum_per_gc != 100) {
      print(paste0(
        "GC % sums to ",sum_per_gc,", needs to total to 100% for ",file_on))
      
      shinyalert("GC % detected", paste0(
        "GC % sums to ",sum_per_gc,", needs to total to 100% for ",file_on),
        type = "error", immediate = T)
      ## if in power mode just power through to get qa/qc report
    }
    
    ## assuming is 100% at this point - processing hit #'s based on percent
    ## set default total number here based on protocol/client
    Belt_predicted_gc_hits<- 80
    
    rounded_hits<- round(col_as_num*(Belt_predicted_gc_hits/100),0)
    
    ## after rounding if over 80 per transect, minus 1 (least effect on largest value)
    ## if greater than 1 difference, need to look at file by file for errors
    
    if (sum(rounded_hits) > 80) {
      ## which.max, not grep — grep treats the max VALUE as a regex, so a max
      ## of 12 also matched 112/120 and could decrement the wrong category
      max_value <- which.max(rounded_hits)
      rounded_hits[max_value] <- rounded_hits[max_value]-1
    }

    ## same for 1 value under 80, but add 1 to max
    if (sum(rounded_hits) < 80) {
      max_value <- which.max(rounded_hits)
      rounded_hits[max_value] <- rounded_hits[max_value]+1
    }

    ## the +/-1 repair above only fixes rounding drift of exactly 1 point;
    ## anything still off means the sheet's percentages are wrong — stop
    ## (the whole import rolls back) instead of silently inserting != 80 points
    if (sum(rounded_hits) != 80) {
      stop(paste0("GC % conversion for ", site_name, " yields ", sum(rounded_hits),
                  " points (expected 80) — fix the sheet percentages for ", file_on))
    }

    ## replace with rounded hit numbers per transect
    temp_gc$...6<- rounded_hits
  }
  ## end of converting % values to estimated count #'s
  
  w=1
  ## create a list of all the species entries
  ## initial list for 1st category
  hi<- rep(temp_gc[w,1], temp_gc[w,2])
  
  while (w < nrow(temp_gc)+1) {
    ## if only 1 row of ground cover
    if (w == 1) {
      ## all entries will be present so no appending
      hi2<- hi
    }
    ## append for second time around
    if (w == 2) {
      hi2<- rep(temp_gc[w,1], temp_gc[w,2])
      hi2<- append(hi, hi2)
    }
    ## append for the rest
    if (w > 2) {
      hi<- rep(temp_gc[w,1], temp_gc[w,2])
      hi2<- append(hi, hi2)
    }
    w=w+1
  }
  
  ## for data log
  print(paste0(length(hi2)," ground cover points found - ",site_name))
  
  ## each belt should have 80 ground cover points
  tot_num_belts<- length(hi2)/80
  
  ## checking if belt number is whole number
  is_whole_number<- tot_num_belts%%1==0
  
  if (!is_whole_number) {
    print(paste0("Warning, GC adds up to ",length(hi2)," - double check ",site_name))
    ## rounding up belt
    tot_num_belts<- ceiling(tot_num_belts)
  }
  
  belts<- 1
  first_belt<- rep(belts,80)
  first_SampleNumber_raw <- sort.int(rep(c(1:20),4))
  new<- sort.int(rep(c(1:20),4))
  ## go to next belt
  belts=belts+1
  while (belts < tot_num_belts+1) {
    ## for second time
    if (belts == 2) {
      ## belts
      next_belt<- rep(belts,80)
      next_belt<- append(first_belt, next_belt)
      ## sample numbers
      first_SampleNumber_raw <- append(first_SampleNumber_raw,new)
    }
    ## for the rest
    if (belts > 2) {
      another_belt<- rep(belts,80)
      next_belt<- append(next_belt, another_belt)
      first_SampleNumber_raw <- append(first_SampleNumber_raw,new)
    }
    belts=belts+1
  }

  ## if only 1 belt
  if (tot_num_belts == 1) {
    belt_numbers <- first_belt
  } else {
    belt_numbers <- next_belt
  }
  
  SampleNumber_raw <- first_SampleNumber_raw
  ## setting other variables -->
  ## 4 per Sample - 80 per transect
  Element_raw <- rep(c(1:4),20*tot_num_belts)
  
  ## only insert if data present
  if (length(hi2) > 0) {
  ## insert gc data
  insert_data(data = hi2, method = "GC", Transect = belt_numbers, 
              SampleNumber = SampleNumber_raw, Element = Element_raw, 
              FK_Event = checked_PK_Event_gc, SyncKey = import_sync_key(), SyncState = 1)
  }
}

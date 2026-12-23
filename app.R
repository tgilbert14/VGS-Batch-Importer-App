## General Workflow ->
## Run as 'power_mode=TRUE' first to generate species errors that need to be
## fixed. File is generated in 'www' folder for QA/QC
## Fix errors and run the script again in a clean database in 'power_mode=FALSE'

## After all fixes have taken place -> Run in 'power_mode=FALSE' which has various
## QA/QC checks. Must run through all batch data at once with no errors to work.

## Setting environment / global / libraries / app setup ----
options("rgdal_show_exportToProj4_warnings"="none")
## set environment path
#setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
app_path <<- getwd()

## global - libraries 
library(shiny)
library(shinythemes)
library(shinycssloaders)
library(shinydashboard)
library(shinyalert)
library(tidyverse)
library(shinyjs)
library(DT)
library(openxlsx)
library(uuid)
library(readxl)
library(DBI)
library(RSQLite)
library(stringr)
library(sf)
library(sp)
#library(rgdal)

## SQL local Connection info from R to local VGS5 (VGS50.db)
## (set the environment variable VGS_DB_PATH to use another file, e.g. a copy)
db_loc <<- Sys.getenv("VGS_DB_PATH", "C:/ProgramData/VGSData/VGS50.db")
## Never blind-connect: RSQLite silently CREATES an empty db at this path if
## the file is missing, and the import would then run against a hollow shell.
if (!file.exists(db_loc)) {
  stop("VGS database not found at ", db_loc,
       " — open VGS 5 Desktop once so it exists, then relaunch this app.")
}
mydb <<- dbConnect(RSQLite::SQLite(), dbname = db_loc)

## this gets updated with a database query
surveys_supported.log <<- c("")

## data validation function
source(paste0(app_path, "/Functions/data_validation.R"), local = T)

## data-safety seam: backup + one-transaction imports + fresh SyncKey stamping.
## Sourced at TOP LEVEL so import_sync_key() is reachable from every importer
## frame (the importers define their functions with <<-).
source(paste0(app_path, "/Functions/db_safety.R"))

## USDA plant lists by state
source(paste0(app_path, "/Functions/usda_state_lists.R"))

## folder for the reports (left out of the repository, so a fresh copy has none)
dir.create(paste0(app_path, "/www/Conflicts"), showWarnings = FALSE)

## filled by notes_update.R: new sites that were not merged with an older one
sites_left_separate <<- character(0)
## and visits that were in the database already (same site, date and protocol)
visits_twice <<- character(0)
## and older sites on the portal that got new visits
merged_to_portal <<- character(0)

## text for the last pop up of an import
import_done_text <- function() {
  part <- function(intro, items) {
    if (length(items) == 0) return("")
    more <- length(items) - 10
    paste0("\n\n", intro, " Check them in VGS 5:\n", paste(head(items, 10), collapse = "\n"),
           if (more > 0) paste0("\n... and ", more, " more, see the log"))
  }
  paste0("**Batch Import Complete**",
         part("These new sites were NOT merged with a site of the same name.", sites_left_separate),
         part("These sites are on the portal, but their new visits are local and will NOT be sent.", merged_to_portal),
         part("These visits are now in VGS TWICE. Was the file imported before?", visits_twice))
}

## power mode will push past species insert errors but reference them in output.log
# power_mode=TRUE
power_mode <- FALSE

## test mode - TRUE to show DEV mode
# test_mode=TRUE
test_mode <- FALSE

## read in xlsx file with USFS shapefile/naming info
pasture_info <<- openxlsx::read.xlsx("www/pasture_data.xlsx")
## -----------------------------------------------------------------------------

## Define UI
ui <- fluidPage(
  tags$head(
    ## vendored locally — the jsdelivr CDN versions broke every offline /
    ## CDN-blocked field laptop (Swal undefined = silent mode toggles)
    tags$script(src = "vendor/sweetalert2.all.min.js"),
    tags$link(rel = "stylesheet", href = "vendor/sweetalert2.min.css"),
    tags$link(rel = "stylesheet", href = "importer.css"),
    tags$script(src = "confirm.js")
  ),
  br(),

  ## general theme
  theme = shinytheme("slate"),
  tags$div(class = "importer-hero",
    tags$h1("⛏️ Historical Data Importer"),
    tags$div(class = "importer-tagline",
             "Digging old datasheets into VGS — backed up, transactional, and sync-correct since 2026.")
  ),
  ## to create new UI when needed (for SURVEYS)
  tags$div(id="newSidebar"),
  ## main sidebar for PROTOCOLS
  tags$div(id="sidebar",
  sidebarLayout(
    sidebarPanel(
      
      checkboxInput("mode", "Power Mode?", value = F),
      checkboxInput("qaqc", "Use Species Replace?", value = F),

      shiny::selectInput(
        inputId = "Protocol",
        label = "Select Protocol for Import",
        choices = c(
          " " = "NULL",
          # "USFS R6 Rogue River - Tally",
          "USFS R6 Rogue River Standard",
          "USFS R4 BTNF Range Monitoring"
        ),
        multiple = F, selected = F
      ),
      shiny::actionButton(inputId = "create", label = "Batch Import Data", width = "100%"),
      br(),
 
      ## if test mode
      if (test_mode == TRUE) {
        ## dev box
        box(
          width = "100%", solidHeader = F, collapsed = T,
          selectInput(
            inputId = "devMode",
            label = "Dev Mode Options",
            choices = c(FALSE, "allotment", "pasture", "protocol", "eventG", "events", "protocol_2", "base", "data_page1", "wildcard")
          )
        )
        ## end of dev box for test mode
      },
      
      ## if power mode
      if (power_mode == TRUE) {
        ## power mode = validation DRY RUN: pushes through species errors to
        ## collect them all in the log/QAQC report, then the whole transaction
        ## is rolled back — nothing is committed to the database
        box(
          width = "100%", solidHeader = F, collapsed = T,
          selectInput(
            inputId = "powMode",
            label = "Power Mode?",
            choices = TRUE
          )
        )
        ## end of power mode
      }
      
    ), ## end of sidebarPanel
    
    ## main output area of shiny app - box
    shinydashboard::box(
      solidHeader = T, width = 8,

      tabsetPanel(
        type = "tabs",
        tabPanel( #tab panel 1
          div(style = "display: flex; justify-content: flex-start;",  # This will align the button to the right
              actionButton(inputId = "help", label = "", icon = icon("shrimp"), width = 40)
          ),
          withSpinner(tableOutput("status"))
        ),
        tabPanel( #tab panel 2
          shiny::actionButton(inputId = "survey", label = " Survey Log Import?", width = 140),
        )
      ) ## end of tab set panel(s) / panel set
    ) ## end of box display
  )), ## end of sidebar layout and div tag
  
  ## get species count by site after sites merged
  shiny::actionButton(icon = icon("pagelines"), inputId = "species_by_site",
                      label = "Count", width = 80),
  ## check species against USDA plant database for that state
  shiny::actionButton(icon = icon("wand-magic-sparkles"), inputId = "usda_check",
                      label = "Species Check", width = 140),
  ## look up USFS names for sites in syncable folders (changes nothing)...
  shiny::actionButton(icon = icon("comment-dots"), inputId = "site.update",
                      label = "Look Up Site Names", width = 175),

  tags$div(class = "importer-footer",
    tags$b("Safety net:"), " every import takes a database backup first and runs in ",
    "one transaction — an error rolls everything back. ",
    tags$b("Power Mode"), " = dry run (validates everything, commits nothing).")

) ## end of UI


## Define server logic
server <- function(input, output, session) {
  
  ## initial NULL Value - keeps spinner from showing at app load
  output$status <- renderTable(NULL)
  
  ## help pop up
  observeEvent(input$help, {
    
    # Show a modal when the button is pressed
    shinyalert("App Workflow", "**Run app and select batch import excel files**
    >1. Power Mode ON = DRY RUN: validates everything, commits nothing<
    >2. Fix errors it finds (SpeciesReplace.xlsx + QAQC workbook)<
    >3. Power Mode OFF: the real import (backed up + transactional -
    any error rolls the whole thing back, database untouched)<
    >4. A new site merges into an older one only if exactly one older site has
    the same name in the same folder. Others are listed in the log<
    >5. In VGS 5: move sites from the Local folder to their syncable folder.
    Imported data is local and is NOT sent before that<
    >6. Sync in VGS 5<",immediate = T,
               imageUrl = "images/anime.png", size = "m", imageWidth = 300, imageHeight = 200
    )
  })
  
  ## for PROTOCOL UI drop downs
  observe({
    ## check power
    power_mode <<- input$mode
    ## override test mode if selected
    test_mode <<- input$devMode
    
    ## if value is selected ->
    if (input$Protocol != "NULL") {
      ## changes input depending on Protocol selected
      if (input$Protocol == "USFS R6 Rogue River - Tally") {
        p2 <- c("USFS R6 Rogue River Standard", "Not Allowed" = "NULL")
        filter_keys <- c("Rogue River-Siskiyou National Forests" = "USFS R6-RR")
      }
      if (input$Protocol == "USFS R6 Rogue River Standard") {
        # p2 <- c("USFS R6 Rogue River - Tally", "NA"="NULL")
        p2 <- c("Not Allowed" = "NULL")
        filter_keys <- c("Rogue River-Siskiyou National Forests" = "USFS R6-RR")
      }
      if (input$Protocol == "USFS R4 BTNF Range Monitoring") {
        p2 <- c("Not Allowed" = "NULL")
        filter_keys <- c("Bridger-Teton National Forest" = "USFS R4-BT")
      }
      
      ## insert selection for protocol #2
      insertUI(
        selector = "div:has(> #Protocol)",
        where = "afterEnd",
        ui = selectInput(
          inputId = "Protocol_2", label = "Select another protocol",
          choices = p2,
          multiple = F, selected = T
        )
      )
      
      ## insert selection for server Key for parsing data
      insertUI(
        selector = "div:has(> #Protocol_2)",
        where = "afterEnd",
        ui = selectInput(
          inputId = "ServerKey", label = "Select Organization",
          choices = filter_keys,
          multiple = F, selected = T
        )
      )
      
      updateSelectInput(inputId = "Protocol", label = paste0(input$Protocol, " Selected!"))
      removeUI("div:has(> #Protocol)")
    }
  })
  
  ## Survey Button Push - replace UI
  observeEvent(input$survey, {
    ## if Survey check box is enabled (Survey import instead of protocol)
    if (input$survey == TRUE) {
      
      ## update surveys in the VGS database
      query.surveys <- paste0("Select DISTINCT ListItem from TypeList Where List = 'SURVEY' Order by ListItem")
      surveys_supported.log <<- dbGetQuery(mydb, query.surveys)
      
      # surveys_supported.log <<- c(" " = "NULL","NRCS IIRH V5 Evaluation",
      #                             "NRCS Pasture Condition Score Sheet")

      ## update UI to import survey instead of protocol
      removeUI("#sidebar")
      
      insertUI(
        selector = "div:has(> #newSidebar)",
        where = "afterEnd",
        ui = 
          sidebarPanel(
            shiny::selectInput(
              inputId = "survey",
              label = "Select Survey for Import",
              choices = c(surveys_supported.log),
              multiple = F, selected = F
            ),
            
            shiny::radioButtons("s.type",
                                label = "Select Survey Type",
                                choices = c("Log","Site","Folder"),
                                selected = "Log"),
            
            ## pop up UI's here after Protocol entry - see server side
            shiny::actionButton(inputId = "create_survey", label = "Batch Import Data", width = "100%"),
            br()
          )
      )
    }
      
  })
  
  ## <-- PROTOCOLS -->
  observeEvent(input$create, {
    req(input$Protocol)
    ## the blank dropdown choice is the literal string "NULL" (truthy for req)
    if (identical(input$Protocol, "NULL")) {
      shinyalert("Select a protocol", "Pick a protocol from the dropdown before importing.",
                 type = "error", immediate = T)
      return()
    }

    ## creating log file to track progress. Always restore the console sink —
    ## a stuck sink after an error used to swallow the whole session.
    sink("www/r_output.txt")
    sink_open <- TRUE
    on.exit(if (sink_open) sink(), add = TRUE)

    ## pointing to VGS functions for batch data import
    source(paste0(app_path, "/Functions/VGS_functions_R.R"), local = T)
    source(paste0(app_path, "/Functions/historical_data_importer_protocol.R"), local = T)

    ## Backup first, then ONE transaction for the whole import: any error
    ## (the importers validate with stop()) rolls the database back to
    ## exactly its pre-import state instead of committing a partial tree.
    ## POWER MODE is now a TRUE dry run: the full import + validation executes,
    ## then the transaction is deliberately rolled back — the old behavior
    ## left Site/Protocol/Event scaffolds behind while skipping only Samples.
    dry_run <- isTRUE(power_mode) || identical(power_mode, "TRUE")
    sites_left_separate <<- character(0)
    visits_twice <<- character(0)
    merged_to_portal <<- character(0)
    import_ok <- tryCatch({
      vgs_run_import(dry_run = dry_run, {
        read_import_data(Protocol = input$Protocol, ServerKey = input$ServerKey, Protocol_2 = input$Protocol_2)
        ## updating attribute table/form settings when needed
        source(paste0(app_path, "/Functions/attribute_update.R"), local = T)
        ## concatenating siteID in front of site notes + merging duplicate sites
        source(paste0(app_path, "/Functions/notes_update.R"), local = T)
      })
      TRUE
    }, error = function(e) {
      print(paste0("IMPORT FAILED — database rolled back, nothing was written. Error: ",
                   conditionMessage(e)))
      import_error <<- conditionMessage(e)
      FALSE
    })

    if (import_ok) {
      shinyalert("Done!", if (dry_run) "Dry run finished. Nothing was saved." else "Data imported. Attributes updated, sites merged.",
                 type = "success", immediate = T)
      ## pop up for species errors in VGS (report-only: writes Excel, not the DB)
      shinyalert("Creating...", "QAQC workbook for data checks", type = "info", immediate = T)
      tryCatch(source(paste0(app_path, "/Functions/species_qaqc_check.R"), local = T),
               error = function(e) print(paste0("QAQC workbook failed: ", conditionMessage(e))))
      Sys.sleep(1)
      shinyalert("Done!", "QAQC workbook created and opening...", type = "success", immediate = T)
    }

    ## close the log (keep mydb open — disconnecting here made the app one-shot)
    sink()
    sink_open <- FALSE

    if (!import_ok) {
      shinyalert("Import failed — database unchanged",
                 paste0(import_error, "\n\nThe database is as it was before the import. See the log below / www/r_output.txt."),
                 type = "error", immediate = T)
    }
    
    d_process <- reactive({
      data_log_output <- read.table("www/r_output.txt",
                                    header = T,
                                    fill = T, check.names = F, row.names = NULL,
                                    na.strings = T
      )
    }) ## end of reactive data log
    
    output$status <- renderTable({
      data_log_output <- d_process()
      req(data_log_output)
      
      status_check <- substring(data_log_output[nrow(data_log_output), ],
                                first = nchar(data_log_output[nrow(data_log_output), ]) - 24,
                                last = nchar(data_log_output[nrow(data_log_output), ])
      )
      
      ## a failed import already has its own message
      if (!import_ok) return(data_log_output)
      
      ## if in power mode - different message
      if (power_mode == TRUE) {
        ## message for output log, pop up species update file
        print("Use 'SpeciesReplace.xlsx' to update species that need to be corrected")
        file.show(paste0(app_path, "/www/SpeciesReplace.xlsx"))
        
        shinyalert("Finished (Power Mode dry run)", "Nothing was committed — the whole run was rolled back. Check the log & QA/QC reports for errors, then re-run with Power Mode off.", type = "warning", immediate = T)
        print("Finished (Power Mode dry run): nothing committed; check log & QA/QC reports, then re-run with Power Mode off")
      }
      
      ## only if not in power mode
      if (power_mode == FALSE) {
        shinyalert("Niceee!", import_done_text(),
                   type = "success",
                   closeOnClickOutside = F,
                   immediate = T
        )
      }
      
      data_log_output
    }) ## end of render table
  }) ## end of PROTOCOL
  
  ## <-- SURVEYS -->
  observeEvent(input$create_survey, {
    req(input$survey)
    if (identical(input$survey, "NULL")) {
      shinyalert("Select a survey", "Pick a survey from the dropdown before importing.",
                 type = "error", immediate = T)
      return()
    }

    ## creating log file to track progress (sink always restored — see PROTOCOLS)
    sink("www/r_output.txt")
    sink_open <- TRUE
    on.exit(if (sink_open) sink(), add = TRUE)

    ## pointing to VGS functions for batch data import
    source(paste0(app_path, "/Functions/VGS_functions_R.R"), local = T)
    source(paste0(app_path, "/Functions/historical_data_importer_surveys.R"), local = T)

    ## Backup + one transaction — any error rolls the whole survey import back.
    sites_left_separate <<- character(0)
    visits_twice <<- character(0)
    merged_to_portal <<- character(0)
    import_ok <- tryCatch({
      vgs_run_import({
        read_import_data(Protocol = input$survey, ServerKey = NULL)
        source(paste0(app_path, "/Functions/attribute_update.R"), local = T)
        source(paste0(app_path, "/Functions/notes_update.R"), local = T)
      })
      TRUE
    }, error = function(e) {
      print(paste0("IMPORT FAILED — database rolled back, nothing was written. Error: ",
                   conditionMessage(e)))
      import_error <<- conditionMessage(e)
      FALSE
    })

    if (import_ok) {
      shinyalert("Done!", "Survey data imported. Attributes updated, sites merged.", type = "success", immediate = T)
      shinyalert("Creating...", "QAQC workbook for data checks", type = "info", immediate = T)
      tryCatch(source(paste0(app_path, "/Functions/species_qaqc_check.R"), local = T),
               error = function(e) print(paste0("QAQC workbook failed: ", conditionMessage(e))))
      Sys.sleep(1)
      shinyalert("Done!", "QAQC workbook created and opening...", type = "success", immediate = T)
    }

    ## close the log (keep mydb open — disconnecting here made the app one-shot)
    sink()
    sink_open <- FALSE

    if (!import_ok) {
      shinyalert("Import failed — database unchanged",
                 paste0(import_error, "\n\nThe database is as it was before the import. See the log below / www/r_output.txt."),
                 type = "error", immediate = T)
    }

    d_process <- reactive({
      data_log_output <- read.table("www/r_output.txt",
                                    header = T,
                                    fill = T, check.names = F, row.names = NULL,
                                    na.strings = T
      )
    }) ## end of reactive data log
    
    output$status <- renderTable({
      data_log_output <- d_process()
      req(data_log_output)
      
      status_check <- substring(data_log_output[nrow(data_log_output), ],
                                first = nchar(data_log_output[nrow(data_log_output), ]) - 24,
                                last = nchar(data_log_output[nrow(data_log_output), ])
      )
      
      ## a failed import already has its own message
      if (!import_ok) return(data_log_output)
      
      ## if in power mode - different message
      if (power_mode == TRUE) {
        ## message for output log, pop up species update file
        print("Use 'SpeciesReplace.xlsx' to update species that need to be corrected")
        file.show(paste0(app_path, "/www/SpeciesReplace.xlsx"))
        
        shinyalert("Finished (Power Mode dry run)", "Nothing was committed — the whole run was rolled back. Check the log & QA/QC reports for errors, then re-run with Power Mode off.", type = "warning", immediate = T)
        print("Finished (Power Mode dry run): nothing committed; check log & QA/QC reports, then re-run with Power Mode off")
      }
      
      ## only if not in power mode
      if (power_mode == FALSE) {
        shinyalert("Niceee!", import_done_text(),
                   type = "success",
                   closeOnClickOutside = F,
                   immediate = T
        )
      }
      
      data_log_output
    }) ## end of render table
  }) ## end of SURVEY
  
  ## Count button click
  observeEvent(input$species_by_site, {
    shinyalert(title = "Sites should be merged before you do this!",
               text = "Opening Species Count File...",
               immediate = T, animation = "slide-from-buttom",
               confirmButtonText = "Thanks...",
               imageUrl = "images/plants.png", size = "m", imageWidth = 400, imageHeight = 200
    )
    
    Sys.sleep(1)
    ## Check all species added by Site
    sp_count_2 <- paste0(" SELECT SiteID, SpeciesName, SpeciesQualifier, PK_Species, CommonName, Count(PK_Species)  from Protocol
  INNER JOIN EventGroup ON EventGroup.FK_Protocol = Protocol.PK_Protocol
  INNER JOIN Event ON Event.FK_EventGroup = EventGroup.PK_EventGroup
  INNER JOIN Site ON Site.PK_Site = Event.FK_Site
  INNER JOIN Sample ON Sample.FK_Event = Event.PK_Event
  INNER JOIN Species ON Species.PK_Species = Sample.FK_Species
  where List = 'NRCS'
  group by PK_Site, PK_Species, SpeciesName, CommonName, SpeciesQualifier
  order by SiteID, SpeciesName, SpeciesQualifier, PK_Species, CommonName")
    
    species_count_2 <- dbGetQuery(mydb, sp_count_2)
    
    write.xlsx(species_count_2, paste0(app_path, "/www/Conflicts/species_count_by_site.xlsx"))
    file.show(paste0(app_path, "/www/Conflicts/species_count_by_site.xlsx"))
  })
  
  ## Species Check button click
  observeEvent(input$usda_check, {
    
    plant_files<- list.files("www/sp_lists_USDA/")
    state_names<- substr(plant_files, 0 , nchar(plant_files)-4)
    if (length(state_names) == 0) {
      shinyalert("No USDA plant lists", paste0("Put the USDA plant lists (one file per state, like Oregon.csv) in ",
                 app_path, "/www/sp_lists_USDA and try again."), type = "error", immediate = T)
      return()
    }

    # Show a modal when the button is clicked
    showModal(modalDialog(
      title = "Select a state",
      selectInput(inputId = "st_pick",
                  label = "This will compare species by state (USDA)",
                  choices = c("", state_names), 
                  selected = F, 
                  multiple = T),
      footer = tagList(
        modalButton("Close"),
        actionButton("button", "Generate Report")
      )
    ))
    
    observeEvent(input$button, {
      output$status <- renderText({
        req(nchar(input$st_pick)>0)
        
        ## get species list from database
        vgs_species_list_q <- paste0("SELECT PK_Species,SpeciesName, CommonName from Species where List = 'NRCS'")
        vgs_species_list <- dbGetQuery(mydb, vgs_species_list_q)
        
        # test
        #selected_state<- c("Idaho", "Nevada", "Colorado")
        selected_state<- input$st_pick
        
        ## plant codes (current and old) on the lists of these states. Says so
        ## if a list is missing or holds another state
        final_sp_list <- tryCatch(read_state_codes(selected_state), error = function(e) {
          shinyalert("Species not checked", conditionMessage(e), type = "error", immediate = T)
          NULL
        })
        req(final_sp_list)
        
        ## Check all species added
        sp_query <- paste0("SELECT DISTINCT PK_Species, SpeciesName from Protocol
  INNER JOIN EventGroup ON EventGroup.FK_Protocol = Protocol.PK_Protocol
  INNER JOIN Event ON Event.FK_EventGroup = EventGroup.PK_EventGroup
  INNER JOIN Sample ON Sample.FK_Event = Event.PK_Event
  INNER JOIN Species ON Species.PK_Species = Sample.FK_Species
  where List = 'NRCS'")
        
        species_in_db <- dbGetQuery(mydb, sp_query)
        
        sp_in_data <- as.data.frame(unique(species_in_db$PK_Species))
        
        not_in_state <- setdiff(species_in_db$PK_Species,final_sp_list$code)
        
        ## get rid of allowed VGS 2 codes
        updated_not_in<- not_in_state[grep("^2", not_in_state, invert = T)]
        
        updated_not_in<- as.data.frame(updated_not_in)
        names(updated_not_in)[1]<- "PK_Species"
        
        updated_not_in_2<- left_join(updated_not_in, vgs_species_list)

        names(updated_not_in_2)[1]<- paste0("Species not in USDA plant list for selected States")
        write.xlsx(updated_not_in_2, paste0(app_path, "/www/Conflicts/not_in_state.xlsx"))
        file.show(paste0(app_path, "/www/Conflicts/not_in_state.xlsx"))
        
        print(paste0(selected_state," Selected and checked"))
      })
      
    }) ## end of state select observable event

  }) ## end of click species check button
  
  ## Locator update button click
  observeEvent(input$site.update, {
    ## looks up the USFS names - does not change any site name (in progress...)
    looked_up <- tryCatch({
      source(paste0(app_path, "/Functions/vgs_name_update.R"), local = T)
      TRUE
    }, error = function(e) {
      shinyalert("Nothing to look up", conditionMessage(e), type = "error", immediate = T)
      FALSE
    })
    if (looked_up) {
      shinyalert("No site names were changed", paste0("The USFS pasture list is open so that you can look up the names. ",
                 "Change the names of the sites in VGS 5."), type = "info", immediate = T)
    }
  })
  
  ## clear variables on stop (%in%, not the recycled != it used to be —
  ## which kept/removed globals by alphabetical position modulo 3)
  onStop(function() {
    keep <- c("nest_freq_ready", "power_mode", "mydb", "db_loc")
    vars_to_remove <- setdiff(ls(envir = .GlobalEnv), keep)
    rm(list = vars_to_remove, envir = .GlobalEnv)
  })

  ## on session end -> make sure connections closed
  session$onSessionEnded(function() {
    suppressWarnings(DBI::dbDisconnect(mydb))
    suppressWarnings(closeAllConnections())
  })
  
} ## end of server
## -----------------------------------------------------------------------------

# Run the application
shinyApp(ui = ui, server = server)

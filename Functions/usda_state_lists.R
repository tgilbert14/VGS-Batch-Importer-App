## USDA plant lists by state: www/sp_lists_USDA/<State>.csv
## (not in the repository - see .gitignore - so a fresh copy has none)

## the state number that belongs to each list (column fips_code, like US17)
state_fips <- c(
  Alabama = "01", Alaska = "02", Arizona = "04", Arkansas = "05", California = "06",
  Colorado = "08", Connecticut = "09", Delaware = "10", "District of Columbia" = "11",
  Florida = "12", Georgia = "13", Hawaii = "15", Idaho = "16", Illinois = "17",
  Indiana = "18", Iowa = "19", Kansas = "20", Kentucky = "21", Louisiana = "22",
  Maine = "23", Maryland = "24", Massachusetts = "25", Michigan = "26",
  Minnesota = "27", Mississippi = "28", Missouri = "29", Montana = "30",
  Nebraska = "31", Nevada = "32", "New Hampshire" = "33", "New Jersey" = "34",
  "New Mexico" = "35", "New York" = "36", "North Carolina" = "37",
  "North Dakota" = "38", Ohio = "39", Oklahoma = "40", Oregon = "41",
  Pennsylvania = "42", "Rhode Island" = "44", "South Carolina" = "45",
  "South Dakota" = "46", Tennessee = "47", Texas = "48", Utah = "49", Vermont = "50",
  Virginia = "51", Washington = "53", "West Virginia" = "54", Wisconsin = "55",
  Wyoming = "56", "Puerto Rico" = "72")

## All plant codes (current and old) on the lists of these states, as a data
## frame with one column, code. Stops with a plain message if a list is missing
## or belongs to another state: with part of the lists the check would call
## plants "not in state" that are.
read_state_codes <- function(states, folder = paste0(app_path, "/www/sp_lists_USDA")) {
  codes <- character(0)
  for (state in states) {
    path <- file.path(folder, paste0(state, ".csv"))
    if (!file.exists(path)) {
      stop("There is no USDA plant list for ", state, ". Put ", state,
           ".csv in www/sp_lists_USDA and try again.", call. = FALSE)
    }
    plants <- read.csv(path, colClasses = "character", na.strings = "", encoding = "UTF-8")
    if (!"symbol" %in% names(plants)) {
      stop(state, ".csv in www/sp_lists_USDA is not a USDA plant list (it has no column symbol).", call. = FALSE)
    }
    found <- unique(gsub("[^0-9]", "", plants$fips_code[!is.na(plants$fips_code)]))
    if (state %in% names(state_fips) && length(found) > 0 && !identical(found, state_fips[[state]])) {
      other <- names(state_fips)[match(found, state_fips)]
      stop("The plant list ", state, ".csv holds the plants of ",
           paste(ifelse(is.na(other), paste0("US", found), other), collapse = " and "),
           ", so it was not used. Replace it with the USDA list for ", state, " and try again.", call. = FALSE)
    }
    codes <- c(codes, plants$symbol, plants$synonym_symbol)
  }
  data.frame(code = sort(unique(codes[!is.na(codes)])))
}

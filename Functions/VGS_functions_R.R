## Create function to create GUID for VGS
## -----------------------------------------------------------------------------

## GUID creation function ------------------------------------------------------
GUID <<- function(type = "pk", number_of_GUIDS = 1) {
  ## generate generic GUID
  g <- uuid::UUIDgenerate(n = number_of_GUIDS)
  ## formatting based on type of GUID
  if (type == "pk") { ## for pk's
    g2 <- paste0(
      "X'", substr(g, 1, 8), substr(g, 10, 13), substr(g, 15, 18),
      substr(g, 20, 23), substr(g, 25, 36), "'"
    )
  }
  if (type == "sp") { ## for species
    ## Other and Ground Cover Lists Supported - caller must add 'OT' or 'G' in
    ## front. (Fixed: the old version appended a stray trailing quote.)
    g2 <- toupper(paste0("_$", substr(g, 1, 8), substr(g, 10, 11)))
  }
  return(g2)
}
## End of GUID function --------------------------------------------------------

## Standard to Hex Conversion
Hex <<- function(vgs5_guid) {
  ## converting to hex
  guid <- vgs5_guid
  # Remove curly braces and hyphens
  guid <- gsub("[{}-]", "", guid)
  guid
  # Convert to hexadecimal
  hex_guid <- tolower(paste0(
    substr(guid, 7, 8), substr(guid, 5, 6), substr(guid, 3, 4),
    substr(guid, 1, 2), substr(guid, 11, 12), substr(guid, 9, 10),
    substr(guid, 15, 16), substr(guid, 13, 14),
    gsub("-", "", substr(guid, 17, 36))
  ))
  
  hex_guid <- paste0("X'", hex_guid, "'")
  # Return the result
  return(hex_guid)
}

## finds data if to the right of label -> "search_term"
## multiple=T -> should fuction return multiple values if present or select 1st value
## location refers to selecting values location in reference to label
## location -> ('below','above','right','left)
find_label <<- function(data, search_term, location=c("right","left"), multiple = TRUE, col=2) {
  location <- tolower(location[1]) ## first choice only — a vector default broke the == checks

  col_name <- names(data)[col]

  ## search for the CALLER's term (this used to be hardcoded to "Pasture",
  ## so every lookup returned the pasture row's neighbor regardless)
  d <- data %>%
    filter(grepl(search_term, .data[[col_name]], ignore.case = TRUE))

  ## only for 1st column
  if (location == "right") {
    found_data <- d[col+1]
  }

  if (location == "left" && col == 1) {
    stop(paste0(search_term, " was found in the first column, there is nothing to the left of it!"))
  } else if (location == "left") {
    found_data <- d[col-1]
  }
  
  ## if NA
  if (is.na(found_data) || nrow(found_data) == 0) {
    found_data <- paste0("Nothing found called '", search_term, "'")
  }
  return(found_data)
}

#find_label(historical_raw_data, search_term = "Pasture", location = "right", col=2)


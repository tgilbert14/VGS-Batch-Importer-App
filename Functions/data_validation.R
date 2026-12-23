## assertthat library ----
library(assertthat)

data_quality_data_frame <<- function(data) {
  assert_that(is.data.frame(data), msg = "Data not a Data Frame")
  #assert_that(all(colSums(!is.na(data)) > 0), msg = "Some columns are entirely NA.")
  # ... [rest of the function]
}

## Finds the same plant (code + qualifier) recorded more than once at one place
## (a quadrat, or a point for LPI). One row per record in, one message per plant
## out. This happens when two old codes of the replace list become one new code,
## or when a sheet lists a plant twice. old_codes = the codes before replacing.
find_double_plants <<- function(codes, old_codes, places, qualifiers = "NULL", unit = "quadrat") {
  if (length(codes) == 0) return(character(0))
  codes <- toupper(trimws(codes))
  old_codes <- toupper(trimws(old_codes))
  qualifiers <- trimws(qualifiers)
  qualifiers[is.na(qualifiers) | qualifiers == ""] <- "NULL"
  plants <- paste(codes, toupper(qualifiers))
  twice <- duplicated(paste(plants, places))

  vapply(unique(plants[twice]), function(plant) {
    this <- plants == plant
    where <- unique(places[this & twice])
    from <- unique(old_codes[this & places %in% where])
    code <- codes[this][1]
    qualifier <- qualifiers[this][1]
    paste0("Species: ", code, if (qualifier != "NULL") paste0(" (", qualifier, ")"),
           " is entered more than once in ", unit, " ", paste(where, collapse = " "),
           if (!identical(from, code)) paste0(" - sheet has ", paste(from, collapse = " and ")))
  }, character(1), USE.NAMES = FALSE)
}


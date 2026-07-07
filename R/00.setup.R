# Libraries

packages <- c(
  "tidyverse", "sf", "lubridate", "janitor", "stringi",
  "stringr", "readxl", "ggspatial", "patchwork",
  "writexl", "DataExplorer"
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

# Functions
#formating the date 
convert_excel_date <- function(x) {
  
  if (inherits(x, c("Date", "POSIXct", "POSIXt"))) {
    return(as.Date(x))
  }
  
  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  suppressWarnings(
    as.Date(x, format = "%d/%m/%Y")
  )
}
#clean the Vietnamese name

clean_admin <- function(x) {
  x %>%
    stri_trans_general("Latin-ASCII") %>%
    str_replace_all("-", " ") %>%
    str_to_title() %>%
    str_squish()
}

clean_locality <- function(x) {
  x %>%
    stri_trans_general("Latin-ASCII") %>%
    str_squish() %>%
    str_remove(regex("\\s+(town|commune|ward)$", ignore_case = TRUE)) %>%
    str_remove("^TT\\.?\\s*") %>%
    str_remove("^Thi Tran\\s+") %>%
    str_to_title()
}

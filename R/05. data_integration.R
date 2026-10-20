
############################
# Setup

source("R/00.setup.R")

############################
# Load inputs


wahis_final <- readRDS(
  "data/intermediate/wahis_final.rds"
)

empres_final <- readRDS(
  "data/intermediate/empres_final.rds"
)


############################
# Define harmonised schema


final_cols <- c(
  "event_id",
  "report_date",
  "outbreak_start_date",
  "location_name",
  "province",
  "longitude",
  "latitude",
  "serotype",
  "is_wild",
  "source",
  "coord_source",
  "is_imputed"
)


############################
# Harmonise EMPRES-i variables


empres_comb <- empres_final %>%
  mutate(
    
    event_id = as.character(event_id),
    
    location_name = locality,
    
    serotype = str_remove(
      serotype,
      "\\s+HPAI$"
    ),
    
    is_wild = case_when(
      animal_type == "Domestic" ~ FALSE,
      animal_type == "Wild" ~ TRUE,
      TRUE ~ NA
    ),
    
    source = "EMPRES-i",
    
    coord_source = "Original coordinates"
    
  ) %>%
  select(
    all_of(final_cols)
  )


############################
# Harmonise WAHIS variables


wahis_comb <- wahis_final %>%
  mutate(
    
    event_id = as.character(
      outbreak_id
    ),
    
    report_date = reporting_date,
    
    source = "WAHIS",
    
    is_imputed = FALSE
    
  ) %>%
  select(
    all_of(final_cols)
  )


############################
# Combine datasets


combined_data <- bind_rows(
  wahis_comb,
  empres_comb
)

############################
# Save the outputs

saveRDS(
 combined_data,
  "data/intermediate/combined_data.rds"
)


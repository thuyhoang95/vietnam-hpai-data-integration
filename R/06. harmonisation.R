############################
# Setup

source("R/00.setup.R")
############################
# Load inputs


combined_data <- readRDS(
  "data/intermediate/combined_data.rds"
)


############################
# Define harmonisation window


harmonisation_window <- 7


############################
# Remove exact duplicate records
############################

combined_unique <- combined_data %>%
  distinct(
    outbreak_start_date,
    location_name,
    province,
    serotype,
    is_wild,
    wild_species,
    .keep_all = TRUE
  )


############################
# Group temporally related outbreaks

harmonised_groups <- combined_unique %>%
  arrange(
    province,
    location_name,
    serotype,
    outbreak_start_date
  ) %>%
  group_by(
    province,
    location_name,
    serotype
  ) %>%
  mutate(
    time_diff = as.numeric(
      outbreak_start_date -
        lag(outbreak_start_date)
    ),
    
    new_event = if_else(
      is.na(time_diff) |
        time_diff > harmonisation_window,
      1,
      0
    ),
    
    group_id = cumsum(new_event)
  )

############################
# Create final dataset

final_dataset <- harmonised_groups %>%
  group_by(
    province,
    location_name,
    serotype,
    group_id
  ) %>%
  summarise(
    
    outbreak_start_date = min(
      outbreak_start_date
    ),
    
    report_date = if (all(is.na(report_date))) {
      as.Date(NA)
    } else {
      min(report_date, na.rm = TRUE)
    },
    
    longitude = first(longitude),
    
    latitude = first(latitude),
    
    coord_source = first(coord_source),
    
    event_id = paste(
      unique(event_id),
      collapse = ";"
    ),
    
    source = paste(
      sort(unique(source)),
      collapse = ";"
    ),
    
    is_wild = any(is_wild),
    
    wild_species = if (all(is.na(wild_species))) {
      NA_character_
    } else {
      paste(
        unique(na.omit(wild_species)),
        collapse = ";"
      )
    },
    
    is_imputed = any(
      is_imputed,
      na.rm = TRUE
    ),
    
    verified_by_news = any(
      verified_by_news
    ),
    
    n_records = n(),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    source = case_when(
      source == "EMPRES-i" ~ "EMPRES-i",
      
      source == "WAHIS" ~ "WAHIS",
      
      source == "EMPRES-i;WAHIS" ~
        "EMPRES-i + WAHIS",
      
      TRUE ~ source
    )
    
  ) %>%
  select(
    event_id,
    report_date,
    outbreak_start_date,
    is_imputed,
    is_wild,
    wild_species,
    serotype,
    location_name,
    province,
    longitude,
    latitude,
    coord_source,
    source,
    verified_by_news,
    n_records
  )

saveRDS(
  final_dataset,
  "data/processed/final_dataset.rds"
)
write_csv(final_dataset, "data/processed/final_dataset.csv")
saveRDS(
  harmonised_groups,
  "data/intermediate/harmonised_groups.rds"
)

saveRDS(
 combined_unique,
  "data/intermediate/combined_unique.rds"
)

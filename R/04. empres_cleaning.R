############################
# Setup

source("R/00.setup.R")


############################
# Load inputs


empres_data <- readRDS(
  "data/intermediate/empres_prepared.rds"
)


############################
# 1. Standardise text fields and impute observation dates


empres_cleaned <- empres_data %>%
  mutate(
    province = clean_admin(province) %>%
      str_remove_all("\\s*\\([^\\)]+\\)") %>%
      str_remove(regex("\\s+city\\s*$", ignore_case = TRUE)) %>%
      str_squish(),
    
    province = if_else(province == "Ha Tay", "Ha Noi", province),
    
    locality = clean_locality(locality),
    
    is_imputed = is.na(observation_date),
    
    outbreak_start_date = coalesce(
      observation_date,
      report_date
    )
  )


############################
# 2. Remove exact duplicate outbreak records


empres_dedup <- empres_cleaned %>%
  distinct(
    serotype,
    province,
    locality,
    longitude,
    latitude,
    outbreak_start_date,
    .keep_all = TRUE
  )


############################
# 3. export EMPRES-i records for manual locality corrections


#Export a template for manual review of locality names.
# This step is intended to identify and correct locality-name text issues
# (e.g. encoding/font errors, spelling inconsistencies, or abbreviated names)
# Corrections were also aligned with the corresponding WAHIS geocoding
# for matched outbreak events to ensure consistency between datasets.
#
# The reviewed file should be saved separately as
# 'empres_location_correction.xlsx' and is used in the subsequent cleaning step.

write_xlsx(empres_dedup,"data/manual_corrections/empres_for_correction.xlsx" )

############################
# 4. Import manually reviewed WAHIS dataset
empres_location_fix <- read_excel(
  "data/manual_corrections/empres_location_correction.xlsx"
)
############################
# 5. Create final corrected EMPRES-i dataset

empres_final <- empres_dedup %>%
  left_join(
    empres_location_fix %>%
      select(
        event_id,
        locality_corrected = locality
      ),
    by = "event_id"
  ) %>%
  mutate(
    locality = coalesce(
      locality_corrected,
      locality
    )
  ) %>%
  
empres_final <- empres_final %>%
  mutate(
    outbreak_start_date = as.Date(outbreak_start_date),
    report_date = as.Date(report_date),
    longitude = as.numeric(longitude),
    latitude = as.numeric(latitude)
  )

############################
# 6. Save output


saveRDS(
  empres_final,
  "data/intermediate/empres_final.rds"
)

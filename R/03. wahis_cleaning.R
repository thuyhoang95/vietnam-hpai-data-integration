############################
# Setup

source("R/00.setup.R")
############################
# Load inputs

wahis_data <- readRDS(
  "data/intermediate/wahis_prepared.rds"
)


############################
# 1. Standardise WAHIS text fields

wahis_cleaned <- wahis_data %>%
  mutate(
    province = clean_admin(province) %>%
      str_remove_all("\\s*\\([^)]*\\)") %>%
      str_squish() %>%
      str_remove(regex("\\s+city\\s*$", ignore_case = TRUE)) %>%
      str_squish(),
    
    province = if_else(province == "Ha Tay", "Ha Noi", province),
    
    location_name = clean_locality(location_name)
  )
############################
# 2. Retain one record per unique WAHIS outbreak


wahis_dedup <- wahis_cleaned %>%
  distinct(
    outbreak_id,
    serotype,
    location_name,
    longitude,
    latitude,
    outbreak_start_date,
    .keep_all = TRUE
  )


############################
# 3. OPTIONAL: export WAHIS records for manual locality review

# Export a template for manual review of locality names.
# This step is intended to identify and correct locality-name text issues
# (e.g. encoding/font errors, spelling inconsistencies, or abbreviated names)
# before geocoding.
#
# The reviewed file should be saved separately as
# 'wahis_location_correction.xlsx' and is used in the subsequent cleaning step.

write_xlsx(wahis_dedup,"data/manual_corrections/wahis_for_correction.xlsx" )


############################
# 4. Import manually reviewed WAHIS dataset


# This file was exported from wahis_dedup and manually reviewed
# to correct locality-name errors before geocoding.

wahis_manual_review <- read_excel(
  "data/manual_corrections/wahis_location_correction.xlsx"
)
wahis_manual_review <- wahis_manual_review %>%
  mutate(
    province = clean_admin(province) %>%
      str_remove_all("\\s*\\([^)]*\\)") %>%
      str_squish() %>%
      str_remove(regex("\\s+city\\s*$", ignore_case = TRUE)) %>%
      str_squish(),
    
    location_name = clean_locality(location_name)
  )

############################
# 5. Load Vietnam administrative boundaries


vietnam_admin <- st_read("data/raw/gadm41_VNM_3.shp") %>%
  clean_names() %>%
  mutate(
    prov_match = clean_admin(name_1),
    dist_match = clean_admin(name_2),
    comm_match = clean_admin(name_3)
  ) %>%
  st_transform(4326)


############################
# 6. Load WAHIS spatial mismatch records


# Generated in 02_source_data_diagnostics.R.
# Only outbreak IDs are used here; locality names come from the manually reviewed dataset.

wahis_spa_mismatch <- readRDS(
  "data/intermediate/wahis_spa_mismatch.rds"
)

wahis_mismatch_ids <- wahis_spa_mismatch %>%
  st_drop_geometry() %>%
  distinct(outbreak_id)


############################
# 7. Prepare mismatched WAHIS records for commune matching


wahis_mis <- wahis_manual_review %>%
  semi_join(wahis_mismatch_ids, by = "outbreak_id") %>%
  mutate(
    prov_match = province,
    comm_match = location_name
  )


############################
# 8. Count candidate commune matches

comm_key_counts <- vietnam_admin %>%
  st_drop_geometry() %>%
  count(
    prov_match,
    comm_match,
    name = "n_candidates"
  )

wahis_check <- wahis_mis %>%
  left_join(
    comm_key_counts,
    by = c("prov_match", "comm_match")
  )


############################
# 9. Calculate commune centroid coordinates


comm_centroids <- vietnam_admin %>%
  st_transform(3405) %>%
  mutate(
    centroid = st_centroid(geometry)
  ) %>%
  st_set_geometry("centroid") %>%
  st_transform(4326) %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  select(
    prov_match,
    dist_match,
    comm_match,
    lon,
    lat
  )


############################
# 10. Assign coordinates for uniquely matched communes


wahis_unique_geo <- wahis_check %>%
  filter(n_candidates == 1) %>%
  left_join(
    comm_centroids,
    by = c("prov_match", "comm_match")
  )


############################
# 11. OPTIONAL: export ambiguous commune matches for manual geocoding
# These records after corrections, are located in 'wahis_geocode.xlsx' file 


wahis_mismatch_dup <- wahis_check %>%
  filter(n_candidates > 1) %>%
  select(
    outbreak_id,
    outbreak_start_date,
    location_name,
    province,
    longitude,
    latitude,
    level3_name,
    level2_name,
    prov_match,
    comm_match,
    n_candidates
  )
 write_xlsx(  wahis_mismatch_dup, "data/manual_corrections/wahis_duplicate_commune_matches.xlsx" )


############################
# 12. OPTIONAL: export unmatched commune names for manual geocoding


wahis_unmatched <- wahis_check %>%
  filter(is.na(n_candidates)) %>%
  select(
    outbreak_id,
    outbreak_start_date,
    location_name,
    province,
    longitude,
    latitude,
    prov_match,
    comm_match
  ) %>%
  distinct()

write_xlsx( wahis_unmatched, "data/manual_corrections/wahis_unmatched_communes.xlsx")


############################
# 13. Import manually geocoded WAHIS records


# This file contains manually resolved province, district, and commune names
# for records that could not be uniquely matched automatically.

wahis_manual_geocode <- read_excel(
  "data/manual_corrections/wahis_geocode.xlsx"
) %>%
  select(
    -any_of(c("prov_match", "dist_match", "comm_match"))
  ) %>%
  mutate(
    prov_match = clean_admin(province_geo),
    dist_match = clean_admin(district_geo),
    comm_match = clean_admin(commune_geo)
  )


############################
# 14. Get centroid coordinates for manually geocoded records


wahis_fix_geo <- wahis_manual_geocode %>%
  left_join(
    comm_centroids,
    by = c("prov_match", "dist_match", "comm_match")
  )


############################
# 15. Create final corrected WAHIS dataset


wahis_final <- wahis_manual_review %>%
  left_join(
    wahis_unique_geo %>%
      select(
        outbreak_id,
        lon_unique = lon,
        lat_unique = lat
      ),
    by = "outbreak_id"
  ) %>%
  left_join(
    wahis_fix_geo %>%
      select(
        outbreak_id,
        lon_fix = lon,
        lat_fix = lat,
        prov_fix = prov_match,
        comm_fix = comm_match
      ),
    by = "outbreak_id"
  ) %>%
  mutate(
    longitude = as.numeric(longitude),
    latitude  = as.numeric(latitude),
    lon_fix   = as.numeric(lon_fix),
    lat_fix   = as.numeric(lat_fix),
    lon_unique = as.numeric(lon_unique),
    lat_unique = as.numeric(lat_unique),
    
    coord_source = case_when(
      !is.na(lon_fix)    ~ "Manual geocoding centroid",
      !is.na(lon_unique) ~ "Direct commune centroid",
      TRUE               ~ "Original coordinates"
    ),
    
    longitude = case_when(
      !is.na(lon_fix)    ~ lon_fix,
      !is.na(lon_unique) ~ lon_unique,
      TRUE               ~ longitude
    ),
    
    latitude = case_when(
      !is.na(lat_fix)    ~ lat_fix,
      !is.na(lat_unique) ~ lat_unique,
      TRUE               ~ latitude
    ),
    
    province = case_when(
      !is.na(prov_fix) ~ prov_fix,
      TRUE            ~ province
    ),
    
    location_name = case_when(
      !is.na(comm_fix) ~ comm_fix,
      TRUE            ~ location_name
    )
  ) %>%
  select(
    -lon_fix,
    -lat_fix,
    -lon_unique,
    -lat_unique,
    -prov_fix,
    -comm_fix
  )

wahis_final <- wahis_final %>%
  mutate(
    outbreak_start_date = as.Date(outbreak_start_date),
    reporting_date = as.Date(reporting_date),
    longitude = as.numeric(longitude),
    latitude = as.numeric(latitude),
    is_wild = as.logical(is_wild),
    coord_source = as.character(coord_source),
    verified_by_news = case_when(
      coord_source == "Manual geocoding centroid" ~ TRUE,
      coord_source %in% c(
        "Original coordinates",
        "Direct commune centroid"
      ) ~ FALSE,
      TRUE ~ NA
    )
  )
############################
# Save output


saveRDS(
  wahis_final,
  "data/intermediate/wahis_final.rds"
)



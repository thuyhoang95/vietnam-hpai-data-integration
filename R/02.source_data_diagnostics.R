
############################
# Setup

source("R/00.setup.R")

############################
#load the Inputs
wahis_data <- readRDS(
  "data/intermediate/wahis_prepared.rds"
)
empres_data <- readRDS(
  "data/intermediate/empres_prepared.rds"
)

############################
# WAHIS data diagnostics

# 1. Check the missing data
profile_missing(wahis_data)


# 2. Create temporary province field for spatial comparison only
wahis_diag <- wahis_data %>%
  mutate(
    province = clean_admin(province) %>%
      str_remove_all("\\s*\\([^\\)]+\\)") %>%
      str_remove(regex("\\s+city\\s*$", ignore_case = TRUE)) %>%
      str_squish(),
    
    province = if_else(
      province == "Ha Tay",
      "Ha Noi",
      province
    )
  )

# 3. Duplicate-candidate groups
wahis_dup <- wahis_diag %>%
  group_by(
    outbreak_id,
    serotype,
    province,
    location_name,
    longitude,
    latitude,
    species,
    outbreak_start_date
  ) %>%
  summarise(
    n_records = n(),
    .groups = "drop"
  ) %>%
  filter(n_records > 1) %>%
  arrange(desc(n_records))


# 4. Duplicate summary
wahis_dup_summary <- wahis_dup %>%
  summarise(
    duplicate_groups = n(),
    duplicate_records = sum(n_records - 1),
    records_in_duplicate_groups = sum(n_records)
  )


# 5. Duplicate groups by month
wahis_duplicates_by_month <- wahis_dup %>%
  mutate(
    year_month = floor_date(outbreak_start_date, unit = "month")
  ) %>%
  count(year_month, name = "n_duplicate_groups")

# 6. Prepare commune boundary data for province-coordinate checks
vietnam_admin <- st_read("data/raw/gadm41_VNM_3.shp") %>%
  clean_names() %>%
  mutate(
    prov_match = clean_admin(name_1)
  ) %>%
  st_transform(4326)

# 7. Spatial validation using province-coordinate agreement
# Retain one record per unique outbreak event for spatial diagnostics
# to avoid inflating province-coordinate mismatches due to repeated reports.
wahis_spatial_diag <- wahis_diag %>%
  distinct(
    outbreak_id,
    serotype,
    location_name,
    longitude,
    latitude,
    outbreak_start_date,
    .keep_all = TRUE
  )

wahis_sf <- wahis_spatial_diag %>%
  filter(
    !is.na(latitude),
    !is.na(longitude)
  ) %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  )

wahis_admin_join <- st_join(wahis_sf, vietnam_admin)


# 8. Identify coordinates that do not fall within the reported province
wahis_spa_accuracy <- wahis_admin_join %>%
  mutate(
    is_accurate = coalesce(province == prov_match, FALSE),
    is_outside = is.na(prov_match)
  )

wahis_spa_mismatch <- wahis_spa_accuracy %>%
  filter(!is_accurate | is_outside)


# 8. Create review table for spatial mismatches
wahis_mismatch_review <- wahis_spa_mismatch %>%
  select(
    outbreak_id,
    serotype,
    outbreak_start_date,
    longitude,
    latitude,
    location_name,
    level3_name,
    level2_name,
    province,
    geometry,
    name_2,
    name_3,
    prov_match: last_col()
  )


# 10. Calculate distance from mismatched points to reported province
distance_mismatch_wahis <- wahis_mismatch_review %>%
  mutate(
    reported_poly_geom = vietnam_admin$geometry[
      match(province, vietnam_admin$prov_match)
    ],
    dist_to_reported = st_distance(
      geometry,
      reported_poly_geom,
      by_element = TRUE
    ),
    dist_km = as.numeric(dist_to_reported) / 1000,
    distance_category = case_when(
      dist_km < 30                   ~ "<30 km",
      dist_km >= 30 & dist_km < 50   ~ "30-50 km",
      dist_km >= 50 & dist_km < 100  ~ "50-100 km",
      dist_km >= 100 & dist_km < 300 ~ "100-300 km",
      dist_km >= 300                 ~ ">300 km",
      TRUE                           ~ "Unknown/NA"
    )
  ) %>%
  arrange(dist_km)

# 11. Summarise spatial mismatch distances

wahis_distance_summary <- distance_mismatch_wahis %>%
  count(distance_category, name = "n") %>%
  mutate(
    percent = round(n / sum(n) * 100, 1),
    
    distance_category = factor(
      distance_category,
      levels = c(
        "<30 km",
        "30-50 km",
        "50-100 km",
        "100-300 km",
        ">300 km",
        "Unknown/NA"
      )
    )
  ) %>%
  arrange(distance_category)

distance_mismatch_wahis %>%
  st_drop_geometry() %>%
  summarise(
    mean_dist   = mean(dist_km, na.rm = TRUE),
    median_dist = median(dist_km, na.rm = TRUE),
    min_dist    = min(dist_km, na.rm = TRUE),
    max_dist    = max(dist_km, na.rm = TRUE)
  )

# 12. Save the the mismatch file for review
saveRDS(distance_mismatch_wahis, "data/intermediate/distance_mismatch_wahis.rds")
saveRDS(wahis_spa_mismatch, "data/intermediate/wahis_spa_mismatch.rds")

############################
# EMPRES-i data diagnostics

# 1. Check the missing data
profile_missing(empres_data)

# 2. Missing observation dates by year
empres_missing_obs_date <- empres_data %>%
  mutate(year = year(date_for_filter)) %>%
  filter(is.na(observation_date)) %>%
  count(year, name = "n_missing_obs_date") %>%
  arrange(desc(n_missing_obs_date))


# 3. orting delay among records with both observation and report dates
empres_report_delay_summary <- empres_data %>%
  filter(
    !is.na(observation_date),
    !is.na(report_date)
  ) %>%
  mutate(
    report_delay_days = as.numeric(report_date - observation_date)
  ) %>%
  summarise(
    n_records = n(),
    mean_delay = mean(report_delay_days, na.rm = TRUE),
    median_delay = median(report_delay_days, na.rm = TRUE),
    min_delay = min(report_delay_days, na.rm = TRUE),
    max_delay = max(report_delay_days, na.rm = TRUE)
  )


# 4. Duplicate-candidate groups
empres_dup_groups <- empres_data %>%
  group_by(
    serotype,
    province,
    locality,
    longitude,
    latitude,
    observation_date
  ) %>%
  summarise(
    n_records = n(),
    .groups = "drop"
  ) %>%
  filter(n_records > 1) %>%
  arrange(desc(n_records))


# 5. Province-name standardisation for spatial diagnostics only
# This creates a temporary comparison field and does not replace the final cleaned province variable.
empres_diag <- empres_data %>%
  mutate(
    province = clean_admin(province) %>%
      str_remove_all("\\s*\\([^\\)]+\\)") %>%
      str_remove(regex("\\s+city\\s*$", ignore_case = TRUE)) %>%
      str_squish(),
    
    province = if_else(
      province == "Ha Tay",
      "Ha Noi",
      province
    )
  ) %>%
  distinct(
    serotype,
    province,
    locality,
    longitude,
    latitude,
    observation_date,
    .keep_all = TRUE
  )


# 6. Join EMPRES-i outbreak points to commune polygons
empres_sf <- empres_diag %>%
  filter(
    !is.na(latitude),
    !is.na(longitude)
  ) %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  )

empres_admin_join <- st_join(empres_sf, vietnam_admin)


# 7. Identify records where coordinates fall outside the reported province
empres_spa_accuracy <- empres_admin_join %>%
  mutate(
    is_accurate = province == prov_match,
    is_outside = is.na(prov_match)
  )

empres_spa_mismatch <- empres_spa_accuracy %>%
  filter(!is_accurate | is_outside)


# 8. Create review table for spatial mismatches
empres_mismatch_subview <- empres_spa_mismatch %>%
  select(
    event_id,
    serotype,
    observation_date,
    longitude,
    latitude,
    locality,
    province,
    geometry,
    name_2,
    name_3,
    prov_match: last_col()
  )


# 9. Calculate distance from mismatched points to the reported province
distance_mismatch_empres <- empres_mismatch_subview %>%
  mutate(
    reported_poly_geom = vietnam_admin$geometry[
      match(province, vietnam_admin$prov_match)
    ],
    dist_to_reported = st_distance(
      geometry,
      reported_poly_geom,
      by_element = TRUE
    ),
    dist_km = as.numeric(dist_to_reported) / 1000
  ) %>%
  arrange(dist_km)



























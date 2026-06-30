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

combined_data <- readRDS(
  "data/intermediate/combined_data.rds"
)

combined_unique <- readRDS(
  "data/intermediate/combined_unique.rds"
)

harmonised_groups <- readRDS(
"data/intermediate/harmonised_groups.rds"
)

final_dataset <- readRDS(
  "data/processed/final_dataset.rds"
)


############################################################
# 1. Check the missing data of the final dataset

profile_missing(final_dataset)

############################################################
# 2. Agreement between surveillance systems


# Aggregate monthly outbreak counts for each surveillance system

wahis_monthly <- wahis_final %>%
  mutate(
    month = floor_date(outbreak_start_date, "month")
  ) %>%
  count(month, name = "wahis_n")

empres_monthly <- empres_final %>%
  mutate(
    month = floor_date(observation_date, "month")
  ) %>%
  count(month, name = "empres_n")

# Create complete monthly time series

all_months <- tibble(
  month = seq(
    floor_date(
      min(
        c(
          wahis_final$outbreak_start_date,
          empres_final$observation_date
        ),
        na.rm = TRUE
      ),
      "month"
    ),
    floor_date(
      max(
        c(
          wahis_final$outbreak_start_date,
          empres_final$observation_date
        ),
        na.rm = TRUE
      ),
      "month"
    ),
    by = "month"
  )
)

monthly_compare <- all_months %>%
  left_join(wahis_monthly, by = "month") %>%
  left_join(empres_monthly, by = "month") %>%
  mutate(
    wahis_n = replace_na(wahis_n, 0),
    empres_n = replace_na(empres_n, 0)
  )

# Spearman correlation between monthly outbreak counts

cor_test <- cor.test(
  monthly_compare$wahis_n,
  monthly_compare$empres_n,
  method = "spearman"
)

# Repeat excluding 2023 because WAHIS contains no reports for that year

monthly_compare_no2023 <- monthly_compare %>%
  filter(year(month) != 2023)

cor_test_no2023 <- cor.test(
  monthly_compare_no2023$wahis_n,
  monthly_compare_no2023$empres_n,
  method = "spearman"
)

############################################################
# 3. Evaluation of the 7-day harmonisation rule


harmonised_duration <- harmonised_groups %>%
  group_by(
    province,
    location_name,
    serotype,
    group_id
  ) %>%
  summarise(
    start_date = min(outbreak_start_date),
    end_date = max(outbreak_start_date),
    duration = as.numeric(end_date - start_date),
    n_records = n(),
    .groups = "drop"
  )

harmonised_outliers <- harmonised_duration %>%
  filter(duration > 7)

harmonisation_summary <- harmonised_duration %>%
  summarise(
    pct_single = mean(n_records == 1) * 100,
    pct_two = mean(n_records == 2) * 100,
    pct_three_or_more = mean(n_records >= 3) * 100,
    max_records = max(n_records),
    median_duration = median(duration),
    mean_duration = mean(duration),
    max_duration = max(duration)
  )

############################################################
# 4. Sensitivity analysis of temporal thresholds


# Repeat harmonisation using alternative temporal thresholds
# (3 days and 14 days) for comparison with the primary 7-day rule.

# 3-day harmonisation

harmonisation_groups_3 <- combined_unique %>%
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
        time_diff > 3,
      1,
      0
    ),
    
    group_id = cumsum(new_event)
  )

# 14-day harmonisation

harmonised_dataset_3 <- harmonisation_groups_3 %>%
  group_by(province, location_name, serotype, group_id) %>%
  summarise(
    outbreak_start_date = min(outbreak_start_date),
    report_date = min(report_date, na.rm = TRUE),
    
    longitude = longitude[which.min(outbreak_start_date)],
    latitude  = latitude[which.min(outbreak_start_date)],
    
    is_wild = max(is_wild, na.rm = TRUE),
    
    source = paste(unique(source), collapse = ";"),
    
    n_records = n(),   # VERY IMPORTANT (keep this!)
    
    .groups = "drop"
  ) 

harmonisation_groups_14 <-  combined_unique %>%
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
        time_diff > 14,
      1,
      0
    ),
    
    group_id = cumsum(new_event)
  )

harmonised_dataset_14 <- harmonisation_groups_14 %>%
  group_by(province, location_name, serotype, group_id) %>%
  summarise(
    outbreak_start_date = min(outbreak_start_date),
    report_date = min(report_date, na.rm = TRUE),
    
    longitude = longitude[which.min(outbreak_start_date)],
    latitude  = latitude[which.min(outbreak_start_date)],
    
    is_wild = max(is_wild, na.rm = TRUE),
    
    source = paste(unique(source), collapse = ";"),
    
    n_records = n(),   # VERY IMPORTANT (keep this!)
    
    .groups = "drop"
  ) 





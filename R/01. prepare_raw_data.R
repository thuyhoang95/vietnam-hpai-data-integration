############################
# Setup

source("R/00.setup.R")

########################
# Prepare WAHIS data

wahis_prepared <- read_excel("data/raw/wahis_data.xlsx") %>%
  filter(
    Outbreak_start_date >= as.Date("2006-01-01"),
    Outbreak_start_date <= as.Date("2024-12-31"),
    disease_eng == "High pathogenicity avian influenza viruses (poultry) (Inf. with)",
    Species == "Birds"
  ) %>%
  clean_names() %>%
  mutate(
    across(matches("date"), convert_excel_date)
  ) %>%
  select(
    -starts_with("strain_"),
    -ends_with(c("fr", "esp"))
  ) %>% 
  rename(province = level1_name,
         serotype = sero_sub_genotype_eng)


########################
#Prepare EMPRES-i data


empres_prepared <- read_csv("data/raw/empress_data.csv") %>%
  clean_names() %>%
  mutate(
    across(
      c(
        observation_date_dd_mm_yyyy,
        report_date_dd_mm_yyyy
      ),
      ~ as.Date(.x, format = "%d/%m/%Y")
    ),
    
    date_for_filter = coalesce(
      observation_date_dd_mm_yyyy,
      report_date_dd_mm_yyyy
    )
  ) %>%
  filter(
    date_for_filter >= as.Date("2006-01-01"),
    date_for_filter <= as.Date("2024-12-31"),
    !is.na(serotype),
    !str_detect(serotype, "LPAI"),
    diagnosis_status != "Denied"
  ) %>% 
  rename(
    province = admin_level_1,
    observation_date = observation_date_dd_mm_yyyy,
    report_date = report_date_dd_mm_yyyy
  )

saveRDS(
  wahis_prepared,
  "data/intermediate/wahis_prepared.rds"
)

saveRDS(
  empres_prepared,
  "data/intermediate/empres_prepared.rds"
)

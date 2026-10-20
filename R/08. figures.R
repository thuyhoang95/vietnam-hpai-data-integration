############################
# Setup

source("R/00.setup.R")

############################
# Load inputs
empres_data <- readRDS("data/intermediate/empres_prepared.rds")
wahis_data <- readRDS("data/intermediate/wahis_prepared.rds")
combined_data <- readRDS("data/intermediate/combined_data.rds")
final_dataset <- readRDS("data/processed/final_dataset.rds")
distance_mismatch_wahis <- readRDS("data/intermediate/distance_mismatch_wahis.rds")

############################
# Load base maps

# Vietnam administrative boundaries (Level 3).
# Used for mainland maps and spatial analyses.
vn_admin <- st_read("data/raw/gadm41_VNM_1.shp")

# Vietnam national boundary, including offshore islands.
# Used for country overview maps.
vn_full <- st_read("data/raw/Provinces_included_Paracel_SpratlyIslands.geojson")

#Fig 1
#Temporal and spatial distribution prior the data cleaning and harmonisation
empres_raw <- empres_data %>% 
  mutate(
    event_id = as.character(event_id),
    outbreak_start_date = date_for_filter,
    serotype = str_remove(serotype, "\\s+HPAI$"),
    source = "Empres",
    location_name = locality
    
  ) %>% 
  select(event_id, report_date, outbreak_start_date, location_name, province, longitude, latitude, serotype, source)

wahis_raw <- wahis_data %>% 
  mutate(
    event_id = as.character(outbreak_id),
    report_date = as.Date(reporting_date),
    longitude = as.numeric(longitude),
    latitude = as.numeric(latitude),
    source = "Wahis"
  ) %>% 
  select(event_id, report_date, outbreak_start_date, location_name, province, longitude, latitude, serotype, source)

bind_raw<- bind_rows(wahis_raw,empres_raw)
bind_raw <- bind_raw %>% 
  mutate(source = recode(source,
                         "Empres" = "EMPRES-i",
                         "Wahis"  = "WAHIS"))

bind_raw_sf <- bind_raw %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)


#temporal distribution
fig1_temporal <- bind_raw %>% 
  mutate(month = floor_date(outbreak_start_date, "month"),
         source = recode(source,
                         "Empres" = "EMPRES-i",
                         "Wahis"  = "WAHIS")) %>% 
  count(source, month, name = "n") %>% 
  ggplot(aes(x = month, y = n)) +
  geom_col(fill = "#B2182B", width = 25, color = "white") +
  facet_wrap(
    ~source,
    ncol = 1,
    scales = "free_y",
    strip.position = "top"
  ) +
  scale_x_date(
    
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  labs(
    title = "Temporal distribution",
    x = "Year",
    y = "Number of Outbreak Records"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    strip.text = element_text(face = "bold", size = 12, margin = margin(b = 4)),
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 10)),
    plot.margin = margin(10, 10, 10, 10)
  )

#spatial distribution
fig1_spatial <- ggplot() +
  geom_sf(data = vn_admin, fill = "grey95", color = "grey80", linewidth = 0.25) +
  geom_sf(
    data = bind_raw_sf,
    color = "#B2182B",
    size = 0.6,
    alpha = 0.35
  ) +
  facet_wrap(~source) +
  
  annotation_scale(
    data = data.frame(source = "WAHIS"),
    location = "bl",
    width_hint = 0.25
  ) +
  
  annotation_north_arrow(
    data = data.frame(source = "WAHIS"),
    location = "tr",
    which_north = "true",
    style = north_arrow_fancy_orienteering,
    height = unit(1.1, "cm"),
    width = unit(1.1, "cm")
  ) +
  
  labs(title = "Spatial distribution") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )


fig1_overview <- (fig1_temporal | fig1_spatial) +
  plot_layout(widths = c(1.1, 1)) +
  plot_annotation(
    tag_levels = "A",
    theme = theme(
      plot.margin = margin(0, 0, 0, 0),
      plot.tag = element_text(size = 16, face = "bold")
    )
  )


#Fig 2 
#Spatial distribution of mismatch point

distance_mismatch_wahis$distance_category <- factor(
  distance_mismatch_wahis$distance_category,
  levels = c(
    "<30 km",
    "30-50 km",
    "50-100 km",
    "100-300 km",
    ">300 km"
  )
)

fig2_spatial_mismatch <- ggplot() +
  geom_sf(
    data = vn_full,
    fill = "grey95",
    colour = "grey70",
    linewidth = 0.3
  ) +
  
  geom_sf(
    data = distance_mismatch_wahis,
    aes(colour = distance_category),
    size = 2,
    alpha = 0.9
  ) +
  
  scale_colour_manual(
    values = c(
      "<30 km"    = "#D73027",
      "30-50 km"  = "#FC8D59",
      "50-100 km" = "#91CF60",
      "100-300 km"= "#4575B4",
      ">300 km"   = "#7B3294"
    ),
    drop = FALSE,
    name = "Distance to\nreported province"
  ) +
  
  annotation_scale(
    location = "bl",
    width_hint = 0.25
  ) +
  
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    style = north_arrow_fancy_orienteering,
    height = unit(1, "cm"),
    width = unit(1, "cm")
  ) +
  
  coord_sf(expand = FALSE) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.grid = element_blank(),
    
    legend.position = c(0.82, 0.55),
    legend.background = element_blank(),
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 10),
    
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    )
  )

#Fig 5 
#Temporal validation pf integrated dataset

combined_data <- combined_data %>% 
  mutate(source = recode(source,
                         "Empres" = "EMPRES-i",
                         "Wahis"  = "WAHIS"))


temporal_theme <-
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 14,
      margin = margin(b = 10)
    ),
    plot.margin = margin(10, 10, 10, 10)
  )


wahis_temp <- combined_data %>%
  filter(source == "WAHIS") %>%
  mutate(month = as.Date(floor_date(outbreak_start_date, "month"))) %>%
  count(month, name = "n") %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#A50F15", width = 25, colour = "white") +
  scale_x_date(
    limits = as.Date(c("2006-01-01", "2025-01-01")),
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 92),
    breaks = seq(0, 90, 20)
  ) +
  labs(
    title = "WAHIS",
    x = "Year",
    y = "Number of Outbreak Records"
  ) +
  temporal_theme


empres_temp <- combined_data %>%
  filter(source == "EMPRES-i") %>%
  mutate(month = as.Date(floor_date(outbreak_start_date, "month"))) %>%
  count(month, name = "n") %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#A50F15", width = 25, colour = "white") +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0, 92),
    breaks = seq(0, 90, 20)
  ) +
  labs(
    title = "EMPRES-i",
    x = "Year",
    y = "Number of Outbreak Records"
  ) +
  temporal_theme

integrated_temp <- final_dataset %>%
  mutate(month = floor_date(outbreak_start_date, "month")) %>%
  count(month, name = "n") %>%
  ggplot(aes(month, n)) +
  geom_col(fill = "#A50F15", width = 25, colour = "white") +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0, 92),
    breaks = seq(0, 90, 20)
  ) +
  labs(
    title = "Integrated dataset",
    x = "Year",
    y = "Number of Outbreak Records"
  ) +
  temporal_theme

wahis_temp <- wahis_temp +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(
      size = 18,
      face = "bold"
    ),
    plot.tag.position = c(-0.01, 0.98)
  )

empres_temp <- empres_temp +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(
      size = 18,
      face = "bold"
    ),
    plot.tag.position = c(-0.01, 0.98)
  )

integrated_temp <- integrated_temp +
  labs(tag = "C") +
  theme(
    plot.tag = element_text(
      size = 18,
      face = "bold"
    ),
    plot.tag.position = c(-0.01, 0.98)
  )

fig5_temporal_valid <-
  wahis_temp /
  empres_temp /
  integrated_temp



# Fig 6 
# Spatial validation of integrated dataset
combined_data_sf <- combined_data %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
int_sf <- final_dataset %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

cols_sources <- c(
  "EMPRES-i" = "#D73027",   
  "WAHIS"    = "#4575B4"    
)
cols_sources <- c(
  "EMPRES-i" = "#ff7f00",   
  "WAHIS"    = "#4575B4"    
)
sources_datasets_map <- ggplot() +
  geom_sf(data = vn_admin, fill = "grey95", color = "grey70", linewidth = 0.3) +
  geom_sf(
    data = combined_data_sf,
    aes(color = source),
    size = 0.5,
    alpha = 0.85
  ) +
  scale_color_manual(values = cols_sources, name = "Source") +
  labs(title = "Source datasets") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    legend.position = "left",
    plot.title = element_text(size = 15, face = "bold", hjust = 0.2),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.margin = margin(0, 0, 0, -5),
    legend.margin = margin(0, 0, 0, -5),
    legend.box.margin = margin(0, 0, 0, -5)
  )


integrated_dataset_map <- ggplot() +
  geom_sf(data = vn_admin, fill = "grey95", color = "grey70", linewidth = 0.3) +
  geom_sf(
    data = int_sf,
    color = "#B2182B",   
    size = 0.5,
    alpha = 0.85
  ) +
  annotation_scale(location = "bl", width_hint = 0.25) +
  annotation_north_arrow(location = "tr",
                         which_north = "true",
                         style = north_arrow_fancy_orienteering,
                         height = unit(1.1, "cm"),
                         width  = unit(1.1, "cm")) +
  labs(title = "Integrated dataset") +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",   # remove redundant legend
    plot.title = element_text(size = 15, face = "bold", hjust = 0.2),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.margin = margin(0, -5, 0, 0),
    legend.margin = margin(0, -5, 0, 0),
    legend.box.margin = margin(0, -5, 0, 0)
    
  )

fig6_spatial_valid <- (sources_datasets_map | integrated_dataset_map) +
  plot_annotation(
    tag_levels = "A",
    theme = theme(plot.margin = margin(0, 0, 0, 0),
                  plot.tag = element_text(size = 16, face = "bold")
    )
  )


####suplementary
# fig S1: distrubutio of distance between reported provinces and outbreak coordinates
fig_s1 <- distance_mismatch_wahis %>% 
  count(distance_category) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1),
    distance_category = factor(
      distance_category,
      levels = c("<30 km", "30-50 km", "50-100 km", "100-300 km", ">300 km")
    )
  ) %>%
  ggplot(aes(x = distance_category, y = percent)) +
  geom_col(fill = "firebrick", width = 0.5) +
  geom_text(aes(label = paste0(percent, "%")),
            vjust = -0.3) +
  labs(
    x = "Distance category",
    y = "Percentage of mismatched records"
  ) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10, colour = "black"),
    legend.position = "none"
  )
#figureS2

delay_by_year_em <- empres_final %>%
  mutate(
    observation_date = as.Date(observation_date),
    report_date = as.Date(report_date),
    observation_year = year(observation_date),
    delay_days = as.numeric(report_date - observation_date)
  ) %>%
  filter(!is.na(observation_year)) %>%
  group_by(observation_year) %>%
  summarise(
    n_records = n(),
    n_with_delay = sum(!is.na(delay_days) & delay_days >= 0),
    pct_with_delay = round(100 * n_with_delay / n_records, 1),
    median_delay = if (n_with_delay > 0)
      median(delay_days[!is.na(delay_days) & delay_days >= 0])
    else NA_real_,
    pct_within_30_days = if (n_with_delay > 0)
      round(100 * mean(
        delay_days[!is.na(delay_days) & delay_days >= 0] <= 30
      ), 1)
    else NA_real_,
    .groups = "drop"
  )


delay_by_year_wah <- wahis_final %>%
  mutate(
    observation_year = year(outbreak_start_date),
    delay_days = as.numeric(reporting_date - outbreak_start_date)
  ) %>%
  group_by(observation_year) %>%
  summarise(
    n_records = n(),
    n_with_delay = sum(!is.na(delay_days) & delay_days >= 0),
    pct_with_delay = round(100 * n_with_delay / n_records, 1),
    median_delay = if (n_with_delay > 0)
      median(delay_days[!is.na(delay_days) & delay_days >= 0])
    else NA_real_,
    pct_within_30_days = if (n_with_delay > 0)
      round(100 * mean(
        delay_days[!is.na(delay_days) & delay_days >= 0] <= 30
      ), 1)
    else NA_real_,
    .groups = "drop"
  )


delay_plot_data <- bind_rows(
  delay_by_year_wah %>%
    mutate(dataset = "WAHIS"),
  
  delay_by_year_em %>%
    mutate(dataset = "EMPRES-i")
) %>%
  mutate(
    dataset = factor(dataset, levels = c("WAHIS", "EMPRES-i"))
  )



delay_plot_data <- delay_plot_data %>%
  group_by(dataset) %>%
  complete(
    observation_year = 2006:2024,
    fill = list(median_delay = NA_real_)
  ) %>%
  ungroup() %>%
  arrange(dataset, observation_year)

delay_plot_data <- delay_plot_data %>%
  group_by(dataset) %>%
  arrange(observation_year, .by_group = TRUE) %>%
  mutate(
    segment = cumsum(
      is.na(median_delay) |
        lag(is.na(median_delay), default = FALSE)
    )
  ) %>%
  ungroup()

delay_combined <- ggplot(
  delay_plot_data,
  aes(
    x = observation_year,
    y = median_delay,
    color = dataset
  )
) +
  geom_line(
    aes(group = interaction(dataset, segment)),
    linewidth = 0.9,
    na.rm = TRUE
  ) +
  geom_point(size = 2.5, na.rm = TRUE) +
  scale_color_manual(
    values = c(
      "WAHIS" = "#305C85",
      "EMPRES-i" = "#A51C42"
    )
  ) +
  scale_x_continuous(
    breaks = seq(2006, 2024, 2)
  ) +
  labs(
    x = "Observation year",
    y = "Median interval to reporting (days)",
    color = NULL
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 15, face = "bold"),
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    )
  )


############################
# Save figures

ggsave("figures/main/fig1_data_overview.png", plot = fig1_overview, width = 14, height = 7, dpi = 600)
ggsave("figures/main/fig2_spatial_mismatch.png", plot = fig2_spatial_mismatch, width = 8, height = 10, dpi = 600)
ggsave( "figures/main/fig5_temporal_validation.png", plot = fig5_temporal_valid, width = 12, height = 10, dpi = 600)
ggsave("figures/main/fig6_spatial_validation.png", plot = fig6_spatial_valid, width = 10, height = 7, dpi = 600)
ggsave("figures/supplementary/figS1_distance_distribution.png", plot = fig_s1, width = 12, height = 10, dpi = 600)
ggsave("figures/supplementary/figS2_annual_reporting_intervals.png",  plot = delay_combined,  width = 9,  height = 4.5,  units = "in",  dpi = 600,  bg = "white")


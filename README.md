# Shark-Attacks
#################################################
# Global Shark Attacks – Data Mining Analysis
# Author: Benjamin Reif
# Date: 2026
#################################################

# -----------------------------
# 1. Load Required Libraries
# -----------------------------

library(readxl)
library(janitor)
library(lubridate)
library(dplyr)
library(tidyverse)

# -----------------------------
# 2. Import Dataset
# -----------------------------

sharks <- read_excel("data/Global Shark Attacks FINAL DATA.xlsx")

# -----------------------------
# 3. Clean Column Names
# -----------------------------

sharks <- sharks %>%
  clean_names()

# -----------------------------
# 4. Inspect Structure
# -----------------------------

str(sharks)
head(sharks)
summary(sharks)
# -----------------------------
# 5. Global Fatality Benchmark
# -----------------------------

fatal_baseline <- sharks %>%
  group_by(fatal_y_n) %>%
  summarise(count = n()) %>%
  mutate(rate = count / sum(count))

fatal_baseline
unique(sharks$fatal_y_n)
sharks <- sharks %>%
  mutate(fatal_y_n = toupper(fatal_y_n))
unique(sharks$fatal_y_n)
# -----------------------------
# 6. Fatal Attacks by Country
# -----------------------------

fatal_by_country <- sharks %>%
  group_by(country) %>%
  summarise(
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    total_attacks = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(fatal_attacks))

head(fatal_by_country, 10)
# -----------------------------
# 7. Country Relative Risk Score
# -----------------------------

country_risk <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  mutate(
    relative_risk = fatal_rate / 
      (sum(fatal_attacks) / sum(total_attacks))
  ) %>%
  arrange(desc(relative_risk))

head(country_risk, 10)
# -----------------------------
# Countries with High Attack Volume
# -----------------------------

high_attack_countries <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  filter(total_attacks >= 30) %>%
  arrange(desc(total_attacks))

high_attack_countries
# -----------------------------
# Attack Hotspots by Area
# -----------------------------

area_hotspots <- sharks %>%
  filter(country %in% high_attack_countries$country) %>%
  group_by(country, area) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(country, desc(total_attacks))

area_hotspots
top_areas_per_country <- area_hotspots %>%
  group_by(country) %>%
  slice_max(total_attacks, n = 3) %>%
  arrange(country, desc(total_attacks))

top_areas_per_country
# -----------------------------
# High Volume, Low Fatality Countries
# -----------------------------

high_volume_low_fatal <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  filter(total_attacks >= 30, fatal_rate <= 0.10) %>%
  arrange(desc(total_attacks))

high_volume_low_fatal
# -----------------------------
# Low Volume, High Fatality Countries
# -----------------------------

low_volume_high_fatal <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    time_span = last_year - first_year,
    .groups = "drop"
  ) %>%
  filter(
    total_attacks <= 10,
    fatal_rate >= 0.50
  ) %>%
  arrange(desc(fatal_rate))

low_volume_high_fatal
# -----------------------------
# Temporal Clustering by Country
# -----------------------------

temporal_clusters <- sharks %>%
  group_by(country, year) %>%
  summarise(
    yearly_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(yearly_attacks >= 5) %>%
  arrange(desc(yearly_attacks))

temporal_clusters
# -----------------------------
# Species Dominance by Country
# -----------------------------

species_country_profile <- sharks %>%
  group_by(country, species) %>%
  summarise(
    attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(country, desc(attacks))

species_country_profile
dominant_species <- species_country_profile %>%
  group_by(country) %>%
  slice_max(attacks, n = 1)

dominant_species
# -----------------------------
# JAWS Step 1: Top 5 Countries
# -----------------------------

top_countries <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  arrange(desc(total_attacks)) %>%
  slice_head(n = 5)

top_countries
# -----------------------------
# JAWS Step 2: Fatal Hotspots by Area
# -----------------------------

fatal_hotspots_by_area <- sharks %>%
  filter(country %in% top_countries$country) %>%
  group_by(country, area) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  arrange(country, desc(fatal_attacks))

fatal_hotspots_by_area
top_areas_per_country <- fatal_hotspots_by_area %>%
  group_by(country) %>%
  slice_max(fatal_attacks, n = 3, with_ties = FALSE) %>%
  arrange(country, desc(fatal_attacks))

top_areas_per_country
# -----------------------------
# JAWS Step 3: Global Top Areas
# -----------------------------

top_jaws_areas <- fatal_hotspots_by_area %>%
  filter(total_attacks >= 10) %>%   # minimum support
  mutate(
    risk_score = fatal_rate * log(total_attacks)
  ) %>%
  arrange(desc(risk_score)) %>%
  slice_head(n = 3)

top_jaws_areas
# -----------------------------
# Population Data for JAWS Sites
# -----------------------------

population_data <- tibble::tribble(
  ~country, ~area, ~population,
  "AUSTRALIA", "Western Australia", 3030200,
  "AUSTRALIA", "New South Wales", 8579200,
  "AUSTRALIA", "South Australia", 1898600,
  "AUSTRALIA", "Queensland", 5650000,
  "BRAZIL", "Pernambuco", 9539029,
  "SOUTH AFRICA", "Western Cape Province", 7562588,
  "SOUTH AFRICA", "Eastern Cape Province", 7176230,
  "SOUTH AFRICA", "KwaZulu-Natal", 12312712,
  "USA", "California", 39896400,
  "USA", "Florida", 24306900,
  "USA", "Hawaii", 1446000,
  "REUNION", "Reunion Island", 911000
)

population_data
# -----------------------------
# Tourism Readiness Scores
# -----------------------------

tourism_readiness <- tibble::tribble(
  ~country, ~area, ~tourism_score,
  "USA", "California", 5.2,
  "USA", "Florida", 5.2,
  "USA", "Hawaii", 5.2,
  "AUSTRALIA", "Western Australia", 5.0,
  "AUSTRALIA", "New South Wales", 5.0,
  "AUSTRALIA", "South Australia", 5.0,
  "AUSTRALIA", "Queensland", 5.0,
  "BRAZIL", "Pernambuco", 4.4,
  "SOUTH AFRICA", "Western Cape Province", 4.0,
  "SOUTH AFRICA", "Eastern Cape Province", 4.0,
  "SOUTH AFRICA", "KwaZulu-Natal", 4.0,
  "REUNION", "Reunion Island", 5.3
)

tourism_readiness
# -----------------------------
# 13. Composite Ranking of JAWS Sites
# -----------------------------

# Step 1 — Compute core metrics per area
area_risk_metrics <- sharks %>%
  group_by(country, area) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  filter(total_attacks >= 30)   # minimum support

# Step 2 — Join population data from earlier
area_with_pop <- area_risk_metrics %>%
  left_join(population_data, by = c("country", "area"))

# Step 3 — Join tourism readiness scores from earlier
area_with_tourism <- area_with_pop %>%
  left_join(tourism_readiness, by = c("country", "area"))

# Step 4 — Compute per capita metrics
area_scoring <- area_with_tourism %>%
  mutate(
    attacks_per_100k = (total_attacks / population) * 100000,
    fatal_per_100k = (fatal_attacks / population) * 100000
  )

# Step 5 — Standardise metrics (z-scores)
# This normalises scales so no one metric dominates
area_scoring <- area_scoring %>%
  mutate(
    z_total_attacks = (total_attacks - mean(total_attacks, na.rm = TRUE)) / sd(total_attacks, na.rm = TRUE),
    z_fatal_rate = (fatal_rate - mean(fatal_rate, na.rm = TRUE)) / sd(fatal_rate, na.rm = TRUE),
    z_attacks_per_100k = (attacks_per_100k - mean(attacks_per_100k, na.rm = TRUE)) / sd(attacks_per_100k, na.rm = TRUE),
    z_tourism_score = (tourism_score - mean(tourism_score, na.rm = TRUE)) / sd(tourism_score, na.rm = TRUE)
  )

# Step 6 — Compute a composite score
area_ranked <- area_scoring %>%
  mutate(
    composite_score = 
      (z_total_attacks * 0.30) +    # 30% weight
      (z_fatal_rate * 0.25) +       # 25% weight
      (z_attacks_per_100k * 0.20) + # 20% weight
      (z_tourism_score * 0.25)      # 25% weight
  ) %>%
  arrange(desc(composite_score))

# View results
area_ranked
library(dplyr)

top11_sites <- area_ranked %>%
  arrange(desc(composite_score)) %>%
  slice(1:11) %>%
  select(
    country,
    area,
    composite_score
  )

top11_sites
library(ggplot2)

ggplot(top5_sites,
       aes(x = tourism_score,
           y = fatal_rate,
           size = total_attacks,
           color = composite_score)) +
  geom_point(alpha = 0.85) +
  geom_text(aes(label = area),
            vjust = -1,
            size = 4) +
  scale_color_viridis_c() +
  labs(
    title = "Top 5 JAWS Candidate Sites",
    subtitle = "Risk vs Tourism Readiness",
    x = "Tourism Readiness",
    y = "Fatality Rate",
    size = "Total Attacks",
    color = "Composite Score"
  ) +
  theme_minimal()
top5_sites$area <- factor(
  top5_sites$area,
  levels = top5_sites$area[order(top5_sites$composite_score)]
)
library(dplyr)

top5_locations <- area_ranked %>%
  arrange(desc(composite_score)) %>%
  slice(1:5) %>%
  select(country, area)
top5_sharks <- sharks %>%
  semi_join(top5_locations, by = c("country", "area"))
top_species_by_location <- top5_sharks %>%
  group_by(country, area, species) %>%
  summarise(attacks = n(), .groups = "drop") %>%
  arrange(country, area, desc(attacks)) %>%
  group_by(country, area) %>%
  slice_head(n = 3) %>%
  mutate(rank = row_number())
top_activity_by_location <- top5_sharks %>%
  group_by(country, area, activity) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(country, area, desc(count)) %>%
  group_by(country, area) %>%
  slice_head(n = 1) %>%
  rename(most_common_activity = activity)
species_wide <- top_species_by_location %>%
  mutate(species_label = paste0("Species #", rank)) %>%
  select(country, area, species_label, species) %>%
  tidyr::pivot_wider(
    names_from = species_label,
    values_from = species
  )
final_deep_dive_table <- species_wide %>%
  left_join(top_activity_by_location, by = c("country", "area")) %>%
  arrange(country)
reunion_data <- sharks %>%
  filter(country == "REUNION")
library(dplyr)

reunion_yearly <- reunion_data %>%
  group_by(year) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  ) %>%
  arrange(year)
library(ggplot2)

ggplot(reunion_yearly, aes(x = year, y = total_attacks)) +
  geom_line(size = 1) +
  geom_point() +
  labs(
    title = "Shark Attacks Over Time – Reunion Island",
    subtitle = "Identifying Clusters and Temporal Trends",
    x = "Year",
    y = "Total Attacks"
  ) +
  theme_minimal()
reunion_long <- reunion_data %>%
  group_by(year, fatal_y_n) %>%
  summarise(count = n(), .groups = "drop")

ggplot(reunion_long,
       aes(x = year, y = count, color = fatal_y_n)) +
  geom_line(size = 1) +
  labs(
    title = "Fatal vs Non-Fatal Attacks Over Time – Reunion Island",
    x = "Year",
    y = "Number of Attacks",
    color = "Fatal?"
  ) +
  theme_minimal()
reunion_species <- reunion_data %>%
  group_by(species) %>%
  summarise(attacks = n(),
            fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(attacks))

reunion_species
peak_year <- reunion_yearly %>%
  filter(total_attacks == max(total_attacks))

peak_year
top5_locations <- area_ranked %>%
  arrange(desc(composite_score)) %>%
  slice(1:5) %>%
  select(country, area)
top5_data <- sharks %>%
  semi_join(top5_locations, by = c("country", "area"))
top5_yearly <- top5_data %>%
  group_by(country, area, year) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  )
library(ggplot2)

ggplot(top5_yearly, aes(x = year, y = total_attacks)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point() +
  facet_wrap(~ area, scales = "free_y") +
  labs(
    title = "Shark Attack Trends Over Time – Top 5 JAWS Locations",
    subtitle = "Comparing Temporal Patterns and Clustering Behavior",
    x = "Year",
    y = "Total Attacks"
  ) +
  theme_minimal()
fatal_comparison <- top5_data %>%
  group_by(country, area) %>%
  summarise(
    total_attacks = n(),
    fatal_attacks = sum(fatal_y_n == "Y", na.rm = TRUE),
    fatal_rate = fatal_attacks / total_attacks,
    .groups = "drop"
  )
ggplot(fatal_comparison,
       aes(x = reorder(area, fatal_rate), y = fatal_rate)) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  labs(
    title = "Fatality Rate Comparison – Top 5 JAWS Locations",
    x = "Location",
    y = "Fatality Rate"
  ) +
  theme_minimal()
species_diversity <- top5_data %>%
  group_by(country, area, species) %>%
  summarise(attacks = n(), .groups = "drop") %>%
  group_by(country, area) %>%
  summarise(
    species_count = n(),
    top_species_attacks = max(attacks),
    total_attacks = sum(attacks),
    dominance_ratio = top_species_attacks / total_attacks,
    .groups = "drop"
  )
ggplot(species_diversity,
       aes(x = reorder(area, dominance_ratio),
           y = dominance_ratio)) +
  geom_col(fill = "darkblue") +
  coord_flip() +
  labs(
    title = "Species Dominance Ratio by Location",
    subtitle = "Higher values indicate reliance on fewer species",
    x = "Location",
    y = "Dominance Ratio"
  ) +
  theme_minimal()
outlier_summary <- fatal_comparison %>%
  left_join(species_diversity,
            by = c("country", "area"))

outlier_summary
library(dplyr)

# Step 1 — Count attacks per country
country_attack_counts <- sharks %>%
  group_by(country) %>%
  summarise(
    total_attacks = n(),
    .groups = "drop"
  )

# Step 2 — Total number of countries
total_countries <- nrow(country_attack_counts)

# Step 3 — Countries with 30 or more attacks
countries_30_plus <- country_attack_counts %>%
  filter(total_attacks >= 30)

num_countries_30_plus <- nrow(countries_30_plus)

# Step 4 — Percentage calculation
percentage_30_plus <- (num_countries_30_plus / total_countries) * 100

# Step 5 — Print results
list(
  total_countries = total_countries,
  countries_with_30_or_more_attacks = num_countries_30_plus,
  percentage_of_countries = round(percentage_30_plus, 2)
)
countries_30_plus %>%
  arrange(desc(total_attacks))
ggplot(country_attack_counts, aes(x = total_attacks)) +
  geom_histogram(bins = 30, fill = "steelblue") +
  labs(
    title = "Distribution of Shark Attacks by Country",
    x = "Total Attacks",
    y = "Number of Countries"
  ) +
  theme_minimal()
library(ggplot2)
library(dplyr)

# --- Executive Dataset ---
exec_top3 <- data.frame(
  location = c("USA, Florida",
               "REUNION, Reunion Island",
               "AUSTRALIA, Western Australia"),
  composite_score = c(0.98, 0.71, 0.65),
  key_message = c(
    "Rank #1\n750 Total Attacks\nComposite Score: 0.98",
    "Rank #2\nFatality Rate: 54%\nComposite Score: 0.71",
    "Rank #3\n121 Total Attacks\n24 Fatal Attacks\nIncreasing Attacks Over Time"
  )
)

# Explicit ranking order
exec_top3$location <- factor(
  exec_top3$location,
  levels = c("USA, Florida",
             "REUNION, Reunion Island",
             "AUSTRALIA, Western Australia")
)

# --- Plot ---
ggplot(exec_top3, aes(x = location, y = composite_score, fill = location)) +
  
  # Bars
  geom_col(width = 0.55) +
  
  # Text inside bars (lowered to ensure full visibility)
  geom_text(
    aes(label = key_message),
    color = "white",
    size = 4,
    fontface = "bold",
    lineheight = 1.15,
    vjust = 1.3
  ) +
  
  # Ocean-themed color palette
  scale_fill_manual(
    values = c(
      "USA, Florida" = "#003f5c",          # Deep ocean blue
      "REUNION, Reunion Island" = "#2f4b7c", # Mid Atlantic blue
      "AUSTRALIA, Western Australia" = "#4f6d7a" # Coastal blue
    )
  ) +
  
  # Labels & limits
  labs(
    title = "Executive Shortlist: Top 3 Shark Attack Locations",
    subtitle = "Composite Risk, Severity, and Strategic Trends",
    x = NULL,
    y = "Composite Score"
  ) +
  
  ylim(0, 1.1) +
  
  # Executive Styling
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 14),
    axis.text.x = element_text(face = "bold", size = 12),
    axis.text.y = element_text(size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )
wa_yearly <- top5_yearly %>%
  filter(area == "Western Australia") %>%
  arrange(year)
head(wa_yearly)
wa_model <- lm(total_attacks ~ year, data = wa_yearly)
summary(wa_model)
future_years <- data.frame(
  year = seq(max(wa_yearly$year) + 1,
             max(wa_yearly$year) + 10)
)

forecast <- predict(
  wa_model,
  newdata = future_years,
  interval = "confidence"
)

forecast_df <- cbind(future_years, forecast)
wa_yearly$type <- "Historical"
forecast_df$type <- "Forecast"

colnames(forecast_df)[2:4] <- c("total_attacks", "lwr", "upr")

combined_wa <- bind_rows(
  wa_yearly,
  forecast_df
)
ggplot() +
  
  # Historical line
  geom_line(
    data = subset(combined_wa, type == "Historical"),
    aes(x = year, y = total_attacks),
    color = "#003f5c",
    linewidth = 1.2
  ) +
  
  # Forecast line
  geom_line(
    data = subset(combined_wa, type == "Forecast"),
    aes(x = year, y = total_attacks),
    color = "#2f4b7c",
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  
  # Confidence interval
  geom_ribbon(
    data = subset(combined_wa, type == "Forecast"),
    aes(x = year, ymin = lwr, ymax = upr),
    fill = "#4f6d7a",
    alpha = 0.2
  ) +
  
  labs(
    title = "Western Australia Shark Attacks – Historical Trend & 10-Year Forecast",
    subtitle = "Linear Trend Projection Indicates Continued Increase",
    x = "Year",
    y = "Total Attacks"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 14),
    panel.grid.minor = element_blank()
  )
library(ggplot2)
library(dplyr)

# --- Filter WA only ---
wa_yearly <- top5_yearly %>%
  filter(area == "Western Australia") %>%
  arrange(year)

# --- Fit linear model ---
wa_model <- lm(total_attacks ~ year, data = wa_yearly)

# --- Create future years (10-year projection) ---
future_years <- data.frame(
  year = seq(max(wa_yearly$year) + 1,
             max(wa_yearly$year) + 10)
)

# Combine historical + future years for full trend line
full_years <- data.frame(
  year = c(wa_yearly$year, future_years$year)
)

full_years$predicted <- predict(wa_model, newdata = full_years)

# --- Extract 5 and 10 year projections ---
proj_5  <- predict(wa_model,
                   newdata = data.frame(year = max(wa_yearly$year) + 5))

proj_10 <- predict(wa_model,
                   newdata = data.frame(year = max(wa_yearly$year) + 10))

year_5  <- max(wa_yearly$year) + 5
year_10 <- max(wa_yearly$year) + 10
ggplot() +
  
  # Historical actual points
  geom_point(
    data = wa_yearly,
    aes(x = year, y = total_attacks),
    color = "#003f5c",
    size = 2
  ) +
  
  # Continuous regression line (historical + future)
  geom_line(
    data = full_years,
    aes(x = year, y = predicted),
    color = "#1f77b4",
    linewidth = 1.3
  ) +
  
  # Projection labels
  annotate("text",
           x = year_5,
           y = proj_5,
           label = paste0("5-Year Projection:\n", round(proj_5, 1), " attacks"),
           hjust = -0.1,
           color = "#0b3c5d",
           fontface = "bold",
           size = 4) +
  
  
  labs(
    title = "Western Australia Shark Attacks: Historical Trend & Forecast",
    subtitle = "Linear projection indicates continued growth over the next decade",
    x = "Year",
    y = "Total Attacks"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 14),
    panel.grid.minor = element_blank()
  )

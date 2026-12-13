# Title: Public Health Sector Analysis
# Author: Kerri Rose Riley
# Purpose: Geographic and Urban/Rural Distribution of Inpatient and Outpatient Rehabilitation
# Output: Figures and Quarto Document typeset as a .pdf

# Set the working directory
setwd("~/Desktop/Current Classes/Public Health (783)/Public Health Final Code")

# Import Packages
library(tidyverse)  # ggplot2, dplyr, readr, stringr
library(readxl)     # read_excel() for NST-EST2025-POP.xlsx
library(socviz)     # states_sf
library(sf)         # geom_sf()
library(statebins)  # geom_statebins()
library(ggrepel)    # geom_text_repel()
library(maps)       # state outlines
library(scales)     # comma formatting

# 1. Load all datasets (matching exact filenames in Data/)
inpatient  <- read_csv("Data/Inpatient.csv")
outpatient <- read_csv("Data/DAC_NationalDownloadableFile.csv")
ruca       <- read_csv("Data/RUCA-codes-2020-zipcode.csv") %>%
  mutate(zip5 = str_pad(as.character(ZIPCode), width = 5, side = "left", pad = "0")) %>%
  select(zip5, PrimaryRUCA)

# 2. Build summary tables and clean 2025 Census population (.xlsx)
inpatient_summary <- inpatient %>%
  group_by(State) %>%
  summarize(
    facility_count = n_distinct(`CMS Certification Number (CCN)`, na.rm = TRUE),
    .groups = "drop"
  )

outpatient_rehab_summary <- outpatient %>%
  filter(str_detect(
    pri_spec,
    regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
  )) %>%
  group_by(State) %>%
  summarize(
    clinic_locations = n_distinct(adrs_id, na.rm = TRUE),
    .groups = "drop"
  )

# Census NST-EST2025-POP.xlsx has 3 header rows and leading dots on state names (e.g. ".New York")
pop_raw <- read_excel("Data/NST-EST2025-POP.xlsx", skip = 3)
pop_2025 <- pop_raw %>%
  rename(area_name = 1, pop_2025 = ncol(pop_raw)) %>%
  mutate(
    clean_name = str_remove(area_name, "^\\."),
    st = if_else(clean_name == "District of Columbia", "DC", state.abb[match(clean_name, state.name)]),
    pop_2025 = as.numeric(pop_2025)
  ) %>%
  filter(!is.na(st)) %>%
  select(st, pop_2025)

# Small Northeast states where centered labels overlap
small_states <- c("CT", "DE", "DC", "MD", "MA", "NH", "NJ", "RI", "VT")

# Map 1A: Inpatient Facilities (Numbers only, sqrt color scale)
states_map_inpatient_per_cap <- states_sf %>%
  left_join(inpatient_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(facilities_per_100k = (facility_count / pop_2025) * 100000)

map_inpatient <- ggplot(states_map_inpatient_per_cap) +
  geom_sf(aes(fill = facilities_per_100k),
          color = "gray70",
          linewidth = 0.25) +
  geom_sf_text(
    data = filter(states_map_inpatient_per_cap, !st %in% small_states),
    aes(
      label = comma(facility_count),
      color = facilities_per_100k > 0.55
    ),
    size = 2.4,
    fontface = "bold",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  geom_text_repel(
    data = filter(states_map_inpatient_per_cap, st %in% small_states, !is.na(facility_count)),
    aes(label = comma(facility_count), geometry = geometry),
    stat = "sf_coordinates",
    size = 2.1,
    fontface = "bold",
    color = "black",
    min.segment.length = 0,
    segment.size = 0.2,
    box.padding = 0.15,
    max.overlaps = Inf
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white")) +
  scale_fill_gradient(
    low = "white",
    high = "#b2182b",
    trans = "sqrt",
    na.value = "gray90",
    labels = label_number(accuracy = 0.01),
    name = "Facilities per 100k"
  ) +
  labs(
    title = "CMS Inpatient Rehabilitation Facilities per 100,000 Residents",
    subtitle = "Shading shows facilities per 100k residents (sqrt scale, 2025 Census);\nlabels show total certified facilities",
    caption = "Sources: CMS IRF Provider Data & U.S. Census Bureau (NST-EST2025-POP)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9, hjust = 0.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "bottom",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.width = unit(1.2, "cm")
  )

map_inpatient

#  Outpatient Clinics (Numbers only, sqrt color scale)
states_map_outpatient_per_cap <- states_sf %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State")) %>%
  left_join(pop_2025, by = "st") %>%
  mutate(clinics_per_100k = (clinic_locations / pop_2025) * 100000)

map_outpatient <- ggplot(states_map_outpatient_per_cap) +
  geom_sf(aes(fill = clinics_per_100k),
          color = "gray70",
          linewidth = 0.25) +
  geom_sf_text(
    data = filter(states_map_outpatient_per_cap, !st %in% small_states),
    aes(
      label = comma(clinic_locations),
      color = clinics_per_100k > 20
    ),
    size = 2.3,
    fontface = "bold",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  geom_text_repel(
    data = filter(states_map_outpatient_per_cap, st %in% small_states, !is.na(clinic_locations)),
    aes(label = comma(clinic_locations), geometry = geometry),
    stat = "sf_coordinates",
    size = 2.1,
    fontface = "bold",
    color = "black",
    min.segment.length = 0,
    segment.size = 0.2,
    box.padding = 0.15,
    max.overlaps = Inf
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white")) +
  scale_fill_gradient(
    low = "white",
    high = "#b2182b",
    trans = "sqrt",
    na.value = "gray90",
    labels = comma,
    name = "Clinics per 100k"
  ) +
  labs(
    title = "CMS Outpatient Rehabilitation Clinics per 100,000 Residents",
    subtitle = "Shading shows clinics per 100k residents (sqrt scale, 2025 Census);\nlabels show total unique clinic locations",
    caption = "Sources: CMS Doctors and Clinicians File & U.S. Census Bureau (NST-EST2025-POP)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9, hjust = 0.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "bottom",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.width = unit(1.2, "cm")
  )

map_outpatient

# 5. Inpatient Quality Measure (Unadjusted Readmission Rate by State with Rate Labels)
readmission_summary <- inpatient %>%
  filter(`Measure Code` == "I_018_01_PPR_WI_OBS_RATE") %>%
  mutate(Score_num = as.numeric(Score)) %>%
  filter(!is.na(Score_num)) %>%
  group_by(State) %>%
  summarize(mean_readm_rate = mean(Score_num, na.rm = TRUE), .groups = "drop")

states_map_readm <- states_sf %>%
  left_join(readmission_summary, by = c("st" = "State"))

# Midpoint threshold so text automatically turns white on darker red states
readm_mid <- mean(range(states_map_readm$mean_readm_rate, na.rm = TRUE))

map2 <- ggplot(states_map_readm) +
  geom_sf(aes(fill = mean_readm_rate),
          color = "gray70",
          linewidth = 0.25) +
  # Centered rate labels for larger states
  geom_sf_text(
    data = filter(states_map_readm, !st %in% small_states),
    aes(
      label = number(mean_readm_rate, accuracy = 0.1),
      color = mean_readm_rate > readm_mid
    ),
    size = 2.3,
    fontface = "bold",
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  # Repelled rate labels for small Northeast states
  geom_text_repel(
    data = filter(states_map_readm, st %in% small_states, !is.na(mean_readm_rate)),
    aes(label = number(mean_readm_rate, accuracy = 0.1), geometry = geometry),
    stat = "sf_coordinates",
    size = 2.1,
    fontface = "bold",
    color = "black",
    min.segment.length = 0,
    segment.size = 0.2,
    box.padding = 0.15,
    max.overlaps = Inf
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white")) +
  scale_fill_gradient(
    low = "white",
    high = "#b2182b",
    na.value = "gray90",
    labels = label_number(accuracy = 0.1),
    name = "Avg Readmission Rate (%)"
  ) +
  labs(
    title = "Average Inpatient Potentially Preventable Readmission Rate by State",
    subtitle = "Lower rates (lighter shading) indicate higher quality post-acute care transitions;\nlabels show state mean readmission rate (%)",
    caption = "Source: CMS Inpatient Rehabilitation Facility (IRF) Quality Reporting Program"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9, hjust = 0.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "bottom",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.width = unit(1.2, "cm")
  )

map2

# 6. Outpatient Urban vs. Rural Summary
outpatient_ruca <- outpatient %>%
  filter(str_detect(
    pri_spec,
    regex("PHYSICAL THERAPIST|OCCUPATIONAL THERAPIST|SPEECH.?LANGUAGE PATHOLOGIST", ignore_case = TRUE)
  )) %>%
  mutate(zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)) %>%
  left_join(ruca, by = "zip5") %>%
  mutate(
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  filter(!is.na(area_type))

state_rural_urban <- outpatient_ruca %>%
  group_by(State, area_type) %>%
  summarize(clinic_locations = n_distinct(adrs_id, na.rm = TRUE), .groups = "drop")

top_states <- state_rural_urban %>%
  group_by(State) %>%
  summarize(total = sum(clinic_locations), .groups = "drop") %>%
  slice_max(total, n = 15) %>%
  pull(State)

bar_ruca <- state_rural_urban %>%
  filter(State %in% top_states) %>%
  ggplot(aes(x = reorder(State, clinic_locations, sum), y = clinic_locations, fill = area_type)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Urban (Metro)"     = "#4A607A",
      "Rural (Non-Metro)" = "#A7C4A0"
    ),
    name = "Area Classification"
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Top 15 States by Outpatient Rehabilitation Clinics\n(Urban vs. Rural)",
    subtitle = "Medicare-enrolled PT, OT, and SLP locations classified by USDA RUCA codes",
    x = NULL,
    y = "Unique Clinic Locations",
    caption = "Source: CMS Doctors and Clinicians File & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    legend.position = "bottom"
  )

bar_ruca

# 7. Bar Chart 2: Inpatient (IRF) Urban vs. Rural Summary
inpatient_ruca <- inpatient %>%
  distinct(`CMS Certification Number (CCN)`, State, `ZIP Code`) %>%
  mutate(zip5 = str_sub(str_pad(as.character(`ZIP Code`), width = 5, side = "left", pad = "0"), 1, 5)) %>%
  left_join(ruca, by = "zip5") %>%
  mutate(
    area_type = case_when(
      PrimaryRUCA %in% c(1, 2, 3) ~ "Urban (Metro)",
      PrimaryRUCA %in% 4:10       ~ "Rural (Non-Metro)",
      TRUE                        ~ NA_character_
    )
  ) %>%
  filter(!is.na(area_type))

inpatient_rural_urban <- inpatient_ruca %>%
  group_by(State, area_type) %>%
  summarize(facility_count = n_distinct(`CMS Certification Number (CCN)`), .groups = "drop")

top_irf_states <- inpatient_rural_urban %>%
  group_by(State) %>%
  summarize(total = sum(facility_count), .groups = "drop") %>%
  slice_max(total, n = 15) %>%
  pull(State)

bar_irf_ruca <- inpatient_rural_urban %>%
  filter(State %in% top_irf_states) %>%
  ggplot(aes(x = reorder(State, facility_count, sum), y = facility_count, fill = area_type)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Urban (Metro)"     = "#4A607A",
      "Rural (Non-Metro)" = "#A7C4A0"
    ),
    name = "Area Classification"
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Top 15 States by Inpatient Rehabilitation Facilities\n(Urban vs. Rural)",
    subtitle = "Medicare-certified IRFs classified by USDA RUCA codes",
    x = NULL,
    y = "Total Certified IRFs",
    caption = "Source: CMS IRF Provider Data & USDA ERS 2020 RUCA Codes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    legend.position = "bottom"
  )

bar_irf_ruca


# Certificate of Need Laws (Rehabilitation - 2026 Status)
con_raw <- read_excel("Data/CON_National_Panel_1964-2025 Version 1.0.xlsx", sheet = "CON Panel")

con_rehab_2026 <- con_raw %>%
  filter(year == 2025) %>%
  mutate(
    # Update 2025 baseline for 2026 legislation:
    # NC repealed CON for inpatient rehab facilities/beds eff. Oct 1, 2026 (S.L. 2026-41 / SB 257)
    rehab_con_2026 = if_else(State.Abr == "NC", 0, Rehab),
    con_status = factor(
      if_else(rehab_con_2026 == 1, "CON Required (22 States)", "No Rehab CON (28 States + DC)"),
      levels = c("CON Required (22 States)", "No Rehab CON (28 States + DC)")
    )
  ) %>%
  select(st = State.Abr, rehab_con_2026, con_status)

states_map_con <- states_sf %>%
  left_join(con_rehab_2026, by = "st") %>%
  mutate(
    # DC is not in the 50-state panel; assign to No Rehab CON for complete map coverage
    con_status = replace_na(con_status, "No Rehab CON (28 States + DC)"),
    rehab_con_2026 = replace_na(rehab_con_2026, 0)
  )

map_con_rehab <- ggplot(states_map_con) +
  geom_sf(aes(fill = con_status),
          color = "gray70",
          linewidth = 0.25) +
  geom_sf_text(
    data = filter(states_map_con, !st %in% small_states),
    aes(label = st),
    color = "black",
    size = 2.4,
    fontface = "bold"
  ) +
  geom_text_repel(
    data = filter(states_map_con, st %in% small_states),
    aes(label = st, geometry = geometry),
    stat = "sf_coordinates",
    size = 2.1,
    fontface = "bold",
    color = "black",
    min.segment.length = 0,
    segment.size = 0.2,
    box.padding = 0.15,
    max.overlaps = Inf
  ) +
  scale_fill_manual(
    values = c(
      "CON Required (22 States)"      = "#b2182b",
      "No Rehab CON (28 States + DC)" = "#f0f0f0"
    ),
    name = "2026 Regulatory Status"
  ) +
  labs(
    title = "State Certificate of Need (CON) Laws for Rehabilitation (2026)",
    subtitle = "22 states require CON approval for rehabilitation facilities/beds (reflects NC repeal effective Oct. 1, 2026)",
    caption = "Sources: CON National Panel (1964–2025 v1.0) & 2026 State Session Laws (NC S.L. 2026-41)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9, hjust = 0.5),
    plot.caption = element_text(size = 7.5, color = "gray40", hjust = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "bottom",
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 8.5)
  )

map_con_rehab
ggsave("Figures/fig6.png", plot = map_con_rehab, width = 8.5, height = 5.5, dpi = 300, bg = "white")



# ==============================================================================
# Two-Sample t-Tests: Rehabilitation CON Laws (2026 Status)
# ==============================================================================

# 1. Combine state-level metrics with 2026 CON status
ttest_df <- pop_2025 %>%
  left_join(con_rehab_2026, by = "st") %>%
  mutate(rehab_con_2026 = replace_na(rehab_con_2026, 0)) %>%
  left_join(inpatient_summary, by = c("st" = "State")) %>%
  left_join(outpatient_rehab_summary, by = c("st" = "State")) %>%
  left_join(readmission_summary, by = c("st" = "State")) %>%
  mutate(
    facility_count   = replace_na(facility_count, 0),
    clinic_locations = replace_na(clinic_locations, 0),
    irf_per_100k     = (facility_count / pop_2025) * 100000,
    clinics_per_100k = (clinic_locations / pop_2025) * 100000
  )

# 2. Run Welch's two-sample t-tests (CON = 1 vs. No CON = 0)
t_irf     <- t.test(irf_per_100k ~ rehab_con_2026, data = ttest_df)
t_out     <- t.test(clinics_per_100k ~ rehab_con_2026, data = ttest_df)
t_readm   <- t.test(mean_readm_rate ~ rehab_con_2026, data = ttest_df)

# 3. Print full R t-test outputs
t_irf
t_out
t_readm

# 4. Clean summary table of t-test results
ttest_summary <- tibble(
  Outcome      = c("Inpatient Rehab Facilities per 100k",
                   "Outpatient Rehab Clinics per 100k",
                   "Mean Inpatient Readmission Rate (%)"),
  Mean_No_CON  = c(t_irf$estimate[1], t_out$estimate[1], t_readm$estimate[1]),
  Mean_CON     = c(t_irf$estimate[2], t_out$estimate[2], t_readm$estimate[2]),
  t_statistic  = c(t_irf$statistic,   t_out$statistic,   t_readm$statistic),
  df           = c(t_irf$parameter,   t_out$parameter,   t_readm$parameter),
  p_value      = c(t_irf$p.value,     t_out$p.value,     t_readm$p.value),
  Significant  = if_else(p_value < 0.05, "Yes (p < 0.05)", "No")
)

print(ttest_summary)





# Save the figures with taller aspect ratios so text never crowds
ggsave("Figures/fig1.png", plot = map_inpatient,  width = 8.5, height = 5.5, dpi = 300, bg = "white")
ggsave("Figures/fig2.png", plot = map_outpatient, width = 8.5, height = 5.5, dpi = 300, bg = "white")
ggsave("Figures/fig3.png", plot = map2,           width = 8.5, height = 5.5, dpi = 300, bg = "white")
ggsave("Figures/fig4.png", plot = bar_ruca,       width = 7.5, height = 5.2, dpi = 300, bg = "white")
ggsave("Figures/fig5.png", plot = bar_irf_ruca,   width = 7.5, height = 5.2, dpi = 300, bg = "white")
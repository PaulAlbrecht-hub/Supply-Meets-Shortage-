# Bachelor Thesis: Supply Meets Shortage?

# Paul Albrecht 
# Chair of Empirical Economics - Prof. Dr. Marco Caliendo 
# Supervisor: Sophie Wagner 
# (official) date of submission: 28.10.2026
# actual date of submission: 18.08.2026

################################################################################
# R-Script:
# Cleans the meinNOW supply data, links it to the Federal Employment Agency's
# shortage indicators, and builds every table/figure cited in the thesis

################################################################################

# install.packages(c("tidyverse", "janitor", "sf", "broom")) 

# 1. Load packages
library(tidyverse)
library(janitor)     
library(sf)          # for reading shapefiles and drawing maps
library(broom)       

setwd("YOUR_PATH/Submission/code")

# 2. Settings
base     <- "../data"
plot_dir <- "../output/plots"
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

# These are the three qualification tiers the reports shortage scores for
selected_niveaus <- c("Fachkräfte", "Spezialisten", "Experten")

# All 16 German states
valid_states <- c(
  "Baden-Württemberg", "Bayern", "Berlin", "Brandenburg", "Bremen", "Hamburg",
  "Hessen", "Mecklenburg-Vorpommern", "Niedersachsen", "Nordrhein-Westfalen",
  "Rheinland-Pfalz", "Saarland", "Sachsen", "Sachsen-Anhalt",
  "Schleswig-Holstein", "Thüringen"
)

# 3. Load raw data 
# Read in all the raw files we need
now_raw      <- read_delim(file.path(base, "meinNow_merged_v2.csv"), delim = ";", show_col_types = FALSE)
mapping_raw  <- read_delim(file.path(base, "new_mapping_kldb.csv"), delim = ";", show_col_types = FALSE)
shortage_raw <- read_delim(file.path(base, "epaliste_clean.csv"), delim = ";",
                           locale = locale(decimal_mark = ","), show_col_types = FALSE)
geo_raw      <- read_delim(file.path(base, "DE_plz_geonames.txt"), delim = "\t",
                           col_names = FALSE, show_col_types = FALSE)
popul_size   <- read_delim(file.path(base, "popul_size.txt"), delim = ";", show_col_types = FALSE)
kldb_lookup  <- read_delim(file.path(base, "kldb_lookup_en.csv"), delim = ";", show_col_types = FALSE)

# Quick check that the supply file looks right
glimpse(now_raw)

# Pull out English labels for each KldB digit level so we can label tables later
kldb1_labels <- kldb_lookup %>% filter(level == 1) %>% select(kldb_1digit = code, kldb_1digit_label = label_en)
kldb2_labels <- kldb_lookup %>% filter(level == 2) %>% select(kldb_2digit = code, kldb_2digit_label = label_en)
kldb3_labels <- kldb_lookup %>% filter(level == 3) %>% select(kldb_3digit = code, kldb_3digit_label = label_en)

# 4. Clean supply data and map to occupations 
# Start by cleaning column names and keeping only the three training types we care about
now <- now_raw %>%
  clean_names() %>%
  filter(
    bildungsart %in% c("BERUFLICHE_QUALIFIZIERUNG", "AUFSTIEGSWEITERBILDUNG", "TEILQUALIFIZIERUNG"),
    !is.na(angebot_id),
    !is.na(such_bereich_code)
  ) %>%
  mutate(plz = str_pad(as.character(plz), 5, pad = "0"))  # make sure postcodes stay 5 digits

# Clean the mapping table and flag topics that don't match any occupation
mapping <- mapping_raw %>%
  clean_names() %>%
  mutate(
    not_applicable = tolower(as.character(not_applicable)) == "true",
    across(c(kldb_1digit, kldb_2digit, kldb_3digit), ~ na_if(as.character(.x), ""))
  )

# Build a bridge table that links each topic to its KldB occupation codes
bridge <- mapping %>%
  filter(!not_applicable) %>%
  select(bereich_code, spez_label, kldb_1digit, kldb_2digit, kldb_3digit) %>%
  distinct()

# Make a lookup from postcode to state (Bundesland)
geo <- geo_raw %>%
  transmute(plz = str_pad(as.character(X2), 5, pad = "0"), bundesland = X4) %>%
  distinct(plz, .keep_all = TRUE)

# Also make a lookup from postcode to county (Landkreis) for the map later
geo_kreis <- geo_raw %>%
  transmute(
    plz = str_pad(as.character(X2), 5, pad = "0"),
    AGS = str_pad(str_remove(as.character(X9), "\\.0$"), 5, pad = "0")
  ) %>%
  filter(!is.na(plz), !is.na(AGS)) %>%
  distinct(plz, AGS)

# Attach state info to each supply row, then attach occupation codes
now        <- now %>% left_join(geo, by = "plz")
now_mapped <- now %>% left_join(bridge, by = c("such_bereich_code" = "bereich_code", "such_thema" = "spez_label"))

# 5. Clean shortage data 
# Convert the German decimal comma to a period and extract KldB digits
shortage <- shortage_raw %>%
  clean_names() %>%
  mutate(
    gesamtbewertung = as.numeric(str_replace(gesamtbewertung, ",", ".")),
    kldb_3digit = str_pad(str_sub(as.character(beruf_schluessel), 1, 3), 3, pad = "0"),
    kldb_2digit = str_sub(kldb_3digit, 1, 2),
    kldb_1digit = str_sub(kldb_3digit, 1, 1)
  )

# Some states are reported as combined pairs (e.g. "Brandenburg / Berlin"), so split them
shortage_state <- shortage %>%
  filter(bundesland_schluessel != "d", anforderungsniveau %in% selected_niveaus) %>%
  separate_rows(bundesland, sep = " / ") %>%
  filter(bundesland %in% valid_states)

# Helper function: get the national mean shortage score at whatever KldB level we pass in
nat_shortage_by <- function(code_col, niveaus = selected_niveaus) {
  shortage %>%
    filter(bundesland_schluessel == "d", anforderungsniveau %in% niveaus) %>%
    group_by(.data[[code_col]]) %>%
    summarise(mean_shortage = mean(gesamtbewertung, na.rm = TRUE), .groups = "drop")
}

# 6. Descriptive tables
# Little helper to turn counts into percentages
share_pct <- function(x) round(100 * x / sum(x), 1)

# Table showing how many rows we keep at each cleaning step
desc_sample <- tibble(
  step = c(
    "Raw supply rows",
    "After filtering (Bildungsart, non-missing IDs)",
    "Unique offers",
    "Rows with geographic match (PLZ -> Bundesland)",
    "Rows with KldB-2 mapping (topic -> occupation)"
  ),
  n = c(
    nrow(now_raw), nrow(now), n_distinct(now$angebot_id),
    sum(!is.na(now$bundesland)), sum(!is.na(now_mapped$kldb_2digit))
  )
)
desc_sample

# What kinds of training programmes are in the raw data?
desc_bildungsart <- now_raw %>%
  clean_names() %>%
  count(bildungsart, sort = TRUE, name = "n_rows") %>%
  mutate(share = share_pct(n_rows))
desc_bildungsart

# How many offers per state, and per 100k labour force?
desc_state <- now %>%
  filter(bundesland %in% valid_states) %>%
  distinct(angebot_id, bundesland) %>%
  count(bundesland, name = "n_offers") %>%
  left_join(popul_size, by = "bundesland") %>%
  mutate(offers_per_100k_labor_force = round(n_offers / erwerbspersonen * 1e5, 1)) %>%
  select(bundesland, n_offers, offers_per_100k_labor_force) %>%
  arrange(desc(offers_per_100k_labor_force))
desc_state

# Average shortage score by state
desc_shortage_state <- shortage_state %>%
  group_by(bundesland) %>%
  summarise(mean_shortage = round(mean(gesamtbewertung, na.rm = TRUE), 3), .groups = "drop") %>%
  arrange(desc(mean_shortage))
desc_shortage_state

# What delivery modes do the offers use?
desc_delivery <- now %>%
  filter(!is.na(unterrichtsform)) %>%
  count(unterrichtsform, sort = TRUE, name = "n_rows") %>%
  mutate(share = share_pct(n_rows))
desc_delivery

# Cost buckets
desc_cost <- now %>%
  count(kosten_bucket, sort = TRUE, name = "n_rows") %>%
  mutate(share = share_pct(n_rows))
desc_cost

# Duration categories
desc_duration <- now %>%
  mutate(dauer_bez = replace_na(dauer_bez, "Missing/Unknown")) %>%
  count(dauer_bez, sort = TRUE, name = "n_rows") %>%
  mutate(share = share_pct(n_rows))
desc_duration

# Which occupations show up in offers that have no postcode?
no_plz_offer_types <- now_mapped %>%
  filter(is.na(plz), !is.na(kldb_2digit)) %>%
  distinct(angebot_id, kldb_2digit) %>%
  count(kldb_2digit, sort = TRUE, name = "n_offers") %>%
  left_join(kldb2_labels, by = "kldb_2digit")
no_plz_offer_types

# 7. Supply by KldB level
# Count unique offers at each KldB digit level and attach labels

sup_k1 <- now_mapped %>%
  filter(!is.na(kldb_1digit)) %>%
  distinct(angebot_id, kldb_1digit) %>%
  left_join(kldb1_labels, by = "kldb_1digit") %>%
  count(kldb_1digit, kldb_1digit_label, name = "n_offers") %>%
  mutate(share_pct = round(100 * n_offers / sum(n_offers), 1))
sup_k1

sup_k2 <- now_mapped %>%
  filter(!is.na(kldb_2digit)) %>%
  distinct(angebot_id, kldb_2digit) %>%
  left_join(kldb2_labels, by = "kldb_2digit") %>%
  count(kldb_2digit, kldb_2digit_label, name = "n_offers") %>%
  mutate(share_pct = round(100 * n_offers / sum(n_offers), 1))
sup_k2

sup_k3 <- now_mapped %>%
  filter(!is.na(kldb_3digit)) %>%
  distinct(angebot_id, kldb_3digit) %>%
  left_join(kldb3_labels, by = "kldb_3digit") %>%
  count(kldb_3digit, kldb_3digit_label, name = "n_offers") %>%
  mutate(share_pct = round(100 * n_offers / sum(n_offers), 1))
sup_k3

# State-level supply counts at KldB-2 and KldB-3
sup_st_k2 <- now_mapped %>%
  filter(bundesland %in% valid_states, !is.na(kldb_2digit)) %>%
  distinct(angebot_id, bundesland, kldb_2digit) %>%
  count(bundesland, kldb_2digit, name = "n_offers")

sup_st_k3 <- now_mapped %>%
  filter(bundesland %in% valid_states, !is.na(kldb_3digit)) %>%
  distinct(angebot_id, bundesland, kldb_3digit) %>%
  count(bundesland, kldb_3digit, name = "n_offers")

# 8. Compare continuing training vs reorientation programmes
# Reorientation programmes are things like Umschulung
reorientation_types <- c("UMSCHULUNG", "BERUFSABSCHLUSS_NACHHOLEN")

now_reorientation <- now_raw %>%
  clean_names() %>%
  filter(bildungsart %in% reorientation_types, !is.na(angebot_id), !is.na(such_bereich_code)) %>%
  left_join(bridge, by = c("such_bereich_code" = "bereich_code", "such_thema" = "spez_label")) %>%
  filter(!is.na(kldb_1digit))

# Supply distribution for reorientation programmes at KldB-1
sup_k1_reorientation <- now_reorientation %>%
  distinct(angebot_id, kldb_1digit) %>%
  left_join(kldb1_labels, by = "kldb_1digit") %>%
  count(kldb_1digit, kldb_1digit_label, name = "n_offers")
sup_k1_reorientation

# Side-by-side comparison: continuing training vs reorientation vs shortage
compare_k1_by_programme <- sup_k1 %>%
  select(kldb_1digit, n_cont = n_offers, share_cont = share_pct) %>%
  full_join(
    sup_k1_reorientation %>%
      mutate(share_pct = round(100 * n_offers / sum(n_offers), 1)) %>%
      select(kldb_1digit, n_reor = n_offers, share_reor = share_pct),
    by = "kldb_1digit"
  ) %>%
  left_join(
    nat_shortage_by("kldb_1digit") %>%
      mutate(share_shortage = round(100 * mean_shortage / sum(mean_shortage), 1)) %>%
      select(kldb_1digit, share_shortage),
    by = "kldb_1digit"
  ) %>%
  mutate(across(c(n_cont, n_reor, share_cont, share_reor, share_shortage), ~ replace_na(.x, 0)),
         share_diff_pp = round(share_reor - share_cont, 1),
         gap_cont_pp   = round(share_cont - share_shortage, 1),
         gap_reor_pp   = round(share_reor - share_shortage, 1)) %>%
  arrange(kldb_1digit)
compare_k1_by_programme

# 9. Cross-tabs
# Helper to group durations into Short / Medium / Long / Unknown
classify_duration <- function(dauer_bez) {
  d <- str_trim(replace_na(as.character(dauer_bez), ""))
  case_when(
    d %in% c("", "Keine Angabe", "Missing/Unknown") ~ "Unknown",
    d == "bis 3 Tage" ~ "Short",
    str_detect(d, "1 Woche|3 Tage bis 1 Woche") ~ "Short",
    str_detect(d, "1 Monat bis 3 Monate|3 Monate bis 6 Monate") ~ "Medium",
    str_detect(d, "6 Monate|Jahr|Semester") ~ "Long",
    TRUE ~ "Unknown"
  )
}

# Cross-tab: duration group by KldB-1 occupation
xtab_duration_k1 <- now_mapped %>%
  filter(!is.na(kldb_1digit)) %>%
  distinct(angebot_id, kldb_1digit, dauer_bez) %>%
  left_join(kldb1_labels, by = "kldb_1digit") %>%
  mutate(duration_group = classify_duration(dauer_bez)) %>%
  count(kldb_1digit, kldb_1digit_label, duration_group) %>%
  pivot_wider(names_from = duration_group, values_from = n, values_fill = 0)
xtab_duration_k1

# Same but at KldB-2 level
xtab_duration_k2 <- now_mapped %>%
  filter(!is.na(kldb_2digit)) %>%
  distinct(angebot_id, kldb_2digit, dauer_bez) %>%
  mutate(duration_group = classify_duration(dauer_bez)) %>%
  count(kldb_2digit, duration_group) %>%
  pivot_wider(names_from = duration_group, values_from = n, values_fill = 0) %>%
  left_join(kldb2_labels, by = "kldb_2digit") %>%
  relocate(kldb_2digit_label, .after = kldb_2digit)
xtab_duration_k2

# Cross-tab: cost bucket by state (per 100k labour force)
xtab_cost_state <- now %>%
  filter(bundesland %in% valid_states) %>%
  distinct(angebot_id, bundesland, kosten_bucket) %>%
  count(bundesland, kosten_bucket) %>%
  left_join(popul_size, by = "bundesland") %>%
  mutate(per_100k = round(n / erwerbspersonen * 1e5, 1)) %>%
  select(bundesland, kosten_bucket, per_100k) %>%
  pivot_wider(names_from = kosten_bucket, values_from = per_100k, values_fill = 0)
xtab_cost_state

# Cross-tab: cost bucket by duration group
xtab_cost_duration <- now %>%
  distinct(angebot_id, kosten_bucket, dauer_bez) %>%
  mutate(duration_group = classify_duration(dauer_bez)) %>%
  count(kosten_bucket, duration_group) %>%
  pivot_wider(names_from = duration_group, values_from = n, values_fill = 0)
xtab_cost_duration

# 10. Correlations
# Helper that joins supply counts to national shortage scores and returns both correlations
corr_for_level <- function(sup_df, code_col, level_label, niveaus = selected_niveaus) {
  d <- inner_join(sup_df, nat_shortage_by(code_col, niveaus), by = code_col)
  tibble(
    level    = level_label,
    n_groups = nrow(d),
    pearson  = round(cor(d$n_offers, d$mean_shortage, method = "pearson",  use = "complete.obs"), 3),
    spearman = round(cor(d$n_offers, d$mean_shortage, method = "spearman", use = "complete.obs"), 3)
  )
}

# Overall correlations across all three qualification tiers combined
corr_national <- bind_rows(
  corr_for_level(sup_k1, "kldb_1digit", "KldB-1"),
  corr_for_level(sup_k2, "kldb_2digit", "KldB-2"),
  corr_for_level(sup_k3, "kldb_3digit", "KldB-3")
)
corr_national

# Same thing but broken out by each individual qualification tier
corr_by_qualification <- map_dfr(selected_niveaus, function(niveau) {
  bind_rows(
    corr_for_level(sup_k1, "kldb_1digit", "KldB-1", niveau),
    corr_for_level(sup_k2, "kldb_2digit", "KldB-2", niveau),
    corr_for_level(sup_k3, "kldb_3digit", "KldB-3", niveau)
  ) %>% mutate(qualification = niveau, .before = 1)
})
corr_by_qualification

# 11. State x occupation cells, mismatch, regressions
# Build state x occupation cells with supply and shortage side by side
cells_k2 <- shortage_state %>%
  group_by(bundesland, kldb_2digit) %>%
  summarise(mean_shortage = mean(gesamtbewertung, na.rm = TRUE), .groups = "drop") %>%
  left_join(sup_st_k2, by = c("bundesland", "kldb_2digit")) %>%
  replace_na(list(n_offers = 0L)) %>%
  left_join(popul_size, by = "bundesland") %>%
  mutate(supply_per_100k = n_offers / erwerbspersonen * 1e5)

cells_k3 <- shortage_state %>%
  group_by(bundesland, kldb_3digit) %>%
  summarise(mean_shortage = mean(gesamtbewertung, na.rm = TRUE), .groups = "drop") %>%
  left_join(sup_st_k3, by = c("bundesland", "kldb_3digit")) %>%
  replace_na(list(n_offers = 0L)) %>%
  left_join(popul_size, by = "bundesland") %>%
  mutate(supply_per_100k = n_offers / erwerbspersonen * 1e5)

# Helper that adds share columns and classifies mismatch by the sign of the gap
# (thesis primary classification: any negative gap = Undersupplied, positive = Oversupplied)
add_mismatch <- function(df) {
  df %>%
    mutate(
      share_offers   = round(100 * n_offers / sum(n_offers), 1),
      share_shortage = round(100 * mean_shortage / sum(mean_shortage), 1),
      gap_pp         = round(share_offers - share_shortage, 1),
      mismatch       = case_when(
        gap_pp < 0 ~ "Undersupplied",
        gap_pp > 0 ~ "Oversupplied",
        TRUE       ~ "Balanced"
      )
    ) %>%
    ungroup()
}

# National-level mismatch tables at each KldB digit level
# Note: some occupations have shortage scores but zero supply, so we replace NA offers with 0
mismatch_nat_k1 <- nat_shortage_by("kldb_1digit") %>% left_join(sup_k1, by = "kldb_1digit") %>%
  replace_na(list(n_offers = 0L)) %>% add_mismatch()
mismatch_nat_k1

mismatch_nat_k2 <- nat_shortage_by("kldb_2digit") %>% left_join(sup_k2, by = "kldb_2digit") %>%
  replace_na(list(n_offers = 0L)) %>% add_mismatch()
mismatch_nat_k2

mismatch_nat_k3 <- nat_shortage_by("kldb_3digit") %>% left_join(sup_k3, by = "kldb_3digit") %>%
  replace_na(list(n_offers = 0L)) %>% add_mismatch()
mismatch_nat_k3

# State-level mismatch at KldB-2
mismatch_state_k2 <- cells_k2 %>%
  select(bundesland, kldb_2digit, mean_shortage, n_offers) %>%
  group_by(bundesland) %>%
  add_mismatch() %>%
  left_join(kldb2_labels, by = "kldb_2digit")
mismatch_state_k2

# Hotspots: places with zero supply but high shortage
zero_supply_hotspots <- cells_k2 %>%
  left_join(kldb2_labels, by = "kldb_2digit") %>%
  filter(n_offers == 0, mean_shortage >= 2) %>%
  arrange(desc(mean_shortage), bundesland, kldb_2digit)
zero_supply_hotspots

# Sensitivity check: how many cells are mismatched at different threshold cutoffs?
classify_threshold <- function(thr) {
  mismatch_state_k2 %>%
    ungroup() %>%
    mutate(class = case_when(
      gap_pp < -thr ~ "Undersupplied",
      gap_pp >  thr ~ "Oversupplied",
      TRUE          ~ "Balanced"
    )) %>%
    count(class, name = "n_cells") %>%
    mutate(threshold_pp = paste0("+/-", thr), share_cells = round(100 * n_cells / sum(n_cells), 1)) %>%
    select(threshold_pp, class, n_cells, share_cells)
}

mismatch_threshold_sensitivity <- bind_rows(classify_threshold(1), classify_threshold(2), classify_threshold(5))
mismatch_threshold_sensitivity

# Regressions 
# Main models: does shortage predict supply, controlling for state fixed effects?
m1_k2 <- lm(log1p(n_offers) ~ mean_shortage + factor(bundesland), data = cells_k2)
m1_k3 <- lm(log1p(n_offers) ~ mean_shortage + factor(bundesland), data = cells_k3)

# Robustness check: drop IT (43) and business administration (71) because they dominate counts
cells_k2_no_top2 <- cells_k2 %>% filter(!kldb_2digit %in% c("43", "71"))
cells_k3_no_top2 <- cells_k3 %>% filter(!str_starts(kldb_3digit, "43"), !str_starts(kldb_3digit, "71"))

t1_k2 <- lm(log1p(n_offers) ~ mean_shortage + factor(bundesland), data = cells_k2_no_top2)
t1_k3 <- lm(log1p(n_offers) ~ mean_shortage + factor(bundesland), data = cells_k3_no_top2)

# Print all four models so we can read off coefficients and R-squared
models <- list(m1_k2 = m1_k2, t1_k2 = t1_k2, m1_k3 = m1_k3, t1_k3 = t1_k3)
for (name in names(models)) {
  model <- models[[name]]
  cat("\n---", name, "---\n")
  print(tidy(model))
  cat("R2 =", round(summary(model)$r.squared, 3),
      " Adj. R2 =", round(summary(model)$adj.r.squared, 3), "\n")
}

# 12. Figures
# Figure 1: choropleth map of training supply by county
sup_kreise <- now %>%
  inner_join(geo_kreis, by = "plz", relationship = "many-to-many") %>%
  distinct(angebot_id, AGS) %>%
  count(AGS, name = "supply")

kreise        <- st_read(file.path(base, "DE_VG2500.gpkg"), layer = "VG2500_KRS", quiet = TRUE)
bundeslaender <- st_read(file.path(base, "DE_VG2500.gpkg"), layer = "VG2500_LAN", quiet = TRUE)

p_map_supply <- kreise %>%
  mutate(AGS = str_pad(as.character(AGS), 5, pad = "0")) %>%
  left_join(sup_kreise, by = "AGS") %>%
  mutate(supply_band = cut(
    supply,
    breaks = c(0, 50, 150, 500, 1000, 2000, Inf),
    labels = c("1-50", "51-150", "151-500", "501-1,000", "1,001-2,000", "> 2,000"),
    include.lowest = TRUE
  )) %>%
  ggplot() +
  geom_sf(aes(fill = supply_band), color = "white", linewidth = 0.08) +
  geom_sf(data = bundeslaender, fill = NA, color = "grey30", linewidth = 0.22) +
  scale_fill_viridis_d(option = "mako", direction = -1, na.value = "white", name = "Offers") +
  labs(title = "Training supply by county") +
  theme_void() +
  theme(plot.title = element_text(family = "serif", size = 11, hjust = 0.5))

ggsave(file.path(plot_dir, "map_supply_landkreise.png"), p_map_supply, width = 8, height = 9, dpi = 300)

# Figure 2: national mismatch by KldB-2 (diverging bars)
p_mismatch_bars <- mismatch_nat_k2 %>%
  filter(kldb_2digit != "28") %>%
  mutate(
    occupation = str_c(kldb_2digit, " - ", coalesce(kldb_2digit_label, "")),
    occupation = fct_reorder(occupation, gap_pp),
    bar_fill   = if_else(gap_pp < 0, "#4C72B0", "#7F7F7F")
  ) %>%
  ggplot(aes(x = occupation, y = gap_pp, fill = bar_fill)) +
  geom_col(width = 0.78, color = "gray30", linewidth = 0.15) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.35) +
  coord_flip() +
  scale_fill_identity() +
  labs(title = "National supply-shortage gap by KldB-2 occupation",
       x = NULL, y = "Gap (percentage points)") +
  theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25),
    plot.title       = element_text(size = 11, face = "plain"),
    axis.text.y      = element_text(size = 7)
  )

ggsave(file.path(plot_dir, "mismatch_nat_k2_diverging.png"), p_mismatch_bars, width = 8, height = 9, dpi = 300)

# Figure 3: correlations by KldB level and qualification tier
corr_plot_df <- corr_by_qualification %>%
  pivot_longer(c(pearson, spearman), names_to = "metric", values_to = "correlation") %>%
  mutate(
    level         = factor(level, levels = c("KldB-1", "KldB-2", "KldB-3")),
    metric        = str_to_title(metric),
    qualification = recode(qualification,
                           `Fachkräfte` = "Skilled workers",
                           Spezialisten = "Specialists",
                           Experten     = "Experts")
  )

p_corr <- ggplot(corr_plot_df, aes(x = level, y = correlation, group = qualification)) +
  geom_hline(yintercept = 0, color = "grey75", linewidth = 0.3) +
  geom_line(aes(linetype = qualification, color = qualification), linewidth = 0.7) +
  geom_point(aes(shape = qualification, color = qualification), fill = "white", size = 2.3, stroke = 0.7) +
  scale_color_manual(values = c("Skilled workers" = "#4C72B0",
                                "Specialists"     = "#7F7F7F",
                                "Experts"         = "#333333")) +
  facet_wrap(~metric, nrow = 1) +
  scale_shape_manual(values = c(21, 22, 23)) +
  labs(
    title = "Correlation decay with finer occupational disaggregation",
    x = "KldB aggregation level", y = "Correlation",
    linetype = "Qualification", shape = "Qualification"
  ) +
  theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25),
    plot.title       = element_text(size = 11, face = "plain")
  )

ggsave(file.path(plot_dir, "corr_by_level_qualification.png"), p_corr, width = 9, height = 4.5, dpi = 300)

# Figure 4: supply share vs shortage share (KldB-2)
scatter_k2_outliers <- mismatch_nat_k2 %>% slice_max(share_offers, n = 6)

p_scatter_k2 <- mismatch_nat_k2 %>%
  ggplot(aes(x = share_shortage, y = share_offers)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "#7F7F7F", linewidth = 0.6) +
  geom_point(shape = 16, color = "#4C72B0", size = 1.8, alpha = 0.75) +
  geom_text(data = scatter_k2_outliers, aes(label = kldb_2digit),
            size = 2.5, nudge_y = 0.3, color = "black", check_overlap = TRUE) +
  labs(title = "Supply share vs. shortage share (KldB-2)",
       x = "Shortage share (%)", y = "Supply share (%)") +
  theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25),
    plot.title       = element_text(size = 11, face = "plain")
  )

ggsave(file.path(plot_dir, "scatter_supply_vs_shortage_share_k2.png"), p_scatter_k2, width = 7, height = 6, dpi = 300)

# Figure 5: supply share vs shortage share (KldB-3)
scatter_k3_outliers <- mismatch_nat_k3 %>% slice_max(share_offers, n = 6)

p_scatter_k3 <- mismatch_nat_k3 %>%
  ggplot(aes(x = share_shortage, y = share_offers)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "#7F7F7F", linewidth = 0.6) +
  geom_point(shape = 16, color = "#4C72B0", size = 1.8, alpha = 0.75) +
  geom_text(data = scatter_k3_outliers, aes(label = kldb_3digit),
            size = 2.5, nudge_y = 0.3, color = "black", check_overlap = TRUE) +
  labs(title = "Supply share vs. shortage share (KldB-3)",
       x = "Shortage share (%)", y = "Supply share (%)") +
  theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25),
    plot.title       = element_text(size = 11, face = "plain")
  )

ggsave(file.path(plot_dir, "scatter_supply_vs_shortage_share_k3.png"), p_scatter_k3, width = 7, height = 6, dpi = 300)

# Figure 6: state x occupation mismatch heatmap
p_heatmap <- mismatch_state_k2 %>%
  ungroup() %>%
  mutate(
    occupation = if_else(is.na(kldb_2digit_label), kldb_2digit,
                         str_c(kldb_2digit, " ", kldb_2digit_label)),
    bundesland = factor(bundesland, levels = rev(valid_states)),
    occupation = fct_reorder(occupation, as.numeric(kldb_2digit))
  ) %>%
  ggplot(aes(x = occupation, y = bundesland, fill = gap_pp)) +
  geom_tile(color = "white", linewidth = 0.08) +
  scale_fill_gradient2(low = "#C44E52", mid = "#f5f5f5", high = "#4C72B0",
                       midpoint = 0, name = "Gap (pp)") +
  labs(
    title    = "Mismatch heatmap: state x KldB-2 occupation",
    subtitle = "Cells show supply share minus shortage share (percentage points)",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid   = element_blank(),
    axis.text.x  = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 6),
    plot.title   = element_text(size = 11, face = "plain")
  )

ggsave(file.path(plot_dir, "mismatch_state_k2_heatmap.png"), p_heatmap, width = 11, height = 7, dpi = 300)


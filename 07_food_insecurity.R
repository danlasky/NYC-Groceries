# Compare a direct measure of food insecurity with the economic hardship index and with distance to a supermarket.
#
# Input: Data/CityHealthDash-tracts.csv
#   City Health Dashboard > CDC PLACES, 2023 1-year modeled estimate, 2020 tracts
#
# Run after 03_hardship_index.R (economic hardship index)
# Outputs:
#   need_food_insecurity_tracts.gpkg - for QGIS
#   food_insecurity_by_need.csv      - by hardship level (low / medium / high)
#   food_insecurity_by_access.csv    - by USDA low-access metric (partial, near, or far from a supermarket)
#   food_insecurity_by_borough.csv   - citywide and by borough
#   nta_profile.csv                  - neighborhood population, income, SNAP, poverty, rent burden, food insecurity
#   food_insecurity_tests.csv        - correlation and significance tests

library(tidyverse)
library(sf)

# Import CDC PLACES data via City Health Dashboard csv export.
fi <- read_csv("Data/CityHealthDash-tracts.csv",
               col_types = cols(geo_fips = "c", .default = col_guess())) %>%
  filter(metric_name == "Food Insecurity") %>%
  transmute(GEOID = str_pad(geo_fips, 11, pad = "0"),
            food_insecure_pct = est,          # NA = unavailable/censored
            fi_lci = lci, fi_uci = uci)

stopifnot(!any(duplicated(fi$GEOID)))

need <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE) %>%
  select(-any_of(c("food_insecure_pct", "p_food_insec"))) %>%
  left_join(fi, by = "GEOID")

st_write(need, "output/gis/need_food_insecurity_tracts.gpkg", delete_dsn = TRUE, quiet = TRUE)

ranked <- need %>%
  st_drop_geometry() %>%
  filter(eligible == 1, !is.na(food_insecure_pct))

# 1. Correlation and significance tests (my coworker added these)
spearman_test <- function(df, x, label) {
  r <- cor.test(df[[x]], df$food_insecure_pct, method = "spearman", exact = FALSE)
  tibble(test = label, n_tracts = nrow(df),
         rho = round(unname(r$estimate), 3), p_value = signif(r$p.value, 3))
}

tests <- bind_rows(
  spearman_test(ranked, "need_score", "Hardship score vs food insecurity"),
  spearman_test(ranked, "lram_share_half", "Share > 1/2 mi from supermarket vs food insecurity"),
  # robustness: only tracts where at least some residents live > 1/2 mile away
  spearman_test(filter(ranked, lram_share_half > 0), "lram_share_half",
                "Same, tracts with any residents > 1/2 mi")
)

set.seed(2026)
boot_rho <- replicate(2000, {
  i <- sample(nrow(ranked), replace = TRUE)
  cor(ranked$lram_share_half[i], ranked$food_insecure_pct[i], method = "spearman")
})
ci <- round(quantile(boot_rho, c(0.025, 0.975)), 3)
tests <- tests %>%
  mutate(ci_low  = if_else(test == "Share > 1/2 mi from supermarket vs food insecurity", ci[[1]], NA_real_),
         ci_high = if_else(test == "Share > 1/2 mi from supermarket vs food insecurity", ci[[2]], NA_real_))

# Do the three distance groups differ?
kw <- kruskal.test(food_insecure_pct ~ access_class, data = ranked)
tests <- bind_rows(tests, tibble(test = "Food insecurity differs across distance groups (Kruskal-Wallis)",
                                 n_tracts = nrow(ranked), p_value = signif(kw$p.value, 3)))

# Does distance matter once hardship is held constant? (Spearman partial correlation:
# rank each variable, remove what the control's rank explains, then correlate what's left)
partial_rho <- function(df, x, control) {
  rx  <- resid(lm(rank(df[[x]]) ~ rank(df[[control]])))
  rfi <- resid(lm(rank(df$food_insecure_pct) ~ rank(df[[control]])))
  cor(rx, rfi)
}
partial_test <- function(df, x, control, label) {
  rho <- partial_rho(df, x, control)
  # bootstrap CI; too narrow, since neighboring tracts are similar
  set.seed(2026)
  b <- replicate(2000, partial_rho(df[sample(nrow(df), replace = TRUE), ], x, control))
  tibble(test = label, n_tracts = nrow(df), rho = round(rho, 3),
         ci_low = round(quantile(b, 0.025)[[1]], 3), ci_high = round(quantile(b, 0.975)[[1]], 3))
}

tests <- bind_rows(
  tests,
  partial_test(ranked, "lram_share_half", "need_score",
               "Share > 1/2 mi vs food insecurity, holding hardship constant"),
  partial_test(ranked, "need_score", "lram_share_half",
               "Hardship score vs food insecurity, holding distance constant"),
  # within each hardship third
  ranked %>%
    group_by(need_class) %>%
    group_modify(~ spearman_test(.x, "lram_share_half", "")) %>%
    ungroup() %>%
    mutate(test = paste0("Share > 1/2 mi vs food insecurity, ", need_class, " tracts only")) %>%
    select(-need_class)
)

tests <- tests %>%
  mutate(p_display = if_else(p_value < 0.001, "< 0.001", as.character(round(p_value, 3))))

write_csv(tests, "output/tables/food_insecurity_tests.csv")

# 2. Food insecurity by economic hardship level (population-weighted average across tracts)
by_need <- ranked %>%
  group_by(need_class) %>%
  summarise(tracts = n(),
            residents = sum(popE),
            food_insecure_pct = round(weighted.mean(food_insecure_pct, popE), 1),
            .groups = "drop") %>%
  mutate(hardship = factor(recode(need_class, "Low need" = "Low hardship",
                                  "Medium need" = "Medium hardship", "High need" = "High hardship"),
                           levels = c("Low hardship", "Medium hardship", "High hardship")),
         .before = 1) %>%
  select(-need_class) %>%
  arrange(hardship)
write_csv(by_need, "output/tables/food_insecurity_by_need.csv")

# 3. Food insecurity by distance to a supermarket
by_access <- ranked %>%
  group_by(access_class) %>%
  summarise(tracts = n(),
            residents = sum(popE),
            food_insecure_pct = round(weighted.mean(food_insecure_pct, popE), 1),
            .groups = "drop")
write_csv(by_access, "output/tables/food_insecurity_by_access.csv")

# 4. Food insecurity citywide and by borough (population-weighted, all tracts with an estimate)
fi_all <- need %>%
  st_drop_geometry() %>%
  filter(!is.na(food_insecure_pct), popE > 0)

summarise_fi <- function(df) {
  summarise(df, tracts = n(), residents = sum(popE),
            food_insecure_pct = round(weighted.mean(food_insecure_pct, popE), 1),
            .groups = "drop")
}

by_borough <- bind_rows(
  fi_all %>% group_by(area = BoroName) %>% summarise_fi(),
  fi_all %>% summarise_fi() %>% mutate(area = "New York City")
)
write_csv(by_borough, "output/tables/food_insecurity_by_borough.csv")

# 5. Neighborhood (NTA) profile: population, income, SNAP, poverty, rent burden, food insecurity
acs_counts <- read_csv("Data/acs_tracts_nyc.csv",
                       col_types = cols(GEOID = col_character(), .default = col_guess()))

inc_breaks <- c(0, 10, 15, 20, 25, 30, 35, 40, 45, 50, 60, 75, 100, 125, 150, 200, Inf) * 1000

# Median from grouped data
median_from_brackets <- function(counts) {
  if (sum(counts) == 0) return(NA_real_)
  half <- sum(counts) / 2
  cum  <- cumsum(counts)
  i    <- which(cum >= half)[1]
  if (is.infinite(inc_breaks[i + 1])) return(inc_breaks[i])   # top bracket ($200k+) has no upper bound
  below <- if (i > 1) cum[i - 1] else 0
  inc_breaks[i] + (half - below) / counts[i] * (inc_breaks[i + 1] - inc_breaks[i])
}

bracket_cols <- sprintf("inc_b%02dE", 1:16)

nta_profile <- need %>%
  st_drop_geometry() %>%
  select(GEOID, BoroName, NTAName, food_insecure_pct) %>%
  inner_join(acs_counts, by = "GEOID") %>%
  filter(popE > 0) %>%
  group_by(BoroName, NTAName) %>%
  summarise(
    tracts                 = n(),
    population             = sum(popE),
    median_hh_income_est   = round(median_from_brackets(colSums(pick(all_of(bracket_cols)))), -2),
    pct_snap               = round(100 * sum(snap_yesE) / sum(snap_totE), 1),
    pct_poverty            = round(100 * sum(pov_u050E + pov_050_099E) / sum(pov_totE), 1),
    pct_rent_burdened      = round(100 * sum(rent_30_35E + rent_35_40E + rent_40_50E + rent_50plusE) /
                                     sum(rent_totE - rent_notcompE), 1),
    food_insecure_pct      = round(weighted.mean(food_insecure_pct, popE, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("pct_") | starts_with("food_"), ~ if_else(is.finite(.x), .x, NA_real_)),
         # $200,000 is the top income bracket, so an estimate of 200000 means "$200k or more"
         income_top_coded = median_hh_income_est >= 200000,
         # Parks, airports, Rikers and Randall's Island: too few households, or institutional populations
         exclude_flag     = population < 1000 |
                            str_detect(NTAName, "Rikers|Randall")) %>%
  arrange(BoroName, desc(food_insecure_pct))

write_csv(nta_profile, "output/tables/nta_profile.csv")

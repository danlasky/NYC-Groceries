# Charts for the blog post, made from the tables and layers saved by scripts 02-08
#
# For replication: run after 01-08. Style settings are in 00_style.R.
#
# Outputs (output/figures/, 1,400 px wide):
# - fig_need_vs_distance.png: Most residents of high-hardship areas already live near a supermarket
# - fig_sites_reach.png: Residents of high-hardship areas within a 10-minute walk of each site, by borough
# - fig_lram_vs_sram.png: Residents more than 1/2 mile from a store under the two USDA measures, by borough
# - fig_food_insecurity_by_distance.png: Food insecurity is highest where supermarkets are closest
# - fig_grocery_share_of_income.png: High-hardship households spend less on groceries, but a bigger share of income
# - fig_site_competition.png: Local supermarket spending minus existing stores' estimated sales around each site
# - fig_subsidy_scenarios.png: Yearly cost of the 30% discount by store size, under low/middle/high assumptions
# - fig_site_subsidy.png: Projected yearly discount cost at each site shown in fig_site_competition
#   (figures 7-8 plot subsidy_scenarios.csv and site_subsidy.csv from 08_competition.R, step 3)
# - fig_hardship_by_borough.png: Share of residents in each hardship group, by borough
# - fig_cost_per_resident.png: Yearly discount cost per high-hardship resident within a 10-minute walk, by site

library(sf)
source("00_style.R")

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

hardship_levels <- c("Low hardship", "Medium hardship", "High hardship")
recode_hardship <- function(x) {
  factor(recode(x, "Low need" = "Low hardship", "Medium need" = "Medium hardship",
                "High need" = "High hardship"), levels = hardship_levels)
}

# Figure 1: Economic hardship vs. distance to a supermarket
# Share of residents in each hardship group living in tracts near, partly near, or far from a supermarket
tracts <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE) %>%
  st_drop_geometry() %>%
  filter(eligible == 1)

access_levels <- c("Near (<10% beyond 1/2 mi)", "Partial (10-33%)", "Far (33%+)")
access_labels <- c("Near a supermarket", "Partly near", "Far from a supermarket")

need_dist <- tracts %>%
  group_by(need_class, access_class) %>%
  summarise(pop = sum(popE), .groups = "drop") %>%
  group_by(need_class) %>%
  mutate(share = pop / sum(pop)) %>%
  ungroup() %>%
  mutate(need_class   = recode_hardship(need_class),
         access_class = factor(access_class, levels = rev(access_levels), labels = rev(access_labels)))

write_csv(need_dist, "output/tables/fig_need_vs_distance_data.csv")

high_near <- need_dist %>%
  filter(need_class == "High hardship", access_class == "Near a supermarket") %>%
  pull(share)

fig1 <- ggplot(need_dist, aes(x = share, y = need_class, fill = access_class)) +
  geom_col(width = 0.62, colour = "white", linewidth = 0.8) +
  geom_text(aes(label = if_else(share >= 0.08, percent(share, accuracy = 1), "")),
            position = position_stack(vjust = 0.5),
            colour = "white", fontface = "bold", size = 4.2) +
  scale_fill_manual(values = c("Near a supermarket"     = col_hardship,
                               "Partly near"            = gray_lt,
                               "Far from a supermarket" = col_far),
                    breaks = access_labels) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.01))) +
  labs(
    title    = sprintf("%s of residents in high-hardship areas\nalready live near a supermarket",
                       percent(high_near, accuracy = 1)),
    subtitle = wrap_sub("Share of residents by their census tract's economic hardship and distance to the nearest supermarket"),
    caption  = wrap_cap(paste("Near: under 10% of a tract's residents live more than 1/2 mile (about a 10-minute walk) from a supermarket.",
                              "Far: 33% or more (USDA's low-access threshold). Economic hardship: average NYC percentile rank on SNAP",
                              "receipt, poverty and rent burden, split into thirds of tracts."),
                        "ACS 2020-2024; USDA ERS Food Access Research Atlas (2019); IPUMS NHGIS")
  ) +
  theme_news() +
  theme(axis.text.y = element_text(face = "bold"))

save_news(fig1, "output/figures/fig_need_vs_distance.png", height = 4.6)

# Figure 2: Residents of high-hardship areas within a 10-minute walk of each site
# Candidate sites in teal; the city's two selected sites in gold for comparison
walk_file <- "output/tables/catchments_circle_vs_walk.csv"
city_file <- "output/tables/city_sites_catchments.csv"
n_per_borough <- 3                    # top candidates shown per borough
also_show     <- c("BK_3", "SI_3", "QN_4")    # other candidates to show (e.g., recommended city-owned lots)

cand <- read_csv(walk_file, show_col_types = FALSE) %>%
  group_by(BoroName) %>%
  filter(rank(-walk_high_need_pop, ties.method = "first") <= n_per_borough | cand_id %in% also_show) %>%
  ungroup() %>%
  transmute(BoroName, reach = walk_high_need_pop,
            nbhd  = str_remove(NTAName, "-.*$"),
            label = paste0(cand_id, "  ", nbhd,
                           if_else(str_detect(site_type, "^City-owned"), " (city lot)", "")),
            kind  = "Candidate site")

city <- read_csv(city_file, show_col_types = FALSE) %>%
  transmute(BoroName = borough, reach = walk_high_need_pop,
            nbhd = if_else(name == "La Marqueta", "East Harlem", "Hunts Point"),
            label = paste0(name, "  ", nbhd), kind = "City-selected site")

sites <- bind_rows(cand, city) %>%
  mutate(BoroName = factor(BoroName, levels = c("Bronx", "Manhattan", "Brooklyn", "Queens", "Staten Island"))) %>%
  group_by(BoroName) %>%
  mutate(label = fct_reorder(paste0(label, "##", row_number()), reach)) %>%
  ungroup()

top_bx <- max(sites$reach[sites$BoroName == "Bronx"])
top_si <- max(sites$reach[sites$BoroName == "Staten Island"])

fig2 <- ggplot(sites, aes(x = reach, y = label, fill = kind)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = num(reach)), hjust = -0.12, size = 3.9, colour = ink) +
  facet_grid(BoroName ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_y_discrete(labels = function(x) str_remove(x, "##.*$")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  scale_fill_manual(values = c("Candidate site" = col_hardship, "City-selected site" = col_city_site)) +
  labs(
    title    = "Density decides how many people a store can reach",
    subtitle = wrap_sub(sprintf(paste("Residents of high-hardship census tracts within a 10-minute walk.",
                                      "The top Bronx site reaches about %s; Staten Island's best, about %s."),
                                num(round(top_bx, -2)), num(round(top_si, -2)))),
    caption  = wrap_cap(paste("Candidate sites: city-owned vacant lots, and city-owned or private buildings with 10,000+ sq ft",
                              "of retail space, in each borough's five highest-hardship neighborhoods, at least 1 mile apart.",
                              "Shown: each borough's top three, the city's two sites, two city-owned lots (BK_3, SI_3) and QN_4.",
                              "City lot = city-owned vacant land. Walking areas: TravelTime (walking, 10 minutes)."),
                        "ACS 2020-2024; NYC PLUTO 26v3; TravelTime", width = 116)
  ) +
  theme_news() +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", colour = ink, hjust = 0, vjust = 1),
        strip.text = element_text(size = rel(1.05)),
        axis.text.y = element_text(size = rel(0.95), colour = ink),
        panel.spacing.y = unit(14, "pt"))

save_news(fig2, "output/figures/fig_sites_reach.png", height = 8.2, width = 7.6)

# Figure 3: LRAM vs. SRAM, residents more than 1/2 mile from a store
by_boro <- read_csv("output/tables/lram_vs_sram_by_borough.csv", show_col_types = FALSE)

bar_df <- by_boro %>%
  select(BoroName, lram_people_beyond_half_mile, sram_people_beyond_half_mile) %>%
  pivot_longer(-BoroName, names_to = "measure", values_to = "people") %>%
  mutate(
    measure = recode(measure,
                     lram_people_beyond_half_mile = "Supermarket (2019)",
                     sram_people_beyond_half_mile = "Any SNAP store (2025)"),
    measure  = factor(measure, levels = c("Any SNAP store (2025)", "Supermarket (2019)")),
    BoroName = fct_reorder(BoroName, people, .fun = max)
  )

fig3 <- ggplot(bar_df, aes(x = people, y = BoroName, fill = measure)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = num(people)), position = position_dodge(width = 0.78),
            hjust = -0.12, size = 3.4, colour = ink_2) +
  scale_fill_manual(values = c("Supermarket (2019)" = col_far, "Any SNAP store (2025)" = gray_md),
                    breaks = c("Supermarket (2019)", "Any SNAP store (2025)")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title    = "Few New Yorkers live far from a place to buy food",
    subtitle = wrap_sub("Residents more than 1/2 mile (straight line) from a supermarket or large grocery (2019), or from any SNAP-authorized store (2025)"),
    caption  = wrap_cap(paste("USDA ERS Food Access Research Atlas: Large Retailer Access Map (2019) and SNAP-authorized",
                              "Retailer Access Map (2025). 2019 figures converted to 2020 census tracts with the IPUMS NHGIS crosswalk."),
                        "USDA ERS; IPUMS NHGIS")
  ) +
  theme_news() +
  theme(axis.text.y = element_text(face = "bold"))

save_news(fig3, "output/figures/fig_lram_vs_sram.png", height = 5)

# Figure 4: Food insecurity by distance to a supermarket
fi_file <- "output/tables/food_insecurity_by_access.csv"
fi_access <- read_csv(fi_file, show_col_types = FALSE) %>%
  mutate(
    access = recode(access_class,
                    "Near (<10% beyond 1/2 mi)" = "Near a supermarket",
                    "Partial (10-33%)"          = "Partly near",
                    "Far (33%+)"                = "Far from a supermarket"),
    access    = factor(access, levels = rev(access_labels)),
    highlight = access == "Near a supermarket"
  )

near_fi <- fi_access$food_insecure_pct[fi_access$highlight]
far_fi  <- fi_access$food_insecure_pct[fi_access$access == "Far from a supermarket"]

fig4 <- ggplot(fi_access, aes(x = food_insecure_pct, y = access, fill = highlight)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = pct(food_insecure_pct, 1), colour = highlight,
                fontface = if_else(highlight, "bold", "plain")),
            hjust = -0.15, size = 4.4) +
  annotate("text", x = 0.6, y = 3.62, hjust = 0, vjust = 0, size = 3.5, colour = ink_2, lineheight = 1.2,
           label = "Most high-hardship neighborhoods are close to a supermarket,\nso being near a store hasn't protected them") +
  scale_fill_manual(values = c(`TRUE` = col_food_insecurity, `FALSE` = gray_lt), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = ink, `FALSE` = ink_2), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Food insecurity is highest\nwhere supermarkets are closest",
    subtitle = wrap_sub(sprintf("Share of adults who are food insecure: about %s in tracts near a supermarket, compared with %s in tracts far from one",
                                pct(near_fi), pct(far_fi))),
    caption  = wrap_cap(paste("Near: under 10% of a tract's residents live more than 1/2 mile from a supermarket; far: 33% or more.",
                              "Food insecurity: CDC PLACES 2023 modeled estimates, population-weighted; tracts with 500+ residents."),
                        "CDC PLACES via City Health Dashboard; USDA ERS Food Access Research Atlas (2019)", width = 114)
  ) +
  theme_news() +
  theme(axis.text.y = element_text(face = "bold"))

save_news(fig4, "output/figures/fig_food_insecurity_by_distance.png", height = 4.6)

# Figure 5: Groceries as a share of income, by economic hardship
sp_file <- "output/tables/spending_by_need_class.csv"
sp_need <- read_csv(sp_file, show_col_types = FALSE)
if (!"hardship" %in% names(sp_need)) sp_need <- rename(sp_need, hardship = need_class)
sp_need <- sp_need %>%
  mutate(
    hardship  = recode_hardship(hardship),
    highlight = hardship == "High hardship",
    label     = paste0(pct(median_food_home_pct_inc, 1), " of income (",
                       dollar(avg_food_home_per_hh, accuracy = 1), " a year)")
  )

fig5 <- ggplot(sp_need, aes(x = median_food_home_pct_inc, y = hardship, fill = highlight)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = label, colour = highlight,
                fontface = if_else(highlight, "bold", "plain")),
            hjust = -0.06, size = 4) +
  scale_fill_manual(values = c(`TRUE` = col_affordability, `FALSE` = gray_lt), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = ink, `FALSE` = ink_2), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 1.2))) +
  labs(
    title    = "High-hardship households spend less on groceries,\nbut a bigger share of their income",
    subtitle = wrap_sub("Household grocery spending as a share of median household income, and dollars spent per household a year, by the census tract's economic hardship"),
    caption  = wrap_cap(paste("Share of income is approximate: average grocery (food at home) spending per household (2026)",
                              "divided by median household income (2025 estimate), both from SimplyAnalytics; median across tracts.",
                              "Spending estimates are modeled from the BLS Consumer Expenditure Survey. Hardship groups: ACS 2020-2024."),
                        "SimplyAnalytics, Consumer Buying Power; ACS 2020-2024")
  ) +
  theme_news() +
  theme(axis.text.y = element_text(face = "bold"))

save_news(fig5, "output/figures/fig_grocery_share_of_income.png", height = 4.6)

# Figure 6: Room for a new store, by site
# Local supermarket spending minus existing supermarkets' estimated sales within a 10-minute walk (from 08_competition.R)
comp_file <- "output/tables/site_competition.csv"
shown_ids <- read_csv(walk_file, show_col_types = FALSE) %>%
  group_by(BoroName) %>%
  filter(rank(-walk_high_need_pop, ties.method = "first") <= n_per_borough | cand_id %in% also_show) %>%
  pull(cand_id) %>%
  c("BX_4", "MN_3")   # the city's sites aren't in this chart, so add a 4th candidate for the Bronx and Manhattan

comp <- read_csv(comp_file, show_col_types = FALSE) %>%
  filter(cand_id %in% shown_ids) %>%
  mutate(city = FALSE)

# The city's two sites, from 08_competition.R (step 2)
city_comp_file <- "output/tables/city_sites_competition.csv"
comp <- bind_rows(comp, read_csv(city_comp_file, show_col_types = FALSE) %>%
                    transmute(cand_id = name, BoroName = borough,
                              NTAName = if_else(name == "La Marqueta", "East Harlem", "Hunts Point"),
                              site_type = "City-selected", leakage_mid_m, city = TRUE))

comp <- comp %>%
  mutate(
    nbhd     = str_remove(NTAName, "-.*$"),
    label    = paste0(cand_id, "  ", nbhd,
                      if_else(str_detect(site_type, "^City-owned"), " (city lot)", "")),
    BoroName = factor(BoroName, levels = c("Bronx", "Manhattan", "Brooklyn", "Queens", "Staten Island")),
    room     = case_when(city ~ "City's site", leakage_mid_m > 0 ~ "Room for a store",
                         TRUE ~ "Well supplied"),
    value    = paste0(if_else(leakage_mid_m > 0, "+", "\u2212"), "$", if_else(abs(leakage_mid_m) < 1, sprintf("%.1f", abs(leakage_mid_m)), sprintf("%.0f", abs(leakage_mid_m))), "M")
  ) %>%
  group_by(BoroName) %>%
  mutate(label = fct_reorder(paste0(label, "##", cand_id), leakage_mid_m)) %>%
  ungroup()

lim <- max(abs(comp$leakage_mid_m)) * 1.45

fig6 <- ggplot(comp, aes(x = leakage_mid_m, y = label, fill = room)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = ink_2, linewidth = 0.4) +
  geom_text(aes(label = value, hjust = if_else(leakage_mid_m > 0, -0.15, 1.15)), size = 3.6, colour = ink) +
  facet_grid(BoroName ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_y_discrete(labels = function(x) str_remove(x, "##.*$")) +
  scale_x_continuous(limits = c(-lim, lim)) +
  coord_cartesian(clip = "off") +
  scale_fill_manual(values = c("Room for a store" = col_affordability, "Well supplied" = gray_md,
                               "City's site" = col_city_site),
                    breaks = c("Room for a store", "Well supplied", "City's site")) +
  labs(
    title    = "Some high-hardship areas have room for\nanother store; others are already crowded",
    subtitle = wrap_sub("Residents' yearly supermarket spending minus existing supermarkets' estimated sales, within a 10-minute walk of each site"),
    caption  = wrap_cap(paste("Existing sales estimated at $740 a year per square foot of store space (Food Industry Association averages);",
                              "a 15,000-sq-ft public store would sell about $11.1M a year. Spending: modeled estimates. Rough guide, not a forecast.",
                              "Four candidate sites per borough, plus the city's two selected sites (gold)."),
                        "SimplyAnalytics, Consumer Buying Power 2026; NYS Dept. of Agriculture & Markets, Retail Food Stores; TravelTime",
                        width = 116)
  ) +
  theme_news() +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", colour = ink, hjust = 0, vjust = 1, size = rel(1.05)),
        axis.text.y = element_text(size = rel(0.95), colour = ink),
        panel.spacing.y = unit(14, "pt"))

save_news(fig6, "output/figures/fig_site_competition.png", height = 9.1, width = 7.6)

# Figures 7-8: Yearly cost of the 30% discount (calculated in 08_competition.R, step 3)
range_chart <- function(df, title, subtitle, caption, file, height, facet = FALSE,
                        fmt = function(l, h) paste0("$", sprintf("%.1f", l), "M to $", sprintf("%.1f", h), "M")) {
  p <- ggplot(df, aes(y = label)) +
    geom_segment(aes(x = low, xend = high, yend = label, colour = city), linewidth = 3.2, lineend = "round", alpha = 0.45) +
    geom_point(aes(x = mid, colour = city), size = 3.4) +
    geom_text(aes(x = high, label = fmt(low, high)),
              hjust = -0.15, size = 3.5, colour = ink_2) +
    scale_colour_manual(values = c(`FALSE` = col_affordability, `TRUE` = col_city_site), guide = "none") +
    scale_y_discrete(labels = function(x) str_remove(x, "##.*$")) +
    scale_x_continuous(limits = c(0, max(df$high) * 1.6), expand = expansion(mult = c(0, 0))) +
    coord_cartesian(clip = "off") +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme_news() +
    theme(axis.text.y = element_text(size = rel(0.95), colour = ink))
  if (facet) {
    p <- p + facet_grid(BoroName ~ ., scales = "free_y", space = "free_y", switch = "y") +
      theme(strip.placement = "outside",
            strip.text.y.left = element_text(angle = 0, face = "bold", colour = ink, hjust = 0, vjust = 1, size = rel(1.05)),
            panel.spacing.y = unit(14, "pt"))
  }
  save_news(p, file, height = height, width = 7.6)
}

scen_file <- "output/tables/subsidy_scenarios.csv"
subs_file <- "output/tables/site_subsidy.csv"

# Figure 7: by store size, and for all five stores
scen8 <- read_csv(scen_file, show_col_types = FALSE) %>%
  mutate(city = FALSE, label = factor(label, levels = rev(label)))

range_chart(scen8,
  title    = "Keeping essentials 30% cheaper could cost\nthe City $5 million to $14 million a year",
  subtitle = wrap_sub("Estimated yearly cost of the discount per store, by store size, and for all five stores. Dot: middle estimate; bar: low to high."),
  caption  = wrap_cap(paste("Cost = store sales x essentials' share of sales x 30%. Low/middle/high: $500/$740/$1,020 in sales per sq ft a year,",
                            "and essentials at 50%/58%/67% of sales. Five stores: La Marqueta (9,000 sq ft), the Peninsula (15,000) and three",
                            "15,000-sq-ft stores. Operating support only; excludes construction and buildout."),
                      "Food Industry Association; SimplyAnalytics, Consumer Buying Power 2026", width = 116),
  file = "output/figures/fig_subsidy_scenarios.png", height = 4.8)

# Figure 8: by site (same sites as fig_site_competition)
sites9 <- comp %>%
  select(cand_id, BoroName, label, city) %>%
  inner_join(read_csv(subs_file, show_col_types = FALSE) %>%
               select(cand_id = site, low = cost_low_m, mid = cost_mid_m, high = cost_high_m),
             by = "cand_id") %>%
  group_by(BoroName) %>%
  mutate(label = fct_reorder(as.character(label), mid)) %>%
  ungroup()

range_chart(sites9,
  title    = "The discount would cost the most where\na store could sell the most",
  subtitle = wrap_sub("Projected yearly cost of the 30% discount at each site. Dot: middle estimate; bar: low to high. The city's sites in gold."),
  caption  = wrap_cap(paste("Store sales: the smaller of what the store could sell ($500/$740/$1,020 per sq ft a year) and its share of residents'",
                            "supermarket spending within a 10-minute walk, in proportion to its floor space among all supermarkets there.",
                            "Counts only shoppers who walk, so sales may be higher. Store size: the site's existing retail space (capped at",
                            "20,000 sq ft), 15,000 sq ft on vacant lots, and the city's announced sizes (La Marqueta 9,000; the Peninsula",
                            "15,000). Essentials: 50%/58%/67% of sales."),
                      "SimplyAnalytics; NYS Dept. of Agriculture & Markets; TravelTime", width = 116),
  file = "output/figures/fig_site_subsidy.png", height = 9.1, facet = TRUE)

# Figure 9: Residents by economic hardship, by borough (hardship_by_borough.csv from 03_hardship_index.R)
boro_hardship <- read_csv("output/tables/hardship_by_borough.csv", show_col_types = FALSE) %>%
  group_by(area) %>%
  mutate(share = residents / sum(residents),
         high_share = share[hardship == "High hardship"],
         high_residents = residents[hardship == "High hardship"]) %>%
  ungroup() %>%
  mutate(hardship = factor(hardship, levels = hardship_levels),
         area = fct_reorder(area, high_share),
         area = fct_relevel(area, "New York City"))

boro_labels <- boro_hardship %>%
  distinct(area, high_residents) %>%
  mutate(label = if_else(high_residents >= 1e6,
                         paste(formatC(high_residents / 1e6, format = "f", digits = 2), "million"),
                         num(round(high_residents, -3))))

bronx_high <- boro_hardship %>% filter(area == "Bronx", hardship == "High hardship") %>% pull(share)

fig9 <- ggplot(boro_hardship, aes(x = share, y = area, fill = hardship, group = hardship)) +
  geom_col(width = 0.62, colour = "white", linewidth = 0.8) +
  geom_text(aes(label = if_else(share >= 0.08, percent(share, accuracy = 1), ""),
                colour = hardship == "High hardship"),
            position = position_stack(vjust = 0.5), fontface = "bold", size = 4) +
  geom_text(data = boro_labels, aes(x = 1.03, y = area, label = label), inherit.aes = FALSE,
            hjust = 0, colour = ink_2, size = 3.7) +
  annotate("text", x = 1.03, y = length(levels(boro_hardship$area)) + 0.62, label = "High-hardship\nresidents",
           hjust = 0, vjust = 0, colour = muted, size = 3.1, lineheight = 0.95) +
  scale_fill_manual(values = c("High hardship" = col_hardship, "Medium hardship" = gray_md,
                               "Low hardship" = gray_lt),
                    breaks = rev(hardship_levels)) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = ink), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.22))) +
  coord_cartesian(clip = "off") +
  labs(
    title    = sprintf("%s of Bronx residents live in\nhigh-hardship areas", percent(bronx_high, accuracy = 1)),
    subtitle = wrap_sub("Share of residents by their census tract's economic hardship, and the number living in high-hardship tracts"),
    caption  = wrap_cap(paste("Economic hardship: average NYC percentile rank on SNAP receipt, poverty and rent burden, split into",
                              "thirds of tracts citywide. Tracts with fewer than 500 residents are excluded."),
                        "ACS 2020-2024")
  ) +
  theme_news() +
  theme(axis.text.y = element_text(face = "bold"))

save_news(fig9, "output/figures/fig_hardship_by_borough.png", height = 4.8)

# Figure 10: Yearly discount cost per high-hardship resident within a 10-minute walk (same sites as fig_site_subsidy)
per_res <- comp %>%
  select(cand_id, BoroName, label, city) %>%
  inner_join(read_csv(subs_file, show_col_types = FALSE) %>%
               select(cand_id = site, low = cost_low_per_resident, mid = cost_mid_per_resident, high = cost_high_per_resident),
             by = "cand_id") %>%
  group_by(BoroName) %>%
  mutate(label = fct_reorder(as.character(label), mid)) %>%
  ungroup()

range_chart(per_res,
  title    = "Per resident reached, Staten Island's\nsites would cost the most",
  subtitle = wrap_sub("Projected yearly cost of the 30% discount per resident of a high-hardship tract within a 10-minute walk. Dot: middle estimate; bar: low to high. The city's sites in gold."),
  caption  = wrap_cap(paste("Yearly discount cost (as in the site cost chart) divided by residents of high-hardship census tracts within a",
                            "10-minute walk. Counts potential shoppers, not actual ones: a low cost can mean a store would sell little. Excludes",
                            "rent, land and construction."),
                      "SimplyAnalytics; NYS Dept. of Agriculture & Markets; ACS 2020-2024; TravelTime", width = 116),
  file = "output/figures/fig_cost_per_resident.png", height = 9.1, facet = TRUE,
  fmt = function(l, h) paste0("$", round(l), " to $", round(h)))

# Figure 11: How the discount's design changes its cost (middle estimates, the City's two sites + three recommended here)
recommended <- c("La Marqueta", "The Peninsula", "BK_3", "QN_3", "SI_1")
rec <- read_csv(subs_file, show_col_types = FALSE) %>% filter(site %in% recommended)
stopifnot(nrow(rec) == length(recommended))

all_mid  <- sum(rec$cost_mid_m)
snap_mid <- sum(rec$cost_snap_mid_m)
paid_share <- c(low = 0.33, high = 0.63)   # SNAP benefits' share of SNAP households' grocery spending (Martinchek et al. 2025; USDA FoodAPS 2012)

design <- tibble(
  label = c("Everyone, as planned", "Narrow essentials list\n(40% of sales instead of 58%)",
            "SNAP households only", "Purchases paid with\nSNAP benefits only"),
  low   = c(all_mid, all_mid * 0.40 / 0.58, snap_mid, snap_mid * paid_share[["low"]]),
  high  = c(all_mid, all_mid * 0.40 / 0.58, snap_mid, snap_mid * paid_share[["high"]]),
  base  = c(TRUE, FALSE, FALSE, FALSE)
) %>%
  mutate(label = factor(label, levels = rev(label)),
         text  = if_else(low == high, sprintf("$%.1fM", low), sprintf("$%.1fM to $%.1fM", low, high)))

p_design <- ggplot(design, aes(y = label)) +
  geom_col(aes(x = high), fill = col_affordability, alpha = 0.35, width = 0.6) +
  geom_col(aes(x = low, fill = base), width = 0.6) +
  geom_text(aes(x = high, label = text), hjust = -0.12, size = 3.6, colour = ink) +
  scale_fill_manual(values = c(`TRUE` = gray_md, `FALSE` = col_affordability), guide = "none") +
  scale_x_continuous(limits = c(0, max(design$high) * 1.3), expand = expansion(mult = c(0, 0))) +
  coord_cartesian(clip = "off") +
  labs(title = "Narrowing the discount could cut\nits cost by more than half",
       subtitle = wrap_sub("Yearly cost of the 30% discount at the City's two sites and the three recommended here, depending on which shoppers and products get the discount. Middle estimates; lighter shading shows a range."),
       caption = wrap_cap(paste("Middle estimate: $740 in sales per sq ft a year, essentials at 58% of sales. SNAP households only: each site's cost x SNAP",
                                "households' share of local supermarket spending. SNAP benefits only: SNAP benefits cover about 33% to 63% of SNAP",
                                "households' grocery spending (Martinchek et al. 2025; USDA FoodAPS 2012). Operating support only."),
                          "Food Industry Association; SimplyAnalytics; USDA ERS; Urban Institute", width = 116)) +
  theme_news() +
  theme(axis.text.y = element_text(size = rel(0.95), colour = ink, lineheight = 1.1))
save_news(p_design, "output/figures/fig_discount_design.png", height = 4.2)

# Figure 12: Cost of the discount at the City's two sites and the three recommended here (site-specific, unlike Figure 7)
rec_labels <- c("La Marqueta" = "La Marqueta, East Harlem (City)", "The Peninsula" = "The Peninsula, Hunts Point (City)",
                "BK_3" = "BK_3 Brownsville (city lot)", "QN_3" = "QN_3 Far Rockaway", "SI_1" = "SI_1 Mariner's Harbor")
rec5 <- rec %>%
  transmute(label = rec_labels[site], low = cost_low_m, mid = cost_mid_m, high = cost_high_m,
            city = site %in% c("La Marqueta", "The Peninsula"))
rec5 <- bind_rows(rec5 %>% arrange(match(label, rec_labels)),
                  tibble(label = "All five stores", low = sum(rec5$low), mid = sum(rec5$mid),
                         high = sum(rec5$high), city = FALSE)) %>%
  mutate(label = factor(label, levels = rev(label)))

range_chart(rec5,
  title    = sprintf("At the sites recommended here, the discount would\ncost about $%.0f million to $%.0f million a year",
                     round(sum(rec$cost_low_m)), round(sum(rec$cost_high_m))),
  subtitle = wrap_sub("Projected yearly cost of the 30% discount at the City's two sites (gold) and the three recommended here. Dot: middle estimate; bar: low to high."),
  caption  = wrap_cap(paste("Estimates account for each site's competition and local spending: store sales are the smaller",
                            "of what the store could sell ($500/$740/$1,020 per sq ft a year) and its floor-space share of residents' supermarket",
                            "spending within a 10-minute walk. Essentials: 50%/58%/67% of sales. Operating support only; excludes construction and buildout."),
                      "Food Industry Association; SimplyAnalytics; NYS Dept. of Agriculture & Markets; TravelTime", width = 116),
  file = "output/figures/fig_subsidy_recommended.png", height = 4.6)

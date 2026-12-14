# Tables for the blog post
#
# For replication: run after 01-08
#
# Inputs (from earlier scripts):
#   catchments_circle_vs_walk.csv    (05) candidate sites, 10-minute walk counts
#   city_sites_catchments.csv        (05) La Marqueta and the Peninsula
#   hardship_profile_by_class.csv    (03) typical tract in each hardship group
#   food_insecurity_by_need.csv      (07) food insecurity by hardship group
#   acs_borough_city_summary.csv     (01) borough and citywide ACS figures
#   food_insecurity_by_borough.csv   (07) food insecurity by borough
#   candidate_sites_top.csv          (04) site address, owner, square footage
#   site_competition.csv             (08) nearest supermarket, supply and demand
#   city_sites_competition.csv       (08) the same for the city's sites
#   hardship_by_borough.csv          (03) share of residents in high-hardship tracts, by borough
#   site_subsidy.csv                 (08) projected yearly cost of the 30% discount and cost per resident
#
# Outputs:
#   table_site_comparison.png      - the city's picks next to the candidate sites
#   table_city_sites_vs_top.png    - the city's two sites next to the top candidate in their borough
#   table_hardship_profile.png     - what low, medium and high hardship look like
#   table_borough_summary.png      - borough and citywide context
#   site_table_all_sites.csv       - every site, for the post's linked table (output/tables/)

source("00_style.R")

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# Candidate sites to show next to the city's two sites
sites_to_show <- c("BX_1", "MN_1", "BK_1", "BK_3", "QN_2", "QN_1", "SI_1", "SI_3")

ordinal <- function(n) {
  suffix <- ifelse(n %% 100 %in% 11:13, "th",
                   c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  paste0(n, suffix)
}

# News-style table
news_table <- function(rows, cols, title, subtitle, caption,
                       shaded = rep(FALSE, nrow(rows)), bold = rep(FALSE, nrow(rows)),
                       sub = NULL, bar = NULL, row_height = 0.36, extra_height = 1.9,
                       width = 7, file) {
  n   <- nrow(rows)
  y   <- rev(seq_len(n))
  top <- n + 0.5

  p <- ggplot() +
    geom_rect(aes(xmin = 0, xmax = 1, ymin = y - 0.5, ymax = y + 0.5),
              data = data.frame(y = y[shaded]), fill = shade, colour = NA) +
    geom_segment(aes(x = 0, xend = 1, y = yy, yend = yy),
                 data = data.frame(yy = y[-1] + 0.5),
                 colour = rule, linewidth = 0.25) +
    annotate("segment", x = 0, xend = 1, y = top, yend = top, colour = ink_2, linewidth = 0.6)

  hdr <- cols %>% mutate(hjust = if_else(align == "right", 1, 0))
  p <- p + annotate("text", x = hdr$x, y = top + 0.18, label = hdr$header, hjust = hdr$hjust,
                    vjust = 0, size = 3.1, colour = ink_2, fontface = "bold", lineheight = 1.05,
                    family = font_family)

  if (!is.null(bar)) {
    w <- bar$max_width * bar$value / max(bar$value, na.rm = TRUE)
    p <- p +
      annotate("rect", xmin = bar$x0, xmax = bar$x0 + w, ymin = y - 0.17, ymax = y + 0.17,
               fill = bar$fill) +
      annotate("text", x = bar$x0 + w + 0.012, y = y, label = bar$label, hjust = 0,
               size = 3.5, colour = ink, family = font_family)
  }

  for (i in seq_len(nrow(cols))) {
    v <- rows[[cols$var[i]]]
    if (is.null(v)) next
    p <- p + annotate("text", x = cols$x[i], y = if (!is.null(sub) && i == 1) y + 0.12 else y,
                      label = v, hjust = if (cols$align[i] == "right") 1 else 0,
                      size = 3.5, colour = ink, family = font_family,
                      fontface = ifelse(bold | (i == 1), "bold", "plain"))
  }
  if (!is.null(sub)) {
    p <- p + annotate("text", x = cols$x[1], y = y - 0.17, label = sub, hjust = 0,
                      size = 2.8, colour = muted, family = font_family)
  }

  p <- p +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.5, n + 1.45), expand = FALSE, clip = "off") +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme_news() +
    theme(axis.text = element_blank(), axis.text.x = element_blank(), axis.text.y = element_blank())

  save_news(p, file, height = extra_height + n * row_height, width = width)
  invisible(p)
}

# Table 1: The city's picks next to the candidate sites
walk_file <- "output/tables/catchments_circle_vs_walk.csv"
city_file <- "output/tables/city_sites_catchments.csv"

boro_order <- c("Bronx", "Manhattan", "Brooklyn", "Queens", "Staten Island")

cand <- read_csv(walk_file, show_col_types = FALSE) %>%
  group_by(BoroName) %>% mutate(n_boro = n()) %>% ungroup() %>%
  filter(cand_id %in% sites_to_show) %>%
  transmute(site = cand_id, borough = BoroName,
            nbhd = paste0(BoroName, ": ", str_remove(NTAName, "-.*$"),
                          if_else(str_detect(site_type, "^City-owned"), ", city lot", "")),
            reach = walk_high_need_pop, snap = walk_pct_snap_hh,
            rank = paste(ordinal(walk_rank), "of", n_boro), city = FALSE)

city <- read_csv(city_file, show_col_types = FALSE) %>%
  transmute(site = name, borough,
            nbhd = if_else(name == "La Marqueta", "Manhattan: East Harlem, city-selected", "Bronx: Hunts Point, city-selected"),
            reach = walk_high_need_pop, snap = walk_pct_snap_hh,
            rank = paste(ordinal(rank_vs_borough_candidates), "of", n_sites_compared), city = TRUE)

t1 <- bind_rows(city, cand) %>%
  mutate(borough = factor(borough, levels = boro_order)) %>%
  arrange(borough, desc(reach)) %>%
  mutate(snap_txt = pct(snap), reach_txt = num(reach))

cols1 <- tibble(
  var    = c("site", "reach_txt_placeholder", "snap_txt", "rank"),
  header = c("Site", "People in high-hardship areas\nwithin a 10-minute walk", "Households\non SNAP", "Rank in\nits borough"),
  x      = c(0, 0.34, 0.84, 1),
  align  = c("left", "left", "right", "right")
)

news_table(
  rows = t1, cols = cols1, sub = t1$nbhd,
  shaded = t1$city,
  bar = list(value = t1$reach, x0 = 0.34, max_width = 0.3,
             fill = if_else(t1$city, col_city_site, col_hardship), label = t1$reach_txt),
  title = "How the city's picks compare with the candidate sites",
  subtitle = wrap_sub("People living in high-hardship census tracts within a 10-minute walk of each site. The city's two selected sites are shaded."),
  caption = wrap_cap(paste("Rank: where the site places among all candidate sites in its borough by people reached (5 per borough;",
                           "4 in Manhattan). City sites are ranked against their borough's candidates, so the Peninsula is 5th of 6.",
                           "Rows are grouped by borough and sorted by people reached. Walking areas: TravelTime, 10-minute walk."),
                     "ACS 2020-2024; NYC PLUTO 26v3; TravelTime"),
  row_height = 0.42, extra_height = 2.2,
  file = "output/figures/table_site_comparison.png"
)

# Table 2: The city's sites next to the top candidate in their borough
cand_all <- read_csv(walk_file, show_col_types = FALSE) %>%
  group_by(BoroName) %>% mutate(n_boro = n()) %>% ungroup()

top_cand <- cand_all %>%
  filter(BoroName %in% c("Bronx", "Manhattan"), walk_rank == 1) %>%
  transmute(site = cand_id, BoroName, nbhd = str_remove(NTAName, "-.*$"),
            all_pop = walk_pop, high_pop = walk_high_need_pop, snap = walk_pct_snap_hh,
            rank = paste(ordinal(walk_rank), "of", n_boro), city = FALSE)

city_rows <- read_csv(city_file, show_col_types = FALSE) %>%
  transmute(site = name, BoroName = borough,
            nbhd = if_else(name == "La Marqueta", "East Harlem", "Hunts Point"),
            all_pop = walk_pop, high_pop = walk_high_need_pop, snap = walk_pct_snap_hh,
            rank = paste(ordinal(rank_vs_borough_candidates), "of", n_sites_compared), city = TRUE)

t7 <- bind_rows(city_rows, top_cand) %>%
  mutate(BoroName = factor(BoroName, levels = c("Bronx", "Manhattan"))) %>%
  arrange(BoroName, desc(city)) %>%
  mutate(y = rev(seq_len(n())),
         sub = paste0(nbhd, ", ", BoroName, if_else(city, " (city-selected)", "")))

cols7 <- tibble(
  x      = c(0, 0.47, 0.64, 0.80, 1),
  header = c("Site", "All residents\nwithin a\n10-minute walk", "High-hardship\nresidents",
             "Households\non SNAP", "Rank vs. its\nborough's\ncandidates"),
  hjust  = c(0, 1, 1, 1, 1)
)
top7 <- nrow(t7) + 0.5

table7 <- ggplot(t7) +
  geom_rect(data = filter(t7, city), aes(xmin = 0, xmax = 1, ymin = y - 0.5, ymax = y + 0.5),
            fill = shade, colour = NA) +
  geom_segment(data = filter(t7, y > 1), aes(x = 0, xend = 1, y = y - 0.5, yend = y - 0.5),
               colour = rule, linewidth = 0.3) +
  annotate("segment", x = 0, xend = 1, y = top7, yend = top7, colour = ink_2, linewidth = 0.6) +
  annotate("text", x = cols7$x, y = top7 + 0.15, label = cols7$header, hjust = cols7$hjust,
           vjust = 0, size = 3.2, fontface = "bold", colour = ink_2, lineheight = 1.05) +
  geom_text(aes(x = 0, y = y + 0.16, label = site), hjust = 0, size = 3.9, fontface = "bold") +
  geom_text(aes(x = 0, y = y - 0.2, label = sub), hjust = 0, size = 3, colour = muted) +
  geom_text(aes(x = 0.47, y = y, label = num(all_pop)), hjust = 1, size = 3.9) +
  geom_text(aes(x = 0.64, y = y, label = num(high_pop)), hjust = 1, size = 3.9, fontface = "bold") +
  geom_text(aes(x = 0.80, y = y, label = pct(snap)), hjust = 1, size = 3.9) +
  geom_text(aes(x = 1, y = y, label = rank), hjust = 1, size = 3.9) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.5, top7 + 1.3), expand = FALSE, clip = "off") +
  labs(
    title    = "The city's picks reach fewer people facing\nhardship than the top site in their borough",
    subtitle = wrap_sub("Residents within a 10-minute walk of each site; the city's sites are shaded"),
    caption  = wrap_cap(paste("High-hardship residents: people living in the top third of NYC census tracts on SNAP receipt, poverty",
                              "and rent burden. Households on SNAP: share of households within the walk. Rank: by high-hardship residents",
                              "reached, among the borough's candidate sites; the city's sites are ranked against their borough's candidates."),
                        "ACS 2020-2024; NYC PLUTO 26v3; TravelTime")
  ) +
  theme_news() +
  theme(axis.text.y = element_blank())

save_news(table7, "output/figures/table_city_sites_vs_top.png", height = 4.9)

# Table 3: What low, medium and high hardship look like
prof_file <- "output/tables/hardship_profile_by_class.csv"
fi_file   <- "output/tables/food_insecurity_by_need.csv"

t2 <- read_csv(prof_file, show_col_types = FALSE)
t2 <- t2 %>% left_join(read_csv(fi_file, show_col_types = FALSE) %>%
                         select(hardship, food_insecure_pct), by = "hardship")
t2 <- t2 %>%
  mutate(hardship = factor(hardship, levels = c("High hardship", "Medium hardship", "Low hardship"))) %>%
  arrange(hardship) %>%
  transmute(group     = as.character(hardship),
            residents = paste0(formatC(residents / 1e6, format = "f", digits = 1), "M"),
            income    = dollar(round(median_hh_income, -3)),
            rent      = pct(median_pct_rent_burdened),
            poverty   = pct(median_pct_poverty),
            snap      = pct(median_pct_snap),
            fi        = pct(food_insecure_pct),
            high      = group == "High hardship")

# Same column order and headers as the borough table (Table 4)
cols2 <- tibble(
  var    = c("group", "residents", "income", "rent", "poverty", "snap", "fi"),
  header = c("", "Residents", "Median\nincome", "Rent-\nburdened", "Poverty\nrate", "Households\non SNAP", "Adults food\ninsecure"),
  x      = c(0, 0.37, 0.5, 0.62, 0.73, 0.86, 1),
  align  = c("left", rep("right", 6))
)

news_table(
  rows = t2, cols = cols2, shaded = t2$high,
  title = "What economic hardship looks like",
  subtitle = wrap_sub("A typical census tract in each third of NYC tracts, ranked by SNAP use, poverty and rent burden"),
  caption = wrap_cap(paste("Each group has 736 tracts; tracts with fewer than 500 residents are excluded. Values are the median tract",
                           "in each group, except residents (total) and adults food insecure (population-weighted share of adults).",
                           "Rent-burdened: renters paying 30%+ of income on rent."),
                     "ACS 2020-2024; CDC PLACES 2023 via City Health Dashboard"),
  row_height = 0.42, extra_height = 2.1,
  file = "output/figures/table_hardship_profile.png"
)

# Table 4: Borough and citywide context, sorted by the share of residents in high-hardship tracts
acs_file  <- "output/tables/acs_borough_city_summary.csv"
fib_file  <- "output/tables/food_insecurity_by_borough.csv"
hb_file   <- "output/tables/hardship_by_borough.csv"

t3 <- read_csv(acs_file, show_col_types = FALSE) %>%
  left_join(read_csv(fib_file, show_col_types = FALSE) %>% select(area, food_insecure_pct), by = "area") %>%
  left_join(read_csv(hb_file, show_col_types = FALSE) %>%
              filter(hardship == "High hardship") %>%
              select(area, high_pct = pct_residents), by = "area") %>%
  mutate(city = area == "New York City") %>%
  arrange(city, desc(high_pct)) %>%
  transmute(area,
            pop      = paste0(formatC(popE / 1e6, format = "f", digits = 1), "M"),
            income   = dollar(round(med_hh_incE, -3)),
            rent     = pct(pct_rent_burdened),
            poverty  = pct(pct_poverty),
            snap     = pct(pct_snap),
            fi       = pct(food_insecure_pct),
            high     = high_pct,
            high_txt = pct(high_pct),
            city)

cols3 <- tibble(
  var    = c("area", "pop", "income", "rent", "poverty", "snap", "fi", "high_placeholder"),
  header = c("", "Residents", "Median\nincome", "Rent-\nburdened", "Poverty\nrate", "Households\non SNAP",
             "Adults food\ninsecure", "High\nhardship"),
  x      = c(0, 0.255, 0.37, 0.47, 0.565, 0.685, 0.80, 0.84),
  align  = c("left", rep("right", 6), "left")
)

news_table(
  rows = t3, cols = cols3, bold = t3$city, shaded = t3$city,
  bar = list(value = t3$high, x0 = 0.84, max_width = 0.09,
             fill = if_else(t3$city, ink_2, col_hardship), label = t3$high_txt),
  title = "The Bronx stands apart on every measure",
  subtitle = wrap_sub("Income, rent burden, poverty, SNAP use, food insecurity and economic hardship by borough, sorted by the share of residents in high-hardship tracts"),
  caption = wrap_cap(paste("Median household income in 2024 dollars. Rent-burdened: renters paying 30% or more of income on rent.",
                           "Adults food insecure: CDC PLACES 2023 modeled estimates, population-weighted. High hardship: share of residents",
                           "in the third of NYC tracts with the highest hardship scores (tracts with 500+ residents)."),
                     "ACS 2020-2024 5-year estimates; CDC PLACES 2023 via City Health Dashboard"),
  row_height = 0.4, extra_height = 2.0,
  file = "output/figures/table_borough_summary.png"
)

# Table 5: Every candidate site and the city's two sites (CSV, linked from the post)
sites_file <- "output/tables/candidate_sites_top.csv"
comp_file  <- "output/tables/site_competition.csv"

candidates <- read_csv(sites_file, show_col_types = FALSE) %>%
  select(cand_id, BoroName, NTAName, address, ownername, site_type, retailarea, lotarea) %>%
  inner_join(read_csv(walk_file, show_col_types = FALSE) %>%
               group_by(BoroName) %>% mutate(n_boro = n()) %>% ungroup() %>%
               select(cand_id, walk_pop, walk_high_need_pop, walk_pct_snap_hh, walk_pct_noveh_hh,
                      walk_rank, n_boro),
             by = "cand_id") %>%
  left_join(read_csv(comp_file, show_col_types = FALSE) %>%
              select(cand_id, nearest_super_ft, nearest_super_name, supermarket_on_site, supermarkets,
                     small_food_stores, demand_m, supply_mid_m, leakage_mid_m, capture_share_pct),
            by = "cand_id") %>%
  mutate(rank_in_borough = paste(walk_rank, "of", n_boro), city_selected = FALSE) %>%
  select(-walk_rank, -n_boro)

city_sites <- read_csv(city_file, show_col_types = FALSE) %>%
  transmute(cand_id = name, BoroName = borough,
            NTAName = if_else(name == "La Marqueta", "East Harlem (North)", "Hunts Point"),
            site_type = "City-selected", retailarea = sq_ft,
            walk_pop, walk_high_need_pop, walk_pct_snap_hh, walk_pct_noveh_hh,
            rank_in_borough = paste(rank_vs_borough_candidates, "of", n_sites_compared),
            city_selected = TRUE)

city_comp_file <- "output/tables/city_sites_competition.csv"
city_sites <- city_sites %>%
  left_join(read_csv(city_comp_file, show_col_types = FALSE) %>%
              select(cand_id = name, nearest_super_ft, nearest_super_name, supermarkets,
                     demand_m, supply_mid_m, leakage_mid_m, capture_share_pct),
            by = "cand_id")

subsidy_file <- "output/tables/site_subsidy.csv"
subsidy <- read_csv(subsidy_file, show_col_types = FALSE) %>%
  select(cand_id = site, store_sqft, discount_cost_low_m = cost_low_m, discount_cost_mid_m = cost_mid_m,
         discount_cost_high_m = cost_high_m, discount_cost_per_resident = cost_mid_per_resident)
candidates <- candidates %>% left_join(subsidy, by = "cand_id")
city_sites <- city_sites %>% left_join(subsidy, by = "cand_id")

site_table <- bind_rows(candidates, city_sites) %>%
  mutate(BoroName = factor(BoroName, levels = c("Bronx", "Manhattan", "Brooklyn", "Queens", "Staten Island"))) %>%
  arrange(BoroName, desc(walk_high_need_pop)) %>%
  rename(site = cand_id, borough = BoroName, neighborhood = NTAName, owner = ownername,
         retail_sqft = retailarea, lot_sqft = lotarea,
         residents_10min_walk = walk_pop, high_hardship_residents_10min_walk = walk_high_need_pop,
         pct_households_snap = walk_pct_snap_hh, pct_households_no_car = walk_pct_noveh_hh,
         supermarkets_10min_walk = supermarkets, small_food_stores_10min_walk = small_food_stores,
         supermarket_spending_m = demand_m, existing_supermarket_sales_m = supply_mid_m,
         room_for_store_m = leakage_mid_m, share_of_spending_needed_pct = capture_share_pct)

write_csv(site_table, "output/tables/site_table_all_sites.csv", na = "")

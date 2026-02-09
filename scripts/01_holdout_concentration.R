#==============================================================================
# 01_holdout_concentration.R
# EBC Holdout Concentration Analysis
# Purpose: How much 2025 crime concentrates on top-ranked blocks?
#==============================================================================
#
# USAGE:
#   source("scripts/00_ebc_load.R")
#   source("scripts/01_holdout_concentration.R")
#
# KEY QUESTIONS:
#   1. What share of 2025 outdoor felony crime falls on top 100/200/400 blocks?
#   2. What share of shootings and gun violence?
#   3. How does concentration extend to misd assault, all violent, all crime?
#   4. How stable is the spatial concentration from training to holdout?
#
# OUTPUTS:
#   - concentration_table    : % of 2025 crime on EBC blocks (all categories)
#   - Plots saved to output/
#
#==============================================================================

library(tidyverse)
library(scales)

cat("\n")
cat(strrep("=", 70), "\n")
cat("HOLDOUT CONCENTRATION ANALYSIS (2025)\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c("ranked_blocks", "holdout_block_counts", "holdout_totals",
                      "block_matrix", "TARGET_NS", "CRIME_LABELS",
                      "FELONY_VIOLENT_KY", "TRAIN_YEARS",
                      "HOLDOUT_START", "HOLDOUT_END")

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun source('scripts/00_ebc_load.R') first!")
}

if (!dir.exists("output")) dir.create("output", recursive = TRUE)

#==============================================================================
# PUBLICATION THEME
#==============================================================================

theme_ebc <- theme_minimal(base_size = 13) +
  theme(
    text = element_text(family = ""),
    plot.title = element_text(face = "bold", size = 15, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey35", size = 11, margin = margin(b = 12)),
    plot.caption = element_text(color = "grey50", size = 9, hjust = 0,
                                margin = margin(t = 10)),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 11),
    plot.margin = margin(15, 15, 10, 10)
  )

ebc_cols <- c(
  "Top 100" = "#E66101",
  "Top 200" = "#B2182B",
  "Top 400" = "#2166AC"
)

#==============================================================================
# SECTION 1: CONCENTRATION TABLE (ALL CATEGORIES)
#==============================================================================

cat("SECTION 1: Crime concentration on top-ranked blocks\n")
cat(strrep("-", 50), "\n\n")

# All categories for reporting
all_categories <- c(
  # Targeting categories
  "felony_outdoor", "murder", "robbery", "felony_assault",
  "shootings", "shots_fired", "gun_violence",
  # Broader categories
  "misd_assault_outdoor", "all_violent_outdoor",
  "all_violent_total", "all_complaints"
)

pretty_labels <- c(
  felony_outdoor       = "Felony Outdoor Violent",
  murder               = "Murder (outdoor)",
  robbery              = "Robbery (outdoor)",
  felony_assault       = "Felony Assault (outdoor)",
  shootings            = "Shootings",
  shots_fired          = "Shots Fired",
  gun_violence         = "Gun Violence (shooting + SF)",
  misd_assault_outdoor = "Misd Assault (outdoor)",
  all_violent_outdoor  = "All Violent (outdoor)",
  all_violent_total    = "All Violent (indoor + outdoor)",
  all_complaints       = "All Complaints"
)

# Group labels for plotting
category_groups <- c(
  felony_outdoor       = "Targeting",
  murder               = "Targeting",
  robbery              = "Targeting",
  felony_assault       = "Targeting",
  shootings            = "Targeting",
  shots_fired          = "Targeting",
  gun_violence         = "Targeting",
  misd_assault_outdoor = "Broader Check",
  all_violent_outdoor  = "Broader Check",
  all_violent_total    = "Broader Check",
  all_complaints       = "Broader Check"
)

# Compute concentration for each target N x category
concentration_table <- map_dfr(TARGET_NS, function(n) {
  ebc_ids <- ranked_blocks %>% filter(rank <= n) %>% pull(block_id)
  
  ebc_counts <- holdout_block_counts %>%
    filter(block_id %in% ebc_ids) %>%
    summarise(across(all_of(all_categories), sum))
  
  map_dfr(all_categories, function(cat) {
    ebc_n   <- ebc_counts[[cat]]
    total_n <- holdout_totals[[cat]]
    tibble(
      target_n = n,
      category = cat,
      label    = pretty_labels[cat],
      group    = category_groups[cat],
      ebc_count = round(ebc_n, 1),
      citywide_count = round(total_n, 1),
      pct_on_ebc = round(100 * ebc_n / total_n, 2)
    )
  })
})

n_total_blocks <- nrow(block_matrix)
cat("Total physical blocks:", format(n_total_blocks, big.mark = ","), "\n")
for (n in TARGET_NS) {
  cat("Top ", n, " = ", round(100 * n / n_total_blocks, 2), "% of blocks\n", sep = "")
}

cat("\n2025 CRIME CONCENTRATION ON EBC BLOCKS:\n\n")

cat("--- TARGETING CATEGORIES ---\n")
concentration_table %>%
  filter(group == "Targeting") %>%
  select(target_n, label, ebc_count, citywide_count, pct_on_ebc) %>%
  mutate(
    ebc_count = format(ebc_count, big.mark = ","),
    citywide_count = format(citywide_count, big.mark = ","),
    pct_on_ebc = paste0(pct_on_ebc, "%")
  ) %>%
  print(n = Inf)

cat("\n--- BROADER ASSUMPTION CHECKS ---\n")
concentration_table %>%
  filter(group == "Broader Check") %>%
  select(target_n, label, ebc_count, citywide_count, pct_on_ebc) %>%
  mutate(
    ebc_count = format(ebc_count, big.mark = ","),
    citywide_count = format(citywide_count, big.mark = ","),
    pct_on_ebc = paste0(pct_on_ebc, "%")
  ) %>%
  print(n = Inf)

write_csv(concentration_table, here::here("output", "holdout_concentration_table.csv"))
cat("\n  Saved: output/holdout_concentration_table.csv\n")

#==============================================================================
# SECTION 2: PLOT - TARGETING CONCENTRATION BAR CHART
#==============================================================================

cat("\nSECTION 2: Targeting concentration bar chart\n")
cat(strrep("-", 50), "\n")

key_categories <- c("felony_outdoor", "shootings", "gun_violence")

plot_data <- concentration_table %>%
  filter(category %in% key_categories) %>%
  mutate(
    target_label = paste0("Top ", target_n),
    target_label = factor(target_label, levels = paste0("Top ", TARGET_NS)),
    label = factor(label, levels = pretty_labels[key_categories])
  )

pct_blocks <- sapply(TARGET_NS, function(n) round(100 * n / n_total_blocks, 1))
subtitle_text <- paste0(
  "Blocks ranked by 2020-2024 felony outdoor CHI | ",
  paste0("Top ", TARGET_NS, " = ", pct_blocks, "%", collapse = ", ")
)

p1 <- ggplot(plot_data, aes(x = label, y = pct_on_ebc, fill = target_label)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65, alpha = 0.9) +
  geom_text(
    aes(label = paste0(round(pct_on_ebc, 1), "%")),
    position = position_dodge(width = 0.75),
    vjust = -0.5, size = 3.3, fontface = "bold"
  ) +
  scale_fill_manual(values = ebc_cols, name = NULL) +
  scale_y_continuous(
    limits = c(0, max(plot_data$pct_on_ebc) * 1.15),
    labels = label_percent(scale = 1)
  ) +
  labs(
    title = "Concentration of 2025 Crime on EBC-Ranked Blocks",
    subtitle = subtitle_text,
    x = NULL,
    y = "Share of 2025 citywide total",
    caption = "Training: 2020-2024 | Holdout: 2025 | All CHI weights from chi_harm_key"
  ) +
  theme_ebc

ggsave("output/fig_01_concentration_bars.pdf", p1, width = 10, height = 6, dpi = 300)
ggsave("output/fig_01_concentration_bars.png", p1, width = 10, height = 6, dpi = 300)
print(p1)
cat("  Saved: output/fig_01_concentration_bars.pdf/.png\n")

#==============================================================================
# SECTION 3: PLOT - DETAILED BREAKDOWN (TARGETING + BROADER)
#==============================================================================

cat("\nSECTION 3: Full category breakdown\n")
cat(strrep("-", 50), "\n")

detail_categories <- c("murder", "robbery", "felony_assault",
                        "shootings", "gun_violence",
                        "misd_assault_outdoor", "all_violent_outdoor",
                        "all_violent_total", "all_complaints")

plot_data_detail <- concentration_table %>%
  filter(category %in% detail_categories) %>%
  mutate(
    target_label = factor(paste0("Top ", target_n), levels = paste0("Top ", TARGET_NS)),
    label = factor(label, levels = pretty_labels[detail_categories]),
    group = factor(group, levels = c("Targeting", "Broader Check"))
  )

p2 <- ggplot(plot_data_detail, aes(x = label, y = pct_on_ebc, fill = target_label)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65, alpha = 0.9) +
  geom_text(
    aes(label = paste0(round(pct_on_ebc, 1), "%")),
    position = position_dodge(width = 0.75),
    vjust = -0.5, size = 2.6, fontface = "bold"
  ) +
  facet_wrap(~group, scales = "free_x") +
  scale_fill_manual(values = ebc_cols, name = NULL) +
  scale_y_continuous(
    limits = c(0, max(plot_data_detail$pct_on_ebc) * 1.15),
    labels = label_percent(scale = 1)
  ) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 14)) +
  labs(
    title = "2025 Crime Concentration by Category",
    subtitle = "Share of citywide total on EBC-ranked blocks: targeting vs. broader categories",
    x = NULL,
    y = "Share of 2025 citywide total",
    caption = "Training: 2020-2024 | Holdout: 2025 | Left: categories in CHI algorithm | Right: assumption checks"
  ) +
  theme_ebc +
  theme(axis.text.x = element_text(size = 8))

ggsave("output/fig_02_concentration_by_type.pdf", p2, width = 14, height = 7, dpi = 300)
ggsave("output/fig_02_concentration_by_type.png", p2, width = 14, height = 7, dpi = 300)
print(p2)
cat("  Saved: output/fig_02_concentration_by_type.pdf/.png\n")

#==============================================================================
# SECTION 4: LORENZ / CONCENTRATION CURVE
#==============================================================================

cat("\nSECTION 4: Concentration curves\n")
cat(strrep("-", 50), "\n")

lorenz_data <- holdout_block_counts %>%
  filter(!is.na(rank)) %>%
  arrange(rank) %>%
  mutate(
    cum_blocks = row_number(),
    cum_felony_ov = cumsum(felony_outdoor) / sum(holdout_block_counts$felony_outdoor),
    cum_shoot     = cumsum(shootings) / sum(holdout_block_counts$shootings),
    cum_gv        = cumsum(gun_violence) / sum(holdout_block_counts$gun_violence),
    cum_all_viol  = cumsum(all_violent_total) / sum(holdout_block_counts$all_violent_total),
    cum_all_comp  = cumsum(all_complaints) / sum(holdout_block_counts$all_complaints),
    pct_blocks    = cum_blocks / nrow(holdout_block_counts)
  )

lorenz_long <- lorenz_data %>%
  select(pct_blocks, cum_felony_ov, cum_shoot, cum_gv, cum_all_viol, cum_all_comp) %>%
  pivot_longer(-pct_blocks, names_to = "category", values_to = "cum_pct") %>%
  mutate(category = recode(category,
    cum_felony_ov = "Felony Outdoor Violent",
    cum_shoot     = "Shootings",
    cum_gv        = "Gun Violence",
    cum_all_viol  = "All Violent (in+out)",
    cum_all_comp  = "All Complaints"
  ))

lorenz_long <- bind_rows(
  tibble(pct_blocks = 0, category = unique(lorenz_long$category), cum_pct = 0),
  lorenz_long
)

# Vertical reference lines
pct_lines <- tibble(
  n = TARGET_NS,
  pct = TARGET_NS / nrow(holdout_block_counts),
  color = ebc_cols[paste0("Top ", TARGET_NS)]
)

p3 <- ggplot(lorenz_long, aes(x = pct_blocks, y = cum_pct, color = category)) +
  geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey70") +
  geom_vline(data = pct_lines, aes(xintercept = pct),
             linetype = "dotted", linewidth = 0.5, color = pct_lines$color) +
  annotate("text", x = pct_lines$pct[1] + 0.002, y = 0.03,
           label = paste0("Top ", TARGET_NS[1]),
           color = ebc_cols[1], size = 2.8, hjust = 0, fontface = "italic") +
  annotate("text", x = pct_lines$pct[2] + 0.002, y = 0.08,
           label = paste0("Top ", TARGET_NS[2]),
           color = ebc_cols[2], size = 2.8, hjust = 0, fontface = "italic") +
  annotate("text", x = pct_lines$pct[3] + 0.002, y = 0.13,
           label = paste0("Top ", TARGET_NS[3]),
           color = ebc_cols[3], size = 2.8, hjust = 0, fontface = "italic") +
  scale_x_continuous(labels = label_percent(), limits = c(0, 0.15)) +
  scale_y_continuous(labels = label_percent()) +
  scale_color_manual(
    values = c(
      "Felony Outdoor Violent" = "#D6604D",
      "Shootings" = "#1B7837",
      "Gun Violence" = "#762A83",
      "All Violent (in+out)" = "#4393C3",
      "All Complaints" = "grey50"
    ),
    name = NULL
  ) +
  labs(
    title = "Spatial Concentration of 2025 Crime on Training-Ranked Blocks",
    subtitle = "Cumulative share of 2025 crime as blocks added in 2020-2024 CHI rank order",
    x = "Cumulative share of blocks (ranked by training CHI)",
    y = "Cumulative share of 2025 crime captured",
    caption = "Dashed line = perfect equality | Dotted lines = top 100/200/400 cutoffs"
  ) +
  theme_ebc +
  theme(legend.position = c(0.75, 0.25))

ggsave("output/fig_03_concentration_curve.pdf", p3, width = 9, height = 7, dpi = 300)
ggsave("output/fig_03_concentration_curve.png", p3, width = 9, height = 7, dpi = 300)
print(p3)
cat("  Saved: output/fig_03_concentration_curve.pdf/.png\n")

#==============================================================================
# SECTION 5: TRAINING vs HOLDOUT STABILITY
#==============================================================================

cat("\nSECTION 5: Training vs holdout stability\n")
cat(strrep("-", 50), "\n")

holdout_years <- as.numeric(HOLDOUT_END - HOLDOUT_START) / 365.25
if (holdout_years < 0.5) holdout_years <- 1

stability_data <- map_dfr(TARGET_NS, function(n) {
  ebc_ids <- ranked_blocks %>% filter(rank <= n) %>% pull(block_id)
  
  train_rates <- ranked_blocks %>%
    filter(block_id %in% ebc_ids) %>%
    summarise(
      felony_outdoor = sum(felony_outdoor) / TRAIN_YEARS,
      shootings = sum(shootings) / TRAIN_YEARS,
      gun_violence = sum(gun_violence) / TRAIN_YEARS
    )
  
  holdout_rates <- holdout_block_counts %>%
    filter(block_id %in% ebc_ids) %>%
    summarise(
      felony_outdoor = sum(felony_outdoor) / holdout_years,
      shootings = sum(shootings) / holdout_years,
      gun_violence = sum(gun_violence) / holdout_years
    )
  
  bind_rows(
    train_rates %>% mutate(period = "Training (2020-2024 annual avg)", target_n = n),
    holdout_rates %>% mutate(period = "Holdout (2025)", target_n = n)
  )
})

stability_long <- stability_data %>%
  pivot_longer(
    cols = c(felony_outdoor, shootings, gun_violence),
    names_to = "category",
    values_to = "annual_count"
  ) %>%
  mutate(
    category = recode(category,
      felony_outdoor = "Felony Outdoor",
      shootings = "Shootings",
      gun_violence = "Gun Violence"
    ),
    target_label = paste0("Top ", target_n)
  )

p4 <- ggplot(stability_long, aes(x = category, y = annual_count, fill = period)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.9) +
  facet_wrap(~target_label, scales = "free_y") +
  scale_fill_manual(
    values = c("Training (2020-2024 annual avg)" = "#4393C3",
               "Holdout (2025)" = "#D6604D"),
    name = NULL
  ) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Temporal Stability: Training vs. Holdout Crime on EBC Blocks",
    subtitle = "Annualized crime counts on top-ranked blocks",
    x = NULL,
    y = "Annualized crime count",
    caption = "Training = 2020-2024 annual average | Holdout = 2025"
  ) +
  theme_ebc +
  theme(panel.grid.major.x = element_blank())

ggsave("output/fig_04_stability_comparison.pdf", p4, width = 12, height = 6, dpi = 300)
ggsave("output/fig_04_stability_comparison.png", p4, width = 12, height = 6, dpi = 300)
print(p4)
cat("  Saved: output/fig_04_stability_comparison.pdf/.png\n")

#==============================================================================
# SECTION 6: SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("HOLDOUT CONCENTRATION ANALYSIS COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("KEY FINDINGS:\n")
for (n in TARGET_NS) {
  pct_blocks <- round(100 * n / n_total_blocks, 2)
  fov_pct <- concentration_table %>%
    filter(target_n == n, category == "felony_outdoor") %>%
    pull(pct_on_ebc)
  gv_pct <- concentration_table %>%
    filter(target_n == n, category == "gun_violence") %>%
    pull(pct_on_ebc)
  all_v_pct <- concentration_table %>%
    filter(target_n == n, category == "all_violent_total") %>%
    pull(pct_on_ebc)
  all_c_pct <- concentration_table %>%
    filter(target_n == n, category == "all_complaints") %>%
    pull(pct_on_ebc)
  
  cat("  Top ", n, " blocks (", pct_blocks, "% of all blocks):\n", sep = "")
  cat("    Felony outdoor:        ", fov_pct, "%\n", sep = "")
  cat("    Gun violence:          ", gv_pct, "%\n", sep = "")
  cat("    All violent (in+out):  ", all_v_pct, "%\n", sep = "")
  cat("    All complaints:        ", all_c_pct, "%\n", sep = "")
  cat("\n")
}

cat("OUTPUTS SAVED:\n")
cat("  output/holdout_concentration_table.csv\n")
cat("  output/fig_01_concentration_bars.pdf/.png\n")
cat("  output/fig_02_concentration_by_type.pdf/.png\n")
cat("  output/fig_03_concentration_curve.pdf/.png\n")
cat("  output/fig_04_stability_comparison.pdf/.png\n")
cat("\nReady for counterfactual analysis (02_counterfactual_reduction.R)\n\n")

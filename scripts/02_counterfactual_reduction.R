#==============================================================================
# 02_counterfactual_reduction.R
# EBC Holdout Concentration Analysis
# Purpose: If EBC blocks see 10/20/30% crime reduction, what's citywide impact?
#==============================================================================
#
# USAGE:
#   source("scripts/00_ebc_load.R")
#   source("scripts/01_holdout_concentration.R")
#   source("scripts/02_counterfactual_reduction.R")
#
# KEY QUESTIONS:
#   1. Under 10/20/30% reduction on EBC blocks, how many fewer crimes citywide?
#   2. What % of CITYWIDE outdoor crime is averted?
#   3. How does this extend to gun violence, all violent, all complaints?
#
# OUTPUTS:
#   - reduction_table        : Full scenario x category matrix
#   - reduction_summary      : Key metrics for reporting
#   - Plots saved to output/
#
#==============================================================================

library(tidyverse)
library(scales)

cat("\n")
cat(strrep("=", 70), "\n")
cat("COUNTERFACTUAL REDUCTION ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c("ranked_blocks", "holdout_block_counts", "holdout_totals",
                      "concentration_table", "TARGET_NS", "block_matrix")

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun scripts 00 and 01 first!")
}

if (!dir.exists("output")) dir.create("output", recursive = TRUE)

#==============================================================================
# PUBLICATION THEME
#==============================================================================

theme_ebc <- theme_minimal(base_size = 13) +
  theme(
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
# PARAMETERS
#==============================================================================

REDUCTION_PCTS <- c(10, 20, 30)

# All categories to model
all_categories <- c(
  "felony_outdoor", "murder", "robbery", "felony_assault",
  "shootings", "shots_fired", "gun_violence",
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
  gun_violence         = "Gun Violence",
  misd_assault_outdoor = "Misd Assault (outdoor)",
  all_violent_outdoor  = "All Violent (outdoor)",
  all_violent_total    = "All Violent (in + out)",
  all_complaints       = "All Complaints"
)

cat("Reduction scenarios:", paste0(REDUCTION_PCTS, "%", collapse = ", "), "\n")
cat("Target Ns:", paste(TARGET_NS, collapse = ", "), "\n\n")

#==============================================================================
# SECTION 1: BUILD REDUCTION TABLE
#==============================================================================

cat("SECTION 1: Counterfactual reduction calculations\n")
cat(strrep("-", 50), "\n\n")

n_total_blocks <- nrow(block_matrix)

reduction_table <- expand_grid(
  target_n = TARGET_NS,
  reduction_pct = REDUCTION_PCTS
) %>%
  pmap_dfr(function(target_n, reduction_pct) {
    
    ebc_ids <- ranked_blocks %>% filter(rank <= target_n) %>% pull(block_id)
    
    ebc_counts <- holdout_block_counts %>%
      filter(block_id %in% ebc_ids) %>%
      summarise(across(all_of(all_categories), sum))
    
    map_dfr(all_categories, function(cat) {
      ebc_n   <- ebc_counts[[cat]]
      total_n <- holdout_totals[[cat]]
      
      crimes_averted <- ebc_n * (reduction_pct / 100)
      new_citywide   <- total_n - crimes_averted
      pct_citywide_reduction <- 100 * crimes_averted / total_n
      
      tibble(
        target_n       = target_n,
        reduction_pct  = reduction_pct,
        category       = cat,
        label          = pretty_labels[cat],
        ebc_count      = round(ebc_n, 1),
        citywide_count = round(total_n, 1),
        crimes_averted = round(crimes_averted, 1),
        new_citywide   = round(new_citywide, 1),
        pct_citywide_reduction = round(pct_citywide_reduction, 2)
      )
    })
  })

# --- Print summary ---
cat("COUNTERFACTUAL REDUCTION SCENARIOS:\n\n")

key_cats <- c("felony_outdoor", "shootings", "gun_violence",
              "all_violent_outdoor", "all_violent_total", "all_complaints")

for (n in TARGET_NS) {
  pct_blocks <- round(100 * n / n_total_blocks, 2)
  cat(paste0("=== Top ", n, " Blocks (", pct_blocks, "% of city) ===\n"))
  reduction_table %>%
    filter(target_n == n, category %in% key_cats) %>%
    mutate(
      scenario = paste0(reduction_pct, "% on EBC blocks"),
      crimes_averted = format(round(crimes_averted), big.mark = ","),
      pct_citywide_reduction = paste0(pct_citywide_reduction, "%")
    ) %>%
    select(label, scenario, crimes_averted, pct_citywide_reduction) %>%
    print(n = Inf)
  cat("\n")
}

write_csv(reduction_table, here::here("output", "counterfactual_reduction_table.csv"))
cat("  Saved: output/counterfactual_reduction_table.csv\n")

#==============================================================================
# SECTION 2: PLOT - CITYWIDE IMPACT (TARGETING CATEGORIES)
#==============================================================================

cat("\nSECTION 2: Citywide impact plot\n")
cat(strrep("-", 50), "\n")

plot_cats <- c("felony_outdoor", "shootings", "gun_violence")

plot_data <- reduction_table %>%
  filter(category %in% plot_cats) %>%
  mutate(
    target_label = factor(paste0("Top ", target_n), levels = paste0("Top ", TARGET_NS)),
    reduction_label = paste0(reduction_pct, "% reduction\non EBC blocks"),
    reduction_label = factor(reduction_label,
      levels = paste0(REDUCTION_PCTS, "% reduction\non EBC blocks")),
    label = factor(label, levels = pretty_labels[plot_cats])
  )

p5 <- ggplot(plot_data, aes(x = reduction_label, y = pct_citywide_reduction,
                             fill = target_label)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, alpha = 0.9) +
  geom_text(
    aes(label = paste0(round(pct_citywide_reduction, 1), "%")),
    position = position_dodge(width = 0.8),
    vjust = -0.5, size = 2.9, fontface = "bold"
  ) +
  facet_wrap(~label) +
  scale_fill_manual(values = ebc_cols, name = NULL) +
  scale_y_continuous(
    limits = c(0, max(plot_data$pct_citywide_reduction) * 1.2),
    labels = label_percent(scale = 1)
  ) +
  labs(
    title = "Citywide Crime Reduction Under EBC Intervention Scenarios",
    subtitle = "If intervention achieves X% reduction on designated blocks, what is the citywide impact?",
    x = NULL,
    y = "Citywide crime reduction",
    caption = "Based on 2025 holdout data | Blocks ranked by 2020-2024 felony outdoor CHI"
  ) +
  theme_ebc +
  theme(strip.text = element_text(face = "bold", size = 10))

ggsave("output/fig_05_citywide_reduction_scenarios.pdf", p5, width = 13, height = 7, dpi = 300)
ggsave("output/fig_05_citywide_reduction_scenarios.png", p5, width = 13, height = 7, dpi = 300)
print(p5)
cat("  Saved: output/fig_05_citywide_reduction_scenarios.pdf/.png\n")

#==============================================================================
# SECTION 3: PLOT - CRIMES AVERTED (COUNTS)
#==============================================================================

cat("\nSECTION 3: Crimes averted counts\n")
cat(strrep("-", 50), "\n")

p6 <- ggplot(plot_data, aes(x = reduction_label, y = crimes_averted,
                             fill = target_label)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, alpha = 0.9) +
  geom_text(
    aes(label = format(round(crimes_averted), big.mark = ",")),
    position = position_dodge(width = 0.8),
    vjust = -0.5, size = 2.7, fontface = "bold"
  ) +
  facet_wrap(~label, scales = "free_y") +
  scale_fill_manual(values = ebc_cols, name = NULL) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Estimated Crimes Averted Under EBC Scenarios",
    subtitle = "Absolute count reduction on EBC blocks projected to citywide totals",
    x = NULL,
    y = "Crimes averted (count)",
    caption = "Based on 2025 holdout data | Blocks ranked by 2020-2024 felony outdoor CHI"
  ) +
  theme_ebc

ggsave("output/fig_06_crimes_averted_counts.pdf", p6, width = 13, height = 7, dpi = 300)
ggsave("output/fig_06_crimes_averted_counts.png", p6, width = 13, height = 7, dpi = 300)
print(p6)
cat("  Saved: output/fig_06_crimes_averted_counts.pdf/.png\n")

#==============================================================================
# SECTION 4: PLOT - FULL HEATMAP (TARGETING + BROADER)
#==============================================================================

cat("\nSECTION 4: Full scenario heatmap\n")
cat(strrep("-", 50), "\n")

heatmap_cats <- c("murder", "robbery", "felony_assault",
                   "shootings", "gun_violence",
                   "misd_assault_outdoor", "all_violent_outdoor",
                   "all_violent_total", "all_complaints")

heatmap_data <- reduction_table %>%
  filter(category %in% heatmap_cats) %>%
  mutate(
    scenario = paste0("Top ", target_n, " x ", reduction_pct, "%"),
    label = factor(label, levels = pretty_labels[heatmap_cats])
  )

p7 <- ggplot(heatmap_data, aes(x = scenario, y = label, fill = pct_citywide_reduction)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(label = paste0(round(pct_citywide_reduction, 1), "%\n(",
                        format(round(crimes_averted), big.mark = ","), ")")),
    size = 2.5, lineheight = 0.9
  ) +
  scale_fill_gradient(
    low = "#FEE0D2", high = "#B2182B",
    name = "Citywide\nreduction",
    labels = label_percent(scale = 1)
  ) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 10)) +
  labs(
    title = "Citywide Impact Matrix: EBC Block Designation Scenarios",
    subtitle = "% citywide reduction (crimes averted) | Targeting + broader assumption checks",
    x = "Scenario (Top N blocks x reduction %)",
    y = NULL,
    caption = "Based on 2025 holdout crime data"
  ) +
  theme_ebc +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8)
  )

ggsave("output/fig_07_reduction_heatmap.pdf", p7, width = 13, height = 7, dpi = 300)
ggsave("output/fig_07_reduction_heatmap.png", p7, width = 13, height = 7, dpi = 300)
print(p7)
cat("  Saved: output/fig_07_reduction_heatmap.pdf/.png\n")

#==============================================================================
# SECTION 5: SUMMARY TABLE FOR REPORTING
#==============================================================================

cat("\nSECTION 5: Summary table for reporting\n")
cat(strrep("-", 50), "\n\n")

reduction_summary <- reduction_table %>%
  filter(category %in% key_cats) %>%
  mutate(
    pct_of_blocks = round(100 * target_n / n_total_blocks, 2),
    scenario_desc = paste0(
      "Top ", target_n, " blocks (",
      pct_of_blocks, "% of city) x ",
      reduction_pct, "% reduction"
    )
  ) %>%
  select(scenario_desc, label, ebc_count, citywide_count,
         crimes_averted, pct_citywide_reduction)

cat("REPORTING SUMMARY:\n\n")
reduction_summary %>%
  mutate(
    ebc_count = format(ebc_count, big.mark = ","),
    citywide_count = format(citywide_count, big.mark = ","),
    crimes_averted = format(round(crimes_averted), big.mark = ","),
    pct_citywide_reduction = paste0(pct_citywide_reduction, "%")
  ) %>%
  print(n = Inf)

write_csv(reduction_summary, here::here("output", "counterfactual_reduction_summary.csv"))
cat("\n  Saved: output/counterfactual_reduction_summary.csv\n")

#==============================================================================
# SECTION 6: FINAL SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("COUNTERFACTUAL ANALYSIS COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("KEY TAKEAWAY:\n")
for (n in TARGET_NS) {
  pct_blocks <- round(100 * n / n_total_blocks, 1)
  
  row_felony <- reduction_table %>%
    filter(target_n == n, reduction_pct == 20, category == "felony_outdoor")
  row_gv <- reduction_table %>%
    filter(target_n == n, reduction_pct == 20, category == "gun_violence")
  row_all_v <- reduction_table %>%
    filter(target_n == n, reduction_pct == 20, category == "all_violent_total")
  row_all_c <- reduction_table %>%
    filter(target_n == n, reduction_pct == 20, category == "all_complaints")
  
  cat("  Intervening on ", n, " blocks (", pct_blocks, "% of city) with 20% reduction:\n", sep = "")
  cat("    Felony outdoor:  ", round(row_felony$pct_citywide_reduction, 1),
      "% citywide reduction (~", format(round(row_felony$crimes_averted), big.mark = ","),
      " fewer)\n", sep = "")
  cat("    Gun violence:    ", round(row_gv$pct_citywide_reduction, 1),
      "% (~", format(round(row_gv$crimes_averted), big.mark = ","), " fewer)\n", sep = "")
  cat("    All violent:     ", round(row_all_v$pct_citywide_reduction, 1),
      "% (~", format(round(row_all_v$crimes_averted), big.mark = ","), " fewer)\n", sep = "")
  cat("    All complaints:  ", round(row_all_c$pct_citywide_reduction, 1),
      "% (~", format(round(row_all_c$crimes_averted), big.mark = ","), " fewer)\n", sep = "")
  cat("\n")
}

cat("ALL OUTPUTS:\n")
cat("  Tables:\n")
cat("    output/counterfactual_reduction_table.csv\n")
cat("    output/counterfactual_reduction_summary.csv\n")
cat("  Figures:\n")
cat("    output/fig_05_citywide_reduction_scenarios.pdf/.png\n")
cat("    output/fig_06_crimes_averted_counts.pdf/.png\n")
cat("    output/fig_07_reduction_heatmap.pdf/.png\n")
cat("\n")

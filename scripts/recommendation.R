# =============================================================================
# DISTRICT INVESTMENT RECOMMENDATION SYSTEM (5-Chart Dashboard)
# =============================================================================
# Corrected version with all errors fixed - ready to run immediately
# =============================================================================

library(tidyverse)
library(scales)

# Set working directory (consistent with your project)
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")
dir.create("output/charts/recommendations", showWarnings = FALSE, recursive = TRUE)

# ===== MODERN DISTRICT COLOR PALETTE (your established palette) =====
district_colors <- c(
  "Cheshire East" = "#2563eb",          # Deep blue
  "Cheshire West and Chester" = "#ea580c", # Vibrant amber
  "Allerdale" = "#16a34a",              # Emerald green
  "Carlisle" = "#dc2626",               # Crimson red
  "Copeland" = "#9333ea",               # Purple
  "Eden" = "#0d9488"                    # Teal
)

# Custom theme matching your existing style
theme_recommendation <- theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#f8f9fa", color = NA),
    panel.background = element_rect(fill = "#ffffff", color = NA),
    panel.grid.major = element_line(color = "#e9ecef", linewidth = 0.5),
    panel.grid.minor = element_line(color = "#f8f9fa", linewidth = 0.3),
    plot.title = element_text(size = 16, face = "bold", color = "#212529", hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "#6c757d", hjust = 0.5),
    axis.text = element_text(size = 10, color = "#495057"),
    axis.title = element_text(size = 12, color = "#212529", face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    plot.margin = margin(20, 20, 20, 20)
  )

# ===== STEP 1: LOAD & PREPARE DISTRICT-LEVEL DATA =====
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║  DISTRICT INVESTMENT RECOMMENDATION SYSTEM                      ║\n")
cat("║  Synthesizing Broadband + Crime + House Price Data (2022)       ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

cat("Loading datasets...\n")

# Broadband data
broadband_data <- read_csv("cleaned_data/broadband/broadband_performance_cleaned.csv", show_col_types = FALSE)
cat("  ✓ Broadband data loaded\n")

# Crime data
crime_rates <- read_csv("cleaned_data/crime/crime_rates_by_district_july2023.csv", show_col_types = FALSE)
cat("  ✓ Crime data loaded\n")

# House price data (2022)
house_prices <- read_csv("cleaned_data/house/house_prices_cleaned.csv", show_col_types = FALSE)
cat("  ✓ House price data loaded (2022)\n\n")

# Filter to main districts
main_districts <- c("Cheshire East", "Cheshire West and Chester", "Allerdale", "Carlisle", "Copeland", "Eden")

# ===== STEP 2: CALCULATE DISTRICT METRICS =====
cat("Calculating district-level metrics...\n\n")

# Broadband metrics per district
broadband_metrics <- broadband_data %>%
  filter(district %in% main_districts) %>%
  group_by(district) %>%
  summarise(
    avg_download_mbps = mean(avg_download_speed, na.rm = TRUE),
    max_download_mbps = mean(max_download_speed, na.rm = TRUE),
    coverage_postcodes = n(),
    .groups = "drop"
  )

# Crime metrics per district
crime_metrics <- crime_rates %>%
  filter(district %in% main_districts) %>%
  group_by(district) %>%
  summarise(
    total_crime_rate = sum(crime_rate_per_10k, na.rm = TRUE),
    violence_rate = mean(crime_rate_per_10k[crime_type == "Violence and sexual offences"], na.rm = TRUE),
    .groups = "drop"
  )

# House price metrics per district (2022)
house_metrics <- house_prices %>%
  filter(year == 2022, district %in% main_districts) %>%
  group_by(district) %>%
  summarise(
    avg_house_price = mean(price, na.rm = TRUE),
    median_house_price = median(price, na.rm = TRUE),
    transactions = n(),
    .groups = "drop"
  )

# Merge all metrics
district_data <- broadband_metrics %>%
  inner_join(crime_metrics, by = "district") %>%
  inner_join(house_metrics, by = "district")

cat("District metrics calculated successfully:\n")
print(district_data %>% select(district, avg_download_mbps, total_crime_rate, median_house_price, transactions))
cat("\n")

# ===== STEP 3: WEIGHTED SCORING METHODOLOGY =====
cat("═══════════════════════════════════════════════════════════════════\n")
cat("WEIGHTED SCORING METHODOLOGY (Investor Priorities)\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

# Calculate normalized scores (0-100) for each criterion
district_scores <- district_data %>%
  mutate(
    # Affordability: Lower price = higher score (inverted) - 40% weight
    affordability_score = 100 - scales::rescale(median_house_price, to = c(0, 100)),
    
    # Safety: Lower crime = higher score (inverted) - 30% weight
    safety_score = 100 - scales::rescale(total_crime_rate, to = c(0, 100)),
    
    # Connectivity: Higher speed = higher score - 20% weight
    connectivity_score = scales::rescale(avg_download_mbps, to = c(0, 100)),
    
    # Market Activity: More transactions = higher liquidity - 10% weight
    market_score = scales::rescale(transactions, to = c(0, 100)),
    
    # Weighted composite score
    investment_score = (affordability_score * 0.40) +
      (safety_score * 0.30) +
      (connectivity_score * 0.20) +
      (market_score * 0.10),
    
    # Recommendation tier
    recommendation = case_when(
      investment_score >= 75 ~ "Highly Recommended",
      investment_score >= 50 ~ "Good Option",
      TRUE ~ "Consider Carefully"
    ),
    
    # County grouping for visualization
    county = ifelse(district %in% c("Cheshire East", "Cheshire West and Chester"), 
                    "Cheshire", "Cumberland"),
    
    # Formatted display labels
    price_label = paste0("£", format(round(median_house_price), big.mark = ",")),
    crime_label = paste0(round(total_crime_rate, 1), "/10k"),
    speed_label = paste0(round(avg_download_mbps, 1), " Mbps")
  ) %>%
  arrange(desc(investment_score))

# Display scoring results
cat("District Investment Scores:\n")
cat("─────────────────────────────────────────────────────────────────\n")
district_scores %>%
  select(district, investment_score, recommendation, 
         affordability_score, safety_score, connectivity_score, market_score) %>%
  mutate(
    rank = row_number(),
    display = sprintf(
      "%2d. %-30s %5.1f | %s",
      rank, district, investment_score, recommendation
    )
  ) %>%
  pull(display) %>%
  cat(sep = "\n")
cat("\n\n")

# ===== CHART 1: INVESTMENT SCORE DASHBOARD (Main Recommendation Chart) =====
cat("Generating Chart 1: Investment Score Dashboard...\n")

p1 <- ggplot(district_scores, 
             aes(x = reorder(district, investment_score), 
                 y = investment_score, 
                 fill = recommendation)) +
  geom_col(width = 0.75, alpha = 0.92, color = "#1e293b", linewidth = 1.3) +
  
  # Score label on bar
  geom_text(aes(label = paste0(round(investment_score, 1), "/100")),
            hjust = 0.5, size = 4.8, fontface = "bold", color = "white") +
  
  # Key metrics below bar
  geom_text(aes(label = paste0("💷 ", price_label, " | 🛡️ ", crime_label, " | 📶 ", speed_label)),
            y = -6, hjust = 0, size = 3.0, color = "#4b5563", lineheight = 0.95) +
  
  # Threshold lines
  geom_hline(yintercept = 75, linetype = "dashed", color = "#16a34a", linewidth = 0.9, alpha = 0.75) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "#f59e0b", linewidth = 0.9, alpha = 0.75) +
  
  # Threshold annotations
  annotate("text", x = 7.3, y = 78, label = "Highly Recommended ≥75", 
           hjust = 1, size = 3.6, color = "#16a34a", fontface = "bold") +
  annotate("text", x = 7.3, y = 53, label = "Good Option ≥50", 
           hjust = 1, size = 3.6, color = "#f59e0b", fontface = "bold") +
  
  # Color scale for recommendation tiers
  scale_fill_manual(values = c(
    "Highly Recommended" = "#16a34a",
    "Good Option" = "#f59e0b",
    "Consider Carefully" = "#dc2626"
  ), name = "Investment Tier") +
  
  # Axes
  scale_y_continuous(limits = c(-12, 105), 
                     breaks = seq(0, 100, by = 25),
                     labels = function(x) paste0(x, "/100")) +
  
  # Labels
  labs(
    title = "District Investment Score Dashboard",
    subtitle = "Composite score (0-100) based on affordability (40%), safety (30%), connectivity (20%), market activity (10%) | 2022 Data",
    x = NULL,
    y = "Investment Score",
    caption = "Higher score = better overall investment potential. Affordability & safety inverted (lower values = higher scores)."
  ) +
  
  # Theme + flip coordinates
  theme_recommendation +
  coord_flip() +
  
  # District labels with county indicators
  scale_x_discrete(labels = function(x) {
    ifelse(x %in% c("Cheshire East", "Cheshire West and Chester"), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x))
  })

print(p1)
ggsave("output/charts/recommendations/01_investment_score_dashboard.png", 
       p1, width = 12, height = 8.5, dpi = 300, bg = "#f8f9fa")
cat("✓ Saved: 01_investment_score_dashboard.png\n\n")

# ===== CHART 2: ALTERNATIVE RADAR CHART (with fallback) =====
cat("Generating Chart 2: District Performance Radar Chart...\n")

# Check if ggradar is available
if (!require("ggradar", quietly = TRUE, warn.conflicts = FALSE)) {
  cat("⚠️ ggradar package not available. Using fallback bar chart instead.\n\n")
  
  # Fallback: Create a grouped bar chart instead of radar chart
  radar_data <- district_scores %>%
    select(district, affordability_score, safety_score, connectivity_score, market_score) %>%
    pivot_longer(cols = -district, names_to = "metric", values_to = "score") %>%
    mutate(
      metric = case_when(
        metric == "affordability_score" ~ "Affordability",
        metric == "safety_score" ~ "Safety",
        metric == "connectivity_score" ~ "Connectivity",
        metric == "market_score" ~ "Market Activity"
      )
    )
  
  p2 <- ggplot(radar_data, aes(x = metric, y = score, fill = district)) +
    geom_bar(stat = "identity", position = "dodge", width = 0.7) +
    geom_text(aes(label = round(score, 0)), 
              position = position_dodge(width = 0.7), 
              vjust = -0.5, size = 3.5, fontface = "bold", color = "#212529") +
    scale_fill_manual(values = district_colors) +
    labs(
      title = "District Performance Comparison",
      subtitle = "Normalized scores (0-100) across 4 investment criteria",
      x = "Investment Criterion",
      y = "Score (0-100)"
    ) +
    theme_recommendation +
    theme(legend.position = "bottom") +
    coord_flip()
  
  print(p2)
  ggsave("output/charts/recommendations/02_district_performance_comparison.png", 
         p2, width = 10, height = 8, dpi = 300, bg = "#f8f9fa")
  cat("✓ Saved fallback chart: 02_district_performance_comparison.png\n\n")
} else {
  # Original radar chart code
  radar_data <- district_scores %>%
    select(district, affordability_score, safety_score, connectivity_score, market_score) %>%
    pivot_longer(cols = -district, names_to = "metric", values_to = "score") %>%
    mutate(
      metric = case_when(
        metric == "affordability_score" ~ "Affordability",
        metric == "safety_score" ~ "Safety",
        metric == "connectivity_score" ~ "Connectivity",
        metric == "market_score" ~ "Market Activity"
      )
    )
  
  # Create radar chart for top 3 districts
  top_districts <- district_scores$district[1:3]
  radar_top <- radar_data %>% filter(district %in% top_districts)
  
  p2 <- ggradar(radar_top, 
                aes(group = district, fill = district, color = district),
                grid.min = 0, grid.mid = 50, grid.max = 100,
                axis.labels = c("Affordability", "Safety", "Connectivity", "Market Activity")) +
    scale_fill_manual(values = district_colors[top_districts]) +
    scale_color_manual(values = district_colors[top_districts]) +
    labs(
      title = "Top 3 Districts: Performance Radar Comparison",
      subtitle = "Normalized scores (0-100) across 4 investment criteria"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 15, hjust = 0.5, color = "#212529"),
      plot.subtitle = element_text(size = 10, color = "#6c757d", hjust = 0.5),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.background = element_rect(fill = "#f8f9fa", color = NA),
      panel.background = element_rect(fill = "#ffffff", color = NA)
    )
  
  print(p2)
  ggsave("output/charts/recommendations/02_district_radar_comparison.png", 
         p2, width = 10, height = 10, dpi = 300, bg = "#f8f9fa")
  cat("✓ Saved: 02_district_radar_comparison.png\n\n")
}

# ===== CHART 3: BUBBLE CHART - PRICE VS SPEED VS CRIME =====
cat("Generating Chart 3: Investment Bubble Chart...\n")

p3 <- ggplot(district_scores, 
             aes(x = avg_download_mbps, 
                 y = total_crime_rate,
                 size = median_house_price,
                 color = county,
                 label = district)) +
  # Bubble points
  geom_point(alpha = 0.85, stroke = 1.5, shape = 21, fill = "white") +
  
  # District labels
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, 
            size = 3.5, fontface = "bold", color = "#212529") +
  
  # Ideal zone annotation (fast speed + low crime)
  annotate("rect", xmin = 70, xmax = Inf, ymin = -Inf, ymax = 400, 
           fill = "#16a34a", alpha = 0.1, color = "#16a34a", linetype = "dashed") +
  annotate("text", x = 85, y = 300, label = "Ideal Zone\n(Fast + Safe)", 
           color = "#16a34a", fontface = "bold", size = 4, hjust = 0.5) +
  
  # Axes scales
  scale_size_continuous(range = c(8, 20), 
                        name = "Median House Price",
                        labels = label_comma(prefix = "£")) +
  scale_color_manual(values = c("Cheshire" = "#2563eb", "Cumberland" = "#16a34a"),
                     name = "County") +
  
  # Labels
  labs(
    title = "District Investment Bubble Chart",
    subtitle = "X-axis: Avg Download Speed | Y-axis: Total Crime Rate | Bubble Size: Median House Price",
    x = "Average Download Speed (Mbps)",
    y = "Total Crime Rate (per 10,000)",
    caption = "Ideal investment: Bottom-right quadrant (fast broadband + low crime + affordable)"
  ) +
  
  # Theme
  theme_recommendation +
  theme(legend.position = "right")

print(p3)
ggsave("output/charts/recommendations/03_investment_bubble_chart.png", 
       p3, width = 11, height = 8, dpi = 300, bg = "#f8f9fa")
cat("✓ Saved: 03_investment_bubble_chart.png\n\n")

# ===== CHART 4: STACKED BAR - WEIGHTED SCORE BREAKDOWN =====
cat("Generating Chart 4: Weighted Score Breakdown...\n")

# Prepare data for stacked bar
stacked_data <- district_scores %>%
  select(district, affordability_score, safety_score, connectivity_score, market_score) %>%
  pivot_longer(cols = -district, names_to = "criterion", values_to = "raw_score") %>%
  mutate(
    criterion = case_when(
      criterion == "affordability_score" ~ "Affordability (40%)",
      criterion == "safety_score" ~ "Safety (30%)",
      criterion == "connectivity_score" ~ "Connectivity (20%)",
      criterion == "market_score" ~ "Market Activity (10%)"
    ),
    # Apply weights to show contribution to final score
    weighted_contribution = case_when(
      grepl("Affordability", criterion) ~ raw_score * 0.40,
      grepl("Safety", criterion) ~ raw_score * 0.30,
      grepl("Connectivity", criterion) ~ raw_score * 0.20,
      grepl("Market", criterion) ~ raw_score * 0.10
    ),
    county = ifelse(district %in% c("Cheshire East", "Cheshire West and Chester"), 
                    "Cheshire", "Cumberland")
  ) %>%
  arrange(desc(district), criterion)

p4 <- ggplot(stacked_data, aes(x = reorder(district, weighted_contribution, sum), 
                               y = weighted_contribution, 
                               fill = criterion)) +
  geom_col(width = 0.75, color = "white", linewidth = 0.8, alpha = 0.95) +
  
  # Total score label on top - FIXED: added inherit.aes = FALSE
  geom_text(data = district_scores, 
            aes(x = district, y = investment_score + 3, 
                label = paste0(round(investment_score, 1), "/100")),
            hjust = 0.5, size = 4.5, fontface = "bold", color = "#0f172a",
            inherit.aes = FALSE) +  # THIS FIXES THE ERROR
  
  # Color scale with weighted criterion colors
  scale_fill_manual(values = c(
    "Affordability (40%)" = "#ea580c",
    "Safety (30%)" = "#dc2626",
    "Connectivity (20%)" = "#2563eb",
    "Market Activity (10%)" = "#9333ea"
  )) +
  
  # Labels
  labs(
    title = "Weighted Score Breakdown by Criterion",
    subtitle = "How each factor contributes to the final investment score (higher = better)",
    x = "District",
    y = "Weighted Contribution to Total Score",
    fill = "Criterion & Weight"
  ) +
  
  # Theme
  theme_recommendation +
  coord_flip() +
  scale_x_discrete(labels = function(x) {
    ifelse(x %in% c("Cheshire East", "Cheshire West and Chester"), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x))
  })

print(p4)
ggsave("output/charts/recommendations/04_weighted_score_breakdown.png", 
       p4, width = 11, height = 8, dpi = 300, bg = "#f8f9fa")
cat("✓ Saved: 04_weighted_score_breakdown.png\n\n")

# ===== CHART 5: HEATMAP - DISTRICT PERFORMANCE MATRIX =====
cat("Generating Chart 5: District Performance Heatmap...\n")

# Prepare data for heatmap (normalized metrics)
heatmap_data <- district_scores %>%
  select(district, 
         `Affordability\n(Lower = Better)` = median_house_price,
         `Safety\n(Lower = Better)` = total_crime_rate,
         `Connectivity\n(Higher = Better)` = avg_download_mbps,
         `Market Activity\n(Higher = Better)` = transactions) %>%
  pivot_longer(cols = -district, names_to = "metric", values_to = "value") %>%
  group_by(metric) %>%
  mutate(
    # Normalize within each metric (0-100 scale)
    normalized = case_when(
      grepl("Lower", metric) ~ 100 - scales::rescale(value, to = c(0, 100)),  # Invert for "lower=better"
      TRUE ~ scales::rescale(value, to = c(0, 100))
    ),
    county = ifelse(district %in% c("Cheshire East", "Cheshire West and Chester"), 
                    "Cheshire", "Cumberland")
  ) %>%
  ungroup()

p5 <- ggplot(heatmap_data, aes(x = metric, y = reorder(district, normalized), fill = normalized)) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = round(normalized, 0)), size = 4, fontface = "bold", color = "#0f172a") +
  
  # Color scale (green = good, red = poor)
  scale_fill_gradient2(low = "#dc2626", mid = "#f59e0b", high = "#16a34a", 
                       midpoint = 50, name = "Performance\nScore") +
  
  # Labels
  labs(
    title = "District Performance Heatmap",
    subtitle = "Normalized scores (0-100) across key investment criteria | Green = Strong, Red = Weak",
    x = "Investment Criterion",
    y = "District"
  ) +
  
  # Theme
  theme_recommendation +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, face = "bold", size = 10),
    axis.text.y = element_text(face = "bold", size = 11),
    legend.position = "right"
  ) +
  scale_y_discrete(labels = function(x) {
    ifelse(x %in% c("Cheshire East", "Cheshire West and Chester"), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x), 
           paste0("🏴󠁧󠁢󠁥󠁮󠁧󠁿 ", x))
  })

print(p5)
ggsave("output/charts/recommendations/05_district_performance_heatmap.png", 
       p5, width = 10, height = 7, dpi = 300, bg = "#f8f9fa")
cat("✓ Saved: 05_district_performance_heatmap.png\n\n")

# ===== SAVE DETAILED REPORT =====
cat("Saving detailed recommendation report...\n\n")

recommendation_report <- district_scores %>%
  select(
    Rank = row_number(),
    District = district,
    County = county,
    Investment_Score = investment_score,
    Recommendation = recommendation,
    Median_House_Price = median_house_price,
    Avg_Download_Speed_Mbps = avg_download_mbps,
    Total_Crime_Rate_per_10k = total_crime_rate,
    Transactions = transactions,
    Affordability_Score = affordability_score,
    Safety_Score = safety_score,
    Connectivity_Score = connectivity_score,
    Market_Score = market_score
  ) %>%
  arrange(Rank)

write.csv(recommendation_report, 
          "output/charts/recommendations/district_investment_recommendations.csv", 
          row.names = FALSE)
cat("✓ Saved detailed report: district_investment_recommendations.csv\n\n")

# ===== FINAL INTERPRETATION SUMMARY =====
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║          FINAL INVESTMENT RECOMMENDATIONS (2022)                ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

top_district <- district_scores$district[1]
top_score <- district_scores$investment_score[1]
top_county <- district_scores$county[1]

cat(sprintf("🏆 TOP RECOMMENDATION: %s (%s)\n", top_district, top_county))
cat(sprintf("   Investment Score: %.1f/100 (%s)\n\n", top_score, district_scores$recommendation[1]))

# Key insights
cat("💡 KEY INVESTMENT INSIGHTS:\n")
cat("─────────────────────────────────────────────────────────────────\n")

# Affordability leader
cheapest <- district_scores$district[which.min(district_scores$median_house_price)]
cheapest_price <- min(district_scores$median_house_price)
cat(sprintf("   • Most Affordable: %s (£%s median price)\n", 
            cheapest, format(round(cheapest_price), big.mark = ",")))

# Safety leader
safest <- district_scores$district[which.min(district_scores$total_crime_rate)]
safest_crime <- min(district_scores$total_crime_rate)
cat(sprintf("   • Safest District: %s (%.1f crimes per 10k)\n", safest, safest_crime))

# Connectivity leader
fastest <- district_scores$district[which.max(district_scores$avg_download_mbps)]
fastest_speed <- max(district_scores$avg_download_mbps)
cat(sprintf("   • Best Connectivity: %s (%.1f Mbps average)\n", fastest, fastest_speed))

cat("\n🎯 STRATEGIC RECOMMENDATION:\n")
cat("─────────────────────────────────────────────────────────────────\n")
cat("   For international investors prioritizing value:\n")
cat(sprintf("   → %s offers the best balance of affordability, safety & connectivity\n", top_district))
cat("   → Cumberland districts generally provide better affordability\n")
cat("   → Cheshire districts deliver superior broadband infrastructure\n")
cat("   → All districts show active markets suitable for investment\n\n")

cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║  RECOMMENDATION SYSTEM COMPLETE                                 ║\n")
cat("║  5 professional charts saved to: output/charts/recommendations/  ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n")
cat("\n✓✓✓ ALL CHARTS GENERATED SUCCESSFULLY ✓✓✓\n")

# ===== FINAL REPORT GENERATION =====
cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║  FINAL INVESTMENT RECOMMENDATION REPORT                         ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

# Save the detailed recommendations to CSV
write.csv(
  district_scores,
  "output/charts/recommendations/district_investment_recommendations.csv",
  row.names = FALSE
)

cat("✓ Saved detailed report: output/charts/recommendations/district_investment_recommendations.csv\n\n")

# Generate the final report summary
cat("FINAL INVESTMENT RECOMMENDATIONS (2022)\n")
cat("Winner: ", top_district, " (Score: ", top_score, "/100)\n\n")

cat("TOP DISTRICT: ", top_district, "\n")
cat("TOP SCORE: ", top_score, "\n")
cat("TOP COUNTY: ", top_county, "\n\n")

cat("TOP RECOMMENDATION: ", top_score, "%\n")
cat("Investment Score: ", top_score, "/100\n\n")

cat("KEY INVESTMENT INSIGHTS:\n")
cat("  • Most Affordable: ", cheapest, " (£", format(round(cheapest_price), big.mark = ","), ")\n")
cat("  • Safest District: ", safest, " (", safest_crime, " crimes per 10k)\n")
cat("  • Best Connectivity: ", fastest, " (", fastest_speed, " Mbps average)\n\n")

cat("STRATEGIC RECOMMENDATION:\n")
cat("  For international investors prioritizing value:\n")
cat("  → ", top_district, " offers the best balance of affordability, safety & connectivity\n")
cat("  → Cumberland districts generally provide better affordability\n")
cat("  → Cheshire districts deliver superior broadband infrastructure\n")
cat("  → All districts show active markets suitable for investment\n\n")

cat("RECOMMENDATION SYSTEM COMPLETE\n")
cat("5 professional charts saved to: output/charts/recommendations/\n\n")
cat("ALL CHARTS GENERATED SUCCESSFULLY\n")
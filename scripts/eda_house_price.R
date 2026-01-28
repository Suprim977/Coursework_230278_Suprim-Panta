# =============================================================================
# EDA - HOUSE PRICE VISUALIZATIONS BY DISTRICT (2022 Data)
# =============================================================================
# Enhanced with modern colors + RStudio display + file saving
# Year: 2022
# =============================================================================

# Load required libraries
library(tidyverse)
library(scales)
library(ggplot2)

# Set working directory
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")
# Create charts directory
dir.create("output/charts/house_price", showWarnings = FALSE, recursive = TRUE)

# Load cleaned house price data
cat("Loading cleaned house price data...\n")
house_data <- read_csv("cleaned_data/house/house_prices_cleaned.csv", show_col_types = FALSE)

# Filter for 2022 data
year_selected <- 2022
house_2022 <- house_data %>% filter(year == year_selected)

cat(paste("Total 2022 records:", nrow(house_2022), "\n\n"))

# ===== MODERN COLOR PALETTE =====
# Professional, accessible colors (Tableau 10 inspired)
# Note: District names standardized to match common capitalization
district_colors <- c(
  "Cheshire East" = "#2563eb",          # Blue
  "Cheshire West and Chester" = "#ea580c", # Orange
  "Cheshire West And Chester" = "#ea580c", # Alternate capitalization fallback
  "Cumberland" = "#16a34a"              # Green
)

# Custom theme with background (lightened for better contrast)
theme_with_bg <- theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#f8f9fa", color = NA),
    panel.background = element_rect(fill = "#ffffff", color = NA),
    panel.grid.major = element_line(color = "#e9ecef"),
    panel.grid.minor = element_line(color = "#f8f9fa"),
    plot.title = element_text(size = 14, face = "bold", color = "#212529"),
    plot.subtitle = element_text(size = 10, color = "#6c757d"),
    axis.text = element_text(size = 10, color = "#495057"),
    axis.title = element_text(size = 11, color = "#212529"),
    legend.background = element_rect(fill = "#f8f9fa", color = NA),
    plot.margin = margin(15, 15, 15, 15)
  )


# 1. BOX PLOT - House Price Distribution by District (2022)

cat("1. Creating Box Plot - House Price by District (2022)...\n")

p1 <- ggplot(house_2022, aes(x = reorder(district, price, FUN = median), y = price, fill = district)) +
  geom_boxplot(outlier.shape = 21, outlier.size = 1.5, outlier.alpha = 0.4, 
               outlier.fill = "white", outlier.color = "#495057") +
  scale_y_continuous(labels = label_comma(prefix = "£"), limits = c(0, 800000)) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "House Price Distribution by District (2022)",
    subtitle = "Comparing districts in Cheshire and Cumberland",
    x = "District",
    y = "Price (£)",
    caption = "Note: Prices above £800k excluded for visualization"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p1)  # Display in RStudio
ggsave("output/charts/house_price/01_boxplot_house_price_by_district.png", p1, width = 10, height = 6, dpi = 300)
cat("  Saved: 01_boxplot_house_price_by_district.png\n\n")


# 2. BAR CHART - Average House Price by District (2022)

cat("2. Creating Bar Chart - Average House Price by District (2022)...\n")

avg_by_district <- house_2022 %>%
  group_by(district) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    count = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_price))

p2 <- ggplot(avg_by_district, aes(x = reorder(district, avg_price), y = avg_price, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = paste0("£", format(round(avg_price), big.mark = ","))), 
            hjust = -0.1, size = 4, fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = label_comma(prefix = "£"), expand = expansion(mult = c(0, 0.2))) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "Average House Price by District (2022)",
    subtitle = "Comparison across all districts",
    x = "District",
    y = "Average Price (£)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p2)  # Display in RStudio
ggsave("output/charts/house_price/02_barchart_avg_price_by_district.png", p2, width = 10, height = 5, dpi = 300)
cat("  Saved: 02_barchart_avg_price_by_district.png\n\n")


# 3. BAR CHART - Transaction Count by District (2022)

cat("3. Creating Bar Chart - Transaction Count by District (2022)...\n")

p3 <- ggplot(avg_by_district, aes(x = reorder(district, count), y = count, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = format(count, big.mark = ",")), 
            hjust = -0.1, size = 4, fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "Number of House Transactions by District (2022)",
    subtitle = "Total property sales in each district",
    x = "District",
    y = "Number of Transactions"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p3)  # Display in RStudio
ggsave("output/charts/house_price/03_barchart_transactions_by_district.png", p3, width = 10, height = 5, dpi = 300)
cat("  Saved: 03_barchart_transactions_by_district.png\n\n")


# 4. LINE GRAPH - Monthly House Price Trend by District (2022)
cat("4. Creating Line Graph - Monthly Price Trend by District (2022)...\n")

monthly_by_district <- house_2022 %>%
  group_by(month, district) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    count = n(),
    .groups = "drop"
  )

p4 <- ggplot(monthly_by_district, aes(x = month, y = avg_price, color = district, group = district)) +
  geom_line(linewidth = 1.3, alpha = 0.9) +
  geom_point(size = 3, stroke = 1.2, shape = 21, fill = "white") +
  scale_y_continuous(labels = label_comma(prefix = "£")) +
  scale_x_continuous(breaks = 1:12, labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", 
                                               "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
  scale_color_manual(values = district_colors) +
  labs(
    title = "Monthly Average House Price Trend by District (2022)",
    subtitle = "Price fluctuations throughout the year",
    x = "Month",
    y = "Average Price (£)",
    color = "District"
  ) +
  theme_with_bg +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold")
  )

print(p4)  # Display in RStudio
ggsave("output/charts/house_price/04_linegraph_monthly_trend_by_district.png", p4, width = 12, height = 6, dpi = 300)
cat("  Saved: 04_linegraph_monthly_trend_by_district.png\n\n")


# 5. PIE CHART - Market Share by District (2022)
cat("5. Creating Pie Chart - Market Share by District (2022)...\n")

market_share <- avg_by_district %>%
  mutate(
    percentage = count / sum(count) * 100,
    label = paste0(district, "\n", round(percentage, 1), "%")
  )

# Modern pie colors matching district palette
pie_colors <- c("#2563eb", "#ea580c", "#16a34a")

png("output/charts/house_price/05_pie_market_share_by_district.png", width = 800, height = 700, res = 120, bg = "#f8f9fa")
par(bg = "#f8f9fa", mar = c(2, 2, 4, 2))
pie(market_share$count, 
    labels = market_share$label,
    col = pie_colors[1:nrow(market_share)],
    main = "House Market Share by District (2022)\nBased on Number of Transactions",
    cex = 0.95,
    cex.main = 1.3,
    border = "#adb5bd")
dev.off()
cat("  Saved: 05_pie_market_share_by_district.png\n\n")

# Optional: Display pie chart in RStudio using ggplot2 version
p5_gg <- ggplot(market_share, aes(x = "", y = count, fill = district)) +
  geom_col(width = 1, color = "white", alpha = 0.9) +
  coord_polar("y", start = 0) +
  scale_fill_manual(values = district_colors) +
  geom_text(aes(label = paste0(round(percentage, 1), "%")),
            position = position_stack(vjust = 0.5), size = 5, color = "white", fontface = "bold") +
  labs(title = "House Market Share by District (2022)",
       subtitle = "Based on Number of Transactions",
       fill = "District") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#f8f9fa", color = NA),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", color = "#212529"),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "#6c757d"),
    legend.position = "bottom"
  )

print(p5_gg)  # Display in RStudio
ggsave("output/charts/house_price/05_pie_market_share_gg.png", p5_gg, width = 8, height = 8, dpi = 300)
cat("  Also saved ggplot2 version: 05_pie_market_share_gg.png\n\n")

# =============================================================================
# SUMMARY
# =============================================================================
cat("=== House Price EDA by District Complete (2022 Data)! ===\n\n")
cat("Charts saved in 'output/charts/house_price/' folder:\n")
cat("  1. 01_boxplot_house_price_by_district.png\n")
cat("  2. 02_barchart_avg_price_by_district.png\n")
cat("  3. 03_barchart_transactions_by_district.png\n")
cat("  4. 04_linegraph_monthly_trend_by_district.png\n")
cat("  5. 05_pie_market_share_by_district.png (base R)\n")
cat("  6. 05_pie_market_share_gg.png (ggplot2 version)\n")

# Print summary
cat("\n=== Summary Statistics by District (2022) ===\n")
house_2022 %>%
  group_by(district) %>%
  summarise(
    Total_Transactions = n(),
    Mean_Price = round(mean(price)),
    Median_Price = round(median(price))
  ) %>% 
print()


# =============================================================================
# EDA - BROADBAND SPEED VISUALIZATIONS BY DISTRICT (2022 Data)
# =============================================================================
# Enhanced with modern color palette + RStudio display + file saving
# =============================================================================

# Load required libraries
library(tidyverse)
library(scales)
library(ggplot2)

# Set working directory
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")
# Create output directory
dir.create("output/charts/broadband", showWarnings = FALSE, recursive = TRUE)

# Load cleaned broadband data
cat("Loading cleaned broadband data...\n")
broadband_data <- read_csv("cleaned_data/broadband/broadband_performance_cleaned.csv", show_col_types = FALSE)

cat(paste("Total records loaded:", nrow(broadband_data), "\n\n"))

# ===== NEW MODERN COLOR PALETTE =====
# Professional, accessible colors with strong district differentiation
district_colors <- c(
  "Cheshire East" = "#2563eb",          # Deep blue
  "Cheshire West and Chester" = "#ea580c", # Vibrant amber
  "Allerdale" = "#16a34a",              # Emerald green
  "Carlisle" = "#dc2626",               # Crimson red
  "Copeland" = "#9333ea",               # Purple
  "Eden" = "#0d9488"                    # Teal
)

# Custom theme with background (unchanged)
theme_with_bg <- theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#f8f9fa", color = NA),
    panel.background = element_rect(fill = "#ffffff", color = NA),
    panel.grid.major = element_line(color = "#e9ecef"),
    panel.grid.minor = element_line(color = "#f8f9fa"),
    plot.title = element_text(size = 14, face = "bold", color = "#212529"),
    plot.subtitle = element_text(size = 10, color = "#6c757d"),
    axis.text = element_text(size = 9, color = "#495057"),
    axis.title = element_text(size = 11, color = "#212529"),
    legend.background = element_rect(fill = "#f8f9fa", color = NA),
    plot.margin = margin(15, 15, 15, 15)
  )

# Filter to main districts only (Cheshire and Cumberland areas)
main_districts <- c("Cheshire East", "Cheshire West and Chester", "Allerdale", "Carlisle", "Copeland", "Eden")
broadband_filtered <- broadband_data %>%
  filter(district %in% main_districts)

cat("Filtered to main districts:", nrow(broadband_filtered), "records\n\n")

# 1. BOX PLOT - Average Download Speed by District
cat("1. Creating Box Plot - Download Speed by District...\n")

p1 <- ggplot(broadband_filtered, aes(x = reorder(district, avg_download_speed, FUN = median), 
                                     y = avg_download_speed, fill = district)) +
  geom_boxplot(outlier.shape = 21, outlier.size = 1.5, outlier.alpha = 0.4, 
               outlier.fill = "white", outlier.color = "#495057") +
  scale_y_continuous(labels = label_comma(suffix = " Mbit/s")) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "Average Download Speed Distribution by District",
    subtitle = "Comparing Cheshire and Cumberland districts",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p1)  # Display in RStudio
ggsave("output/charts/broadband/01_boxplot_download_speed_by_district.png", p1, width = 10, height = 6, dpi = 300)
cat("  Saved: 01_boxplot_download_speed_by_district.png\n\n")


# 2. BAR CHART - Average Download Speed by District

cat("2. Creating Bar Chart - Average Download Speed by District...\n")

avg_speed_district <- broadband_filtered %>%
  group_by(district) %>%
  summarise(
    avg_speed = mean(avg_download_speed, na.rm = TRUE),
    max_speed = mean(max_download_speed, na.rm = TRUE),
    postcodes = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_speed))

p2 <- ggplot(avg_speed_district, aes(x = reorder(district, avg_speed), y = avg_speed, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = paste0(round(avg_speed, 1), " Mbit/s")), 
            hjust = -0.1, size = 3.5, fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = label_comma(suffix = " Mbit/s"), expand = expansion(mult = c(0, 0.2))) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "Average Download Speed by District",
    subtitle = "Broadband performance comparison",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p2)  # Display in RStudio
ggsave("output/charts/broadband/02_barchart_avg_speed_by_district.png", p2, width = 10, height = 6, dpi = 300)
cat("  Saved: 2_barchart_avg_speed_by_district.png\n\n")

# 3. GROUPED BAR CHART - Avg & Max Download Speed by District
cat("3. Creating Grouped Bar Chart - Avg & Max Speed by District...\n")

speed_long <- avg_speed_district %>%
  pivot_longer(cols = c(avg_speed, max_speed), names_to = "speed_type", values_to = "speed") %>%
  mutate(speed_type = recode(speed_type, 
                             "avg_speed" = "Average Speed", 
                             "max_speed" = "Maximum Speed"))

# New color scheme for speed types
speed_type_colors <- c("Average Speed" = "#2563eb", "Maximum Speed" = "#16a34a")

p3 <- ggplot(speed_long, aes(x = reorder(district, speed), y = speed, fill = speed_type)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.75, alpha = 0.9) +
  scale_fill_manual(values = speed_type_colors) +
  scale_y_continuous(labels = label_comma(suffix = " Mbit/s")) +
  coord_flip() +
  labs(
    title = "Average vs Maximum Download Speed by District",
    subtitle = "Comparing speed metrics across districts",
    x = "District",
    y = "Download Speed (Mbit/s)",
    fill = "Speed Type"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p3)  # Display in RStudio
ggsave("output/charts/broadband/03_grouped_bar_speed_by_district.png", p3, width = 10, height = 6, dpi = 300)
cat("  Saved: 03_grouped_bar_speed_by_district.png\n\n")


# 4. BAR CHART - Number of Postcodes by District

cat("4. Creating Bar Chart - Postcode Coverage by District...\n")

p4 <- ggplot(avg_speed_district, aes(x = reorder(district, postcodes), y = postcodes, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = format(postcodes, big.mark = ",")), 
            hjust = -0.1, size = 3.5, fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = district_colors) +
  coord_flip() +
  labs(
    title = "Broadband Coverage by District",
    subtitle = "Number of postcodes with broadband data",
    x = "District",
    y = "Number of Postcodes"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p4)  # Display in RStudio
ggsave("output/charts/broadband/04_barchart_coverage_by_district.png", p4, width = 10, height = 6, dpi = 300)
cat("  Saved: 04_barchart_coverage_by_district.png\n\n")


# 5. PIE CHART - District Distribution (Base R with new colors)

cat("5. Creating Pie Chart - District Distribution...\n")

pie_data <- avg_speed_district %>%
  mutate(
    percentage = postcodes / sum(postcodes) * 100,
    label = paste0(district, "\n", round(percentage, 1), "%")
  )

# Match pie colors to district palette order
pie_colors <- c("#2563eb", "#ea580c", "#16a34a", "#dc2626", "#9333ea", "#0d9488")

png("output/charts/broadband/05_pie_district_distribution.png", width = 800, height = 700, res = 120, bg = "#f8f9fa")
par(bg = "#f8f9fa", mar = c(2, 2, 4, 2))
pie(pie_data$postcodes, 
    labels = pie_data$label,
    col = pie_colors,
    main = "Broadband Coverage Distribution by District",
    cex = 0.9,
    cex.main = 1.3,
    border = "#adb5bd")
dev.off()
cat("  Saved: 05_pie_district_distribution.png\n\n")

# Re-display pie chart in RStudio using ggplot2 alternative (optional but recommended)
p5_gg <- ggplot(pie_data, aes(x = "", y = postcodes, fill = district)) +
  geom_col(width = 1, color = "white") +
  coord_polar("y", start = 0) +
  scale_fill_manual(values = district_colors) +
  geom_text(aes(label = paste0(round(percentage, 1), "%")),
            position = position_stack(vjust = 0.5), size = 4, color = "white", fontface = "bold") +
  labs(title = "Broadband Coverage Distribution by District",
       fill = "District") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#f8f9fa", color = NA),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", color = "#212529"),
    legend.position = "bottom"
  )

print(p5_gg)  # Display in RStudio
ggsave("output/charts/broadband/05_pie_district_distribution_gg.png", p5_gg, width = 8, height = 8, dpi = 300)
cat("  Also saved ggplot2 version: 05_pie_district_distribution_gg.png\n\n")

# =============================================================================
# SUMMARY
# =============================================================================
cat("=== Broadband EDA by District Complete! ===\n\n")
cat("Charts saved in 'output/charts/broadband/' folder:\n")
cat("  1. 01_boxplot_download_speed_by_district.png\n")
cat("  2. 02_barchart_avg_speed_by_district.png\n")
cat("  3. 03_grouped_bar_speed_by_district.png\n")
cat("  4. 04_barchart_coverage_by_district.png\n")
cat("  5. 05_pie_district_distribution.png (base R)\n")
cat("  6. 05_pie_district_distribution_gg.png (ggplot2 version)\n")

# Print summary
cat("\n=== Summary Statistics by District ===\n")
avg_speed_district %>% print()


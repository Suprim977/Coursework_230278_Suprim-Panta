# ============================================
# CRIME EDA BY DISTRICT - Using 2022 Data
# ============================================
# Enhanced with modern colors + RStudio display + file saving
# ============================================

library(tidyverse)
library(scales)
library(fmsb)

# Set working directory
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")
# Create charts folder
dir.create("output/charts/crime", showWarnings = FALSE, recursive = TRUE)

# Year selection
selected_year <- 2022
month_name <- "December"

# Load data
crime_rates <- read.csv("cleaned_data/crime/crime_rates_by_district_july2023.csv")
monthly_rates <- read.csv("cleaned_data/crime/monthly_crime_rates_by_county.csv")
population_by_district <- read.csv("cleaned_data/population/population_by_district.csv")

cat("Loaded data for 2022 district-level analysis:\n")
cat("Districts available:\n")
print(unique(crime_rates$district))

# ===== MODERN COLOR PALETTE =====
# Professional, accessible colors (Tableau 10 inspired)
district_colors <- c(
  "Allerdale" = "#1f77b4",          # Blue
  "Carlisle" = "#ff7f0e",           # Orange
  "Copeland" = "#2ca02c",           # Green
  "Eden" = "#d62728",               # Red
  "Cheshire East" = "#9467bd",      # Purple
  "Cheshire West and Chester" = "#8c564b"  # Brown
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

# ============================================
# Chart 1: Bar Chart - Drug Offence Rate by District
# ============================================
cat("\n1. Creating Bar Chart - Drug Offence Rate by District...\n")

drug_data <- crime_rates %>%
  filter(crime_type == "Drugs")

p1 <- ggplot(drug_data, aes(x = reorder(district, crime_rate_per_10k), y = crime_rate_per_10k, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = round(crime_rate_per_10k, 2)), hjust = -0.1, size = 4, color = "#212529", fontface = "bold") +
  scale_fill_manual(values = district_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  coord_flip() +
  labs(
    title = "Drug Offence Rate by District",
    subtitle = paste(month_name, selected_year, "- Rate per 10,000 population"),
    x = "District",
    y = "Drug Offence Rate (per 10,000)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p1)  # Display in RStudio
ggsave("output/charts/crime/01_barchart_drug_offence_by_district.png", p1, width = 10, height = 6, dpi = 300)
cat("  Saved: 01_barchart_drug_offence_by_district.png\n")

# ============================================
# Chart 2: Bar Chart - Violence Rate by District
# ============================================
cat("\n2. Creating Bar Chart - Violence Rate by District...\n")

violence_data <- crime_rates %>%
  filter(crime_type == "Violence and sexual offences")

p2 <- ggplot(violence_data, aes(x = reorder(district, crime_rate_per_10k), y = crime_rate_per_10k, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = round(crime_rate_per_10k, 1)), hjust = -0.1, size = 4, color = "#212529", fontface = "bold") +
  scale_fill_manual(values = district_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  coord_flip() +
  labs(
    title = "Violence and Sexual Offences Rate by District",
    subtitle = paste(month_name, selected_year, "- Rate per 10,000 population"),
    x = "District",
    y = "Crime Rate (per 10,000)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p2)  # Display in RStudio
ggsave("output/charts/crime/02_barchart_violence_by_district.png", p2, width = 10, height = 6, dpi = 300)
cat("  Saved: 02_barchart_violence_by_district.png\n")

# ============================================
# Chart 3: Grouped Bar Chart - Multiple Crime Types by District
# ============================================
cat("\n3. Creating Grouped Bar Chart - Crime Types by District...\n")

key_crimes <- crime_rates %>%
  filter(crime_type %in% c("Burglary", "Vehicle crime", "Shoplifting", "Robbery"))

# Modern crime type colors (Viridis-inspired)
crime_type_colors <- c(
  "Burglary" = "#1f77b4",          # Blue
  "Vehicle crime" = "#2ca02c",     # Green
  "Shoplifting" = "#ff7f0e",       # Orange
  "Robbery" = "#d62728"            # Red
)

p3 <- ggplot(key_crimes, aes(x = district, y = crime_rate_per_10k, fill = crime_type)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8, alpha = 0.9) +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title = "Crime Rates by Type and District",
    subtitle = paste(month_name, selected_year, "- Rate per 10,000 population"),
    x = "District",
    y = "Crime Rate (per 10,000)",
    fill = "Crime Type"
  ) +
  theme_with_bg +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10)
  )

print(p3)  # Display in RStudio
ggsave("output/charts/crime/03_grouped_bar_crime_types_by_district.png", p3, width = 12, height = 7, dpi = 300)
cat("  Saved: 03_grouped_bar_crime_types_by_district.png\n")

# ============================================
# Chart 4: Bar Chart - Total Crime by District
# ============================================
cat("\n4. Creating Bar Chart - Total Crime by District...\n")

total_crime <- crime_rates %>%
  group_by(district) %>%
  summarise(
    total_rate = sum(crime_rate_per_10k),
    .groups = "drop"
  ) %>%
  arrange(desc(total_rate))

p4 <- ggplot(total_crime, aes(x = reorder(district, total_rate), y = total_rate, fill = district)) +
  geom_bar(stat = "identity", width = 0.75, alpha = 0.9) +
  geom_text(aes(label = round(total_rate, 1)), hjust = -0.1, size = 4, color = "#212529", fontface = "bold") +
  scale_fill_manual(values = district_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(
    title = "Total Crime Rate by District",
    subtitle = paste(month_name, selected_year, "- Combined rate per 10,000 population"),
    x = "District",
    y = "Total Crime Rate (per 10,000)"
  ) +
  theme_with_bg +
  theme(legend.position = "none")

print(p4)  # Display in RStudio
ggsave("output/charts/crime/04_barchart_total_crime_by_district.png", p4, width = 10, height = 6, dpi = 300)
cat("  Saved: 04_barchart_total_crime_by_district.png\n")


# Chart 5: Pie Charts - Crime Distribution by District

cat("\n5. Creating Pie Charts - Crime Distribution by District...\n")

# pie colors matching district palette order for consistency
pie_colors <- c("#2563eb", "#ea580c", "#16a34a", "#dc2626", "#9333ea", "#0d9488")

for (dist in unique(crime_rates$district)) {
  cat(paste(" Processing district:", dist, "... "))
  
  dist_data <- crime_rates %>% 
    filter(district == dist) %>% 
    arrange(desc(crime_rate_per_10k)) %>% 
    head(6)
  
  filename <- paste0("output/charts/crime/05_pie_crime_", gsub(" ", "_", dist), ".png")
  
  # Save pie chart with modern colors
  png(filename = filename, width = 800, height = 700, res = 120, bg = "#f8f9fa")
  pie(
    dist_data$crime_rate_per_10k,
    labels = paste0(dist_data$crime_type, "\n", round(dist_data$crime_rate_per_10k, 1)),
    col = pie_colors,
    main = paste("Crime Distribution -", dist),
    cex = 0.8,
    cex.main = 1.3,
    border = "#fadb5b"
  )
  dev.off()
  cat("Saved\n")
}

cat("\nAll pie charts created successfully!\n")

# Chart 6: Line Graph - Crime Trend

cat("\n6. Creating Line Graph - Crime Trend...\n")

monthly_rates_clean <- monthly_rates %>%
  mutate(date = as.Date(date)) %>%
  filter(crime_type == "Violence and sexual offences")

# Modern county colors
county_colors <- c("Cheshire" = "#1f77b4", "Cumberland" = "#2ca02c")

p6 <- ggplot(monthly_rates_clean, aes(x = date, y = crime_rate_per_10k, color = county)) +
  geom_line(linewidth = 1.3, alpha = 0.9) +
  geom_point(size = 2.5, stroke = 1.2, shape = 21, fill = "white") +
  scale_color_manual(values = county_colors) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y") +
  labs(
    title = "Violence and Sexual Offences Trend",
    subtitle = "Monthly rates per 10,000 population",
    x = "Month",
    y = "Crime Rate (per 10,000)",
    color = "County"
  ) +
  theme_with_bg +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9)
  )

print(p6)  # Display in RStudio
ggsave("output/charts/crime/06_line_violence_trend.png", p6, width = 12, height = 6, dpi = 300)
cat("  Saved: 06_line_violence_trend.png\n")

# ============================================
# Summary
# ============================================
cat("\n======================================\n")
cat("All crime charts by district created!\n")
cat("Charts saved in 'output/charts/crime/' folder\n")
cat("======================================\n")

# Print summary
cat("\n=== Crime Summary by District ===\n")
crime_rates %>%
  group_by(district) %>%
  summarise(
    Total_Crime_Types = n(),
    Total_Rate = round(sum(crime_rate_per_10k), 1),
    .groups = "drop"
  ) %>%
  print()
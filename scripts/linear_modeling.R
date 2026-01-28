# ============================================
# Linear Modeling by District - 2022 Data
# ============================================
# Enhanced with modern colors + RStudio display + file saving
# Models: House Price vs Broadband/Crime Data
# ============================================

# Set working directory
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")

# Load required libraries
library(tidyverse)
library(scales)

# Create output directory
dir.create("output/charts/linear_models", showWarnings = FALSE, recursive = TRUE)

# ===== MODERN COLOR PALETTE =====
# Professional, accessible colors (modern palette)
district_colors <- c(
  "Cheshire East" = "#2563eb",          # Deep blue
  "Cheshire West and Chester" = "#ea580c", # Vibrant amber
  "Cheshire West And Chester" = "#ea580c", # Alternate capitalization fallback
  "Cumberland" = "#16a34a",             # Emerald green
  "Allerdale" = "#dc2626",              # Crimson red
  "Carlisle" = "#9333ea",               # Purple
  "Copeland" = "#0d9488",               # Teal
  "Eden" = "#db2777"                    # Pink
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
# STEP 1: Load all cleaned data
# ============================================

cat("Loading data for 2022 analysis...\n")

# House prices
house_prices <- read.csv("cleaned_data/house/house_prices_cleaned.csv")
cat("House prices loaded:", nrow(house_prices), "records\n")

# Broadband data
broadband <- read.csv("cleaned_data/broadband/broadband_performance_cleaned.csv")
cat("Broadband loaded:", nrow(broadband), "records\n")

# Crime data by district
crime_rates <- read.csv("cleaned_data/crime/crime_rates_by_district_july2023.csv")
cat("Crime rates loaded:", nrow(crime_rates), "records\n")

# ============================================
# STEP 2: Prepare District-Level Aggregated Data
# ============================================

cat("\n=== Preparing district-level aggregated data (2022) ===\n")

# Aggregate house prices by district (2022) - Standardize names
house_by_district <- house_prices %>%
  filter(year == 2022) %>%
  mutate(district = case_when(
    district == "Cheshire West And Chester" ~ "Cheshire West and Chester",
    TRUE ~ district
  )) %>%
  group_by(district) %>%
  summarise(
    avg_house_price = mean(price, na.rm = TRUE),
    median_house_price = median(price, na.rm = TRUE),
    n_transactions = n(),
    .groups = "drop"
  )

cat("House prices by district:\n")
print(house_by_district)

# Aggregate broadband by district
# Note: Map Cumberland sub-districts (Allerdale, Carlisle, Copeland, Eden) to "Cumberland"
broadband_by_district <- broadband %>%
  filter(district %in% c("Cheshire East", "Cheshire West and Chester", "Allerdale", "Carlisle", "Copeland", "Eden")) %>%
  mutate(mapped_district = case_when(
    district %in% c("Allerdale", "Carlisle", "Copeland", "Eden") ~ "Cumberland",
    TRUE ~ district
  )) %>%
  group_by(mapped_district) %>%
  summarise(
    avg_download_speed = mean(avg_download_speed, na.rm = TRUE),
    max_download_speed = mean(max_download_speed, na.rm = TRUE),
    n_postcodes = n(),
    .groups = "drop"
  ) %>%
  rename(district = mapped_district)

cat("\nBroadband by district (mapped):\n")
print(broadband_by_district)

# Aggregate crime by district (total crime rate)
# Note: Map Cumberland sub-districts to "Cumberland"
crime_by_district <- crime_rates %>%
  mutate(mapped_district = case_when(
    district %in% c("Allerdale", "Carlisle", "Copeland", "Eden") ~ "Cumberland",
    TRUE ~ district
  )) %>%
  group_by(mapped_district) %>%
  summarise(
    total_crime_rate = sum(crime_rate_per_10k, na.rm = TRUE) / n_distinct(district),
    drug_offence_rate = mean(crime_rate_per_10k[crime_type == "Drugs"], na.rm = TRUE),
    violence_rate = mean(crime_rate_per_10k[crime_type == "Violence and sexual offences"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(district = mapped_district)

cat("\nCrime by district (mapped):\n")
print(crime_by_district)

# ============================================
# STEP 3: Merge all data into modeling dataset
# ============================================

cat("\n=== Merging datasets by district ===\n")

# Merge all data
model_data <- house_by_district %>%
  inner_join(broadband_by_district, by = "district") %>%
  inner_join(crime_by_district, by = "district")

cat("Merged dataset created:", nrow(model_data), "districts\n")
print(model_data)

# Check if we have enough data points for modeling
if(nrow(model_data) < 3) {
  cat("\n⚠️ WARNING: Only", nrow(model_data), "districts matched. Linear models may not be statistically meaningful.\n")
  cat("This is due to different district naming conventions in the datasets.\n")
}

# Save merged data
write.csv(model_data, "cleaned_data/modeling_data.csv", row.names = FALSE)
cat("Modeling data saved to: cleaned_data/modeling_data.csv\n")


# MODEL 1: House Price vs Download Speed by District

cat("\n", rep("=", 50), "\n")
cat("MODEL 1: House Price vs Download Speed (by District)\n")
cat(rep("=", 50), "\n")

model1 <- lm(avg_house_price ~ avg_download_speed, data = model_data)
summary_model1 <- summary(model1)
print(summary_model1)

# Save Model 1 visualization
p1 <- ggplot(model_data, aes(x = avg_download_speed, y = avg_house_price)) +
  geom_point(aes(color = district, fill = district), 
             size = 4, alpha = 0.9, shape = 21, stroke = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "#495057", linetype = "dashed", 
              fill = "#dee2e6", linewidth = 1.2) +
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, size = 3.5, 
            fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = comma_format(prefix = "£")) +
  scale_color_manual(values = district_colors) +
  scale_fill_manual(values = district_colors) +
  labs(
    title = "Model 1: House Price vs Download Speed by District",
    subtitle = paste0("R² = ", round(summary_model1$r.squared, 4), 
                      " | Districts: ", nrow(model_data)),
    x = "Average Download Speed (Mbps)",
    y = "Average House Price (£)",
    color = "District",
    fill = "District"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p1)  # Display in RStudio
ggsave("output/charts/linear_models/01_model_price_vs_download_by_district.png", p1, width = 10, height = 7, dpi = 300)
cat("Chart saved: 01_model_price_vs_download_by_district.png\n")

# MODEL 2: House Price vs Crime Rate by District

cat("\n", rep("=", 50), "\n")
cat("MODEL 2: House Price vs Total Crime Rate (by District)\n")
cat(rep("=", 50), "\n")

model2 <- lm(avg_house_price ~ total_crime_rate, data = model_data)
summary_model2 <- summary(model2)
print(summary_model2)

# Save Model 2 visualization
p2 <- ggplot(model_data, aes(x = total_crime_rate, y = avg_house_price)) +
  geom_point(aes(color = district, fill = district), 
             size = 4, alpha = 0.9, shape = 21, stroke = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "#495057", linetype = "dashed", 
              fill = "#dee2e6", linewidth = 1.2) +
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, size = 3.5, 
            fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = comma_format(prefix = "£")) +
  scale_color_manual(values = district_colors) +
  scale_fill_manual(values = district_colors) +
  labs(
    title = "Model 2: House Price vs Total Crime Rate by District",
    subtitle = paste0("R² = ", round(summary_model2$r.squared, 4),
                      " | Districts: ", nrow(model_data)),
    x = "Total Crime Rate (per 10,000 population)",
    y = "Average House Price (£)",
    color = "District",
    fill = "District"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p2)  # Display in RStudio
ggsave("output/charts/linear_models/02_model_price_vs_crime_by_district.png", p2, width = 10, height = 7, dpi = 300)
cat("Chart saved: 02_model_price_vs_crime_by_district.png\n")

# MODEL 3: House Price vs Violence Rate

cat("\n", rep("=", 50), "\n")
cat("MODEL 3: House Price vs Violence Rate (by District)\n")
cat(rep("=", 50), "\n")

model3 <- lm(avg_house_price ~ violence_rate, data = model_data)
summary_model3 <- summary(model3)
print(summary_model3)

# Save Model 3 visualization
p3 <- ggplot(model_data, aes(x = violence_rate, y = avg_house_price)) +
  geom_point(aes(color = district, fill = district), 
             size = 4, alpha = 0.9, shape = 21, stroke = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "#495057", linetype = "dashed", 
              fill = "#dee2e6", linewidth = 1.2) +
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, size = 3.5, 
            fontface = "bold", color = "#212529") +
  scale_y_continuous(labels = comma_format(prefix = "£")) +
  scale_color_manual(values = district_colors) +
  scale_fill_manual(values = district_colors) +
  labs(
    title = "Model 3: House Price vs Violence Rate by District",
    subtitle = paste0("R² = ", round(summary_model3$r.squared, 4),
                      " | Districts: ", nrow(model_data)),
    x = "Violence Rate (per 10,000 population)",
    y = "Average House Price (£)",
    color = "District",
    fill = "District"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p3)  # Display in RStudio
ggsave("output/charts/linear_models/03_model_price_vs_violence_by_district.png", p3, width = 10, height = 7, dpi = 300)
cat("Chart saved: 03_model_price_vs_violence_by_district.png\n")

# MODEL 4: Multivariate Model (only if sufficient data)

cat("\n", rep("=", 50), "\n")
cat("MODEL 4: Multivariate Linear Model (by District)\n")
cat("DV: House Price | IVs: Download Speed, Crime Rate\n")
cat(rep("=", 50), "\n")

if(nrow(model_data) >= 4) {
  model4 <- lm(avg_house_price ~ avg_download_speed + total_crime_rate, data = model_data)
  summary_model4 <- summary(model4)
  print(summary_model4)
  
  # Add predicted values
  model_data$predicted_price <- predict(model4)
} else {
  # Simple model with single predictor if not enough data
  cat("Insufficient data for multivariate model. Using single predictor (download speed).\n")
  model4 <- model1
  summary_model4 <- summary_model1
  model_data$predicted_price <- predict(model4)
}

# Save Model 4 - Predicted vs Actual
p4 <- ggplot(model_data, aes(x = predicted_price, y = avg_house_price)) +
  geom_point(aes(color = district, fill = district), 
             size = 4, alpha = 0.9, shape = 21, stroke = 1.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "#dc3545", linewidth = 1.3) +
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, size = 3.5, 
            fontface = "bold", color = "#212529") +
  scale_x_continuous(labels = comma_format(prefix = "£")) +
  scale_y_continuous(labels = comma_format(prefix = "£")) +
  scale_color_manual(values = district_colors) +
  scale_fill_manual(values = district_colors) +
  labs(
    title = "Model 4: Predicted vs Actual House Price",
    subtitle = paste0("R² = ", round(summary_model4$r.squared, 4), 
                      " | Districts: ", nrow(model_data)),
    x = "Predicted House Price (£)",
    y = "Actual House Price (£)",
    color = "District",
    fill = "District"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p4)  # Display in RStudio
ggsave("output/charts/linear_models/04_model_predicted_vs_actual_by_district.png", p4, width = 10, height = 7, dpi = 300)
cat("Chart saved: 04_model_predicted_vs_actual_by_district.png\n")


# MODEL 5: Residuals Plot

cat("\n=== Creating Residuals Plot ===\n")

model_data$residuals <- residuals(model4)

p5 <- ggplot(model_data, aes(x = predicted_price, y = residuals)) +
  geom_point(aes(color = district, fill = district), 
             size = 4, alpha = 0.9, shape = 21, stroke = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#dc3545", linewidth = 1.3) +
  geom_text(aes(label = district), vjust = -1.2, hjust = 0.5, size = 3.5, 
            fontface = "bold", color = "#212529") +
  scale_x_continuous(labels = comma_format(prefix = "£")) +
  scale_y_continuous(labels = comma_format(prefix = "£")) +
  scale_color_manual(values = district_colors) +
  scale_fill_manual(values = district_colors) +
  labs(
    title = "Model Residuals Analysis",
    subtitle = "Residuals vs Predicted Values (checking for patterns)",
    x = "Predicted House Price (£)",
    y = "Residuals (£)",
    color = "District",
    fill = "District"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p5)  # Display in RStudio
ggsave("output/charts/linear_models/05_model_residuals_by_district.png", p5, width = 10, height = 7, dpi = 300)
cat("Chart saved: 05_model_residuals_by_district.png\n")


# MODEL 6: Coefficient Comparison Bar Chart


cat("\n=== Creating Coefficient Comparison Chart ===\n")

# Extract R-squared for comparison
coef_data <- data.frame(
  Model = c("Download Speed", "Total Crime", "Violence Rate"),
  R_squared = c(summary_model1$r.squared, summary_model2$r.squared, summary_model3$r.squared)
)

# Modern model comparison colors
model_colors <- c("Download Speed" = "#2563eb", "Total Crime" = "#16a34a", "Violence Rate" = "#dc2626")

p6 <- ggplot(coef_data, aes(x = reorder(Model, R_squared), y = R_squared, fill = Model)) +
  geom_bar(stat = "identity", width = 0.65, alpha = 0.9) +
  geom_text(aes(label = paste0("R² = ", round(R_squared, 4))), 
            hjust = -0.1, size = 4.5, fontface = "bold", color = "#212529") +
  scale_fill_manual(values = model_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25)), labels = percent_format(accuracy = 1)) +
  coord_flip() +
  labs(
    title = "Model Comparison: Explanatory Power (R²)",
    subtitle = paste0("Variance explained by different predictors (n=", nrow(model_data), " districts)"),
    x = "Predictor Variable",
    y = "R² (Variance Explained)",
    fill = "Predictor"
  ) +
  theme_with_bg +
  theme(legend.position = "bottom", legend.title = element_text(face = "bold"))

print(p6)  # Display in RStudio
ggsave("output/charts/linear_models/06_model_comparison_r_squared.png", p6, width = 10, height = 5, dpi = 300)
cat("Chart saved: 06_model_comparison_r_squared.png\n")

# ============================================
# INTERPRETATION SUMMARY
# ============================================

cat("\n", rep("=", 60), "\n")
cat("INTERPRETATION SUMMARY - District Level Analysis (2022)\n")
cat(rep("=", 60), "\n")
cat("\nNumber of districts in model:", nrow(model_data), "\n")
cat("Districts:", paste(model_data$district, collapse = ", "), "\n")

cat("\n--- MODEL 1: House Price vs Download Speed ---\n")
cat("R-squared:", round(summary_model1$r.squared, 4), "\n")
cat("Coefficient:", round(coef(model1)[2], 2), "£ per Mbps\n")

cat("\n--- MODEL 2: House Price vs Total Crime Rate ---\n")
cat("R-squared:", round(summary_model2$r.squared, 4), "\n")
cat("Coefficient:", round(coef(model2)[2], 2), "£ per crime unit\n")

cat("\n--- MODEL 3: House Price vs Violence Rate ---\n")
cat("R-squared:", round(summary_model3$r.squared, 4), "\n")
cat("Coefficient:", round(coef(model3)[2], 2), "£ per violence unit\n")

cat("\n--- MODEL 4: Combined Model ---\n")
cat("R-squared:", round(summary_model4$r.squared, 4), "\n")
if(nrow(model_data) >= 4) {
  cat("Download Speed Coef:", round(coef(model4)["avg_download_speed"], 2), "£ per Mbps\n")
  cat("Crime Rate Coef:", round(coef(model4)["total_crime_rate"], 2), "£ per crime unit\n")
}

cat("\n", rep("=", 60), "\n")
cat("All linear models completed successfully!\n")
cat("Charts saved in output/charts/linear_models/ folder\n")
cat(rep("=", 60), "\n")


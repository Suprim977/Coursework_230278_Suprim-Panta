
library(tidyverse)
library(lubridate)


# 1. Load provided data

population <- read.csv("cleaned_data/population/population_cleaned.csv")
lsoa_mapping <- read.csv("cleaned_data/population/postcode_lsoa_mapping.csv")
crime <- read.csv("cleaned_data/crime/crime_data_cleaned.csv")

cat("Data loaded:\n")
cat("- Population records:", nrow(population), "\n")
cat("- LSOA mapping records:", nrow(lsoa_mapping), "\n")
cat("- Crime records:", nrow(crime), "\n")


# 2. Calculate district populations from PROVIDED data


# Districts in our counties (from the LSOA mapping)
relevant_districts <- c("Cheshire East", "Cheshire West and Chester",
                        "Carlisle", "Eden", "Allerdale", "Copeland")

# Extract postcode district from full postcodes in LSOA mapping
lsoa_with_district <- lsoa_mapping %>%
  filter(district %in% relevant_districts) %>%
  mutate(postcode_district = str_extract(postcode, "^[A-Z]+[0-9]+")) %>%
  distinct(district, county, postcode_district)

# Join with population data to get populations by postcode district
population_by_district <- lsoa_with_district %>%
  inner_join(population, by = "postcode_district") %>%
  group_by(district, county) %>%
  summarise(
    population_2023 = sum(population_2023, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n--- District Populations from PROVIDED data ---\n")
print(population_by_district)

# Calculate county populations
county_populations <- population_by_district %>%
  group_by(county) %>%
  summarise(
    total_population = sum(population_2023),
    .groups = "drop"
  )

cat("\n--- County Populations from PROVIDED data ---\n")
print(county_populations)

# Save population files
dir.create("cleaned_data/population", showWarnings = FALSE, recursive = TRUE)
write.csv(population_by_district, "cleaned_data/population/population_by_district.csv", row.names = FALSE)
write.csv(county_populations, "cleaned_data/population/county_populations.csv", row.names = FALSE)


# 3. Add population to crime data


# Crime data already has 'district' column, so join directly
crime_with_pop <- crime %>%
  left_join(population_by_district %>% select(district, population_2023), by = "district") %>%
  filter(!is.na(population_2023))

cat("\nCrime records with population:", nrow(crime_with_pop), "\n")


# 4. Calculate crime rates for July 2023 (per 10,000 population)

crime_july2023 <- crime_with_pop %>%
  filter(year == 2023, month_num == 7)

crime_rates_by_district <- crime_july2023 %>%
  group_by(district, county, population_2023, crime_type) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  mutate(
    crime_rate_per_10k = (crime_count / population_2023) * 10000
  )

cat("\n--- Crime Rates by District (July 2023) from PROVIDED data ---\n")
print(crime_rates_by_district %>% 
        filter(crime_type %in% c("Drugs", "Vehicle crime", "Robbery")) %>%
        arrange(county, district, crime_type))

# Save crime rates
dir.create("cleaned_data/crime", showWarnings = FALSE, recursive = TRUE)
write.csv(crime_rates_by_district, "cleaned_data/crime/crime_rates_by_district_july2023.csv", row.names = FALSE)


# 5. Monthly crime rates by county (for trend analysis)

monthly_crime_by_county <- crime_with_pop %>%
  group_by(county, year, month_num, crime_type) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  left_join(county_populations, by = "county") %>%
  mutate(
    crime_rate_per_10k = (crime_count / total_population) * 10000,
    date = ymd(paste(year, month_num, "01", sep = "-"))
  )

write.csv(monthly_crime_by_county, "cleaned_data/crime/monthly_crime_rates_by_county.csv", row.names = FALSE)

cat("\n--- Monthly Crime Rates saved ---\n")
cat("\nAll data merged using ONLY PROVIDED data!\n")
cat("\nFiles created:\n")
cat("- cleaned_data/population/population_by_district.csv\n")
cat("- cleaned_data/population/county_populations.csv\n")
cat("- cleaned_data/crime/crime_rates_by_district_july2023.csv\n")
cat("- cleaned_data/crime/monthly_crime_rates_by_county.csv\n")


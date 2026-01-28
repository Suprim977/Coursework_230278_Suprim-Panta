library(tidyverse)
library(lubridate)

# Set working directory (parent of scripts folder)
setwd("C:/Users/acer/Desktop/Coursework_230278_Suprim")

# Create output directories if they don't exist
dir.create("cleaned_data/house", showWarnings = FALSE, recursive = TRUE)
dir.create("cleaned_data/crime", showWarnings = FALSE, recursive = TRUE)
dir.create("cleaned_data/broadband", showWarnings = FALSE, recursive = TRUE)
dir.create("cleaned_data/population", showWarnings = FALSE, recursive = TRUE)

cat("=== Starting Data Cleaning Process ===\n\n")


# 1. CLEAN HOUSE PRICE DATA

cat("1. Cleaning House Price Data...\n")

# UK Land Registry Price Paid Data columns (no header in raw file)
house_columns <- c(
  "transaction_id", "price", "date_of_transfer", "postcode", 
  "property_type", "old_new", "duration", "paon", "saon", 
  "street", "locality", "town", "district", "county", 
  "ppd_category", "record_status"
)

# Property type mapping
property_type_map <- c(
  "D" = "Detached",
  "S" = "Semi-Detached", 
  "T" = "Terraced",
  "F" = "Flat/Maisonette",
  "O" = "Other"
)

# Duration mapping
duration_map <- c(
  "F" = "Freehold",
  "L" = "Leasehold"
)

# Old/New mapping
old_new_map <- c(
  "Y" = "New Build",
  "N" = "Established"
)

# Counties to filter (including variations)
target_counties <- c(
  "CHESHIRE", "CHESHIRE EAST", "CHESHIRE WEST AND CHESTER",
  "CUMBERLAND"
)

# Function to clean house data for a specific year
clean_house_data <- function(year) {
  file_path <- paste0("raw_data/house/", year, "/pp-", year, ".csv")
  
  if (!file.exists(file_path)) {
    cat(paste("  - File not found:", file_path, "\n"))
    return(NULL)
  }
  
  cat(paste("  - Processing year:", year, "\n"))
  
  # Read data
  df <- read_csv(file_path, col_names = house_columns, show_col_types = FALSE)
  
  # Filter for target counties
  df_filtered <- df %>%
    filter(toupper(county) %in% target_counties)
  
  # Clean and transform data
  df_cleaned <- df_filtered %>%
    mutate(
      # Remove curly braces from transaction_id
      transaction_id = gsub("[{}]", "", transaction_id),
      
      # Convert price to numeric
      price = as.numeric(price),
      
      # Parse and format date
      date_of_transfer = as.Date(date_of_transfer),
      year = year(date_of_transfer),
      month = month(date_of_transfer),
      
      # Clean postcode (uppercase, trim whitespace)
      postcode = str_trim(toupper(postcode)),
      
      # Extract postcode district (outward code)
      postcode_district = str_extract(postcode, "^[A-Z]{1,2}[0-9]{1,2}[A-Z]?"),
      
      # Map property type
      property_type_desc = recode(property_type, !!!property_type_map, .default = "Unknown"),
      
      # Map duration
      duration_desc = recode(duration, !!!duration_map, .default = "Unknown"),
      
      # Map old/new
      old_new_desc = recode(old_new, !!!old_new_map, .default = "Unknown"),
      
      # Clean text fields
      town = str_to_title(str_trim(town)),
      district = str_to_title(str_trim(district)),
      county = str_to_title(str_trim(county)),
      street = str_to_title(str_trim(street)),
      locality = str_to_title(str_trim(locality)),
      
      # Standardize county names for Cheshire
      county_standardized = case_when(
        grepl("CHESHIRE", toupper(county)) ~ "Cheshire",
        grepl("CUMBERLAND", toupper(county)) ~ "Cumberland",
        TRUE ~ county
      )
    ) %>%
    # Remove rows with missing essential data
    filter(
      !is.na(price),
      price > 0,
      !is.na(postcode),
      !is.na(date_of_transfer)
    ) %>%
    # Remove outliers (prices below 10k or above 10 million)
    filter(price >= 10000 & price <= 10000000) %>%
    # Select and reorder columns
    select(
      transaction_id, price, date_of_transfer, year, month,
      postcode, postcode_district, property_type, property_type_desc,
      old_new, old_new_desc, duration, duration_desc,
      paon, saon, street, locality, town, district, 
      county, county_standardized, ppd_category, record_status
    )
  
  cat(paste("    Rows after cleaning:", nrow(df_cleaned), "\n"))
  
  return(df_cleaned)
}

# Clean house data for all years
years <- c(2021, 2022, 2023, 2024)
house_data_all <- map_dfr(years, clean_house_data)

# Save cleaned house data
write_csv(house_data_all, "cleaned_data/house/house_prices_cleaned.csv")
cat(paste("  Total house records cleaned:", nrow(house_data_all), "\n\n"))



# 2. CLEAN CRIME DATA
cat("2. Cleaning Crime Data...\n")

# Function to clean crime data
clean_crime_data <- function() {
  # Get all crime CSV files
  crime_files <- list.files(
    path = "raw_data/crime",
    pattern = "*.csv",
    recursive = TRUE,
    full.names = TRUE
  )
  
  cat(paste("  - Found", length(crime_files), "crime files\n"))
  
  # Read and combine all crime files
  crime_data <- map_dfr(crime_files, function(file) {
    df <- read_csv(file, show_col_types = FALSE)
    
    # Determine county from filename
    if (grepl("cheshire", tolower(file))) {
      df$county <- "Cheshire"
    } else if (grepl("cumbria|cumberland", tolower(file))) {
      df$county <- "Cumberland"
    } else {
      df$county <- "Unknown"
    }
    
    return(df)
  })
  
  # Clean crime data
  crime_cleaned <- crime_data %>%
    # Rename columns for consistency
    rename(
      crime_id = `Crime ID`,
      month = Month,
      reported_by = `Reported by`,
      falls_within = `Falls within`,
      longitude = Longitude,
      latitude = Latitude,
      location = Location,
      lsoa_code = `LSOA code`,
      lsoa_name = `LSOA name`,
      crime_type = `Crime type`,
      last_outcome = `Last outcome category`,
      context = Context
    ) %>%
    mutate(
      # Parse month to date
      month_date = as.Date(paste0(month, "-01")),
      year = year(month_date),
      month_num = month(month_date),
      
      # Clean location text
      location = str_trim(location),
      
      # Clean LSOA name
      lsoa_name = str_trim(lsoa_name),
      
      # Extract district from LSOA name (first part before the number)
      district = str_extract(lsoa_name, "^[A-Za-z ]+"),
      district = str_trim(district),
      
      # Clean crime type
      crime_type = str_trim(crime_type),
      
      # Create crime category for grouping
      crime_category = case_when(
        crime_type == "Anti-social behaviour" ~ "Anti-social behaviour",
        crime_type == "Drugs" ~ "Drugs",
        crime_type == "Robbery" ~ "Robbery",
        crime_type == "Vehicle crime" ~ "Vehicle crime",
        crime_type == "Burglary" ~ "Burglary",
        crime_type == "Theft from the person" ~ "Theft",
        crime_type == "Bicycle theft" ~ "Theft",
        crime_type == "Shoplifting" ~ "Theft",
        crime_type == "Other theft" ~ "Theft",
        crime_type == "Violence and sexual offences" ~ "Violent crime",
        crime_type == "Criminal damage and arson" ~ "Criminal damage",
        crime_type == "Public order" ~ "Public order",
        crime_type == "Possession of weapons" ~ "Weapons",
        crime_type == "Other crime" ~ "Other",
        TRUE ~ "Other"
      ),
      
      # Clean coordinates
      longitude = as.numeric(longitude),
      latitude = as.numeric(latitude)
    ) %>%
    # Remove rows with missing essential data
    filter(
      !is.na(crime_type),
      !is.na(lsoa_code),
      !is.na(month_date)
    ) %>%
    # Select and reorder columns
    select(
      crime_id, month, month_date, year, month_num,
      county, reported_by, falls_within,
      longitude, latitude, location,
      lsoa_code, lsoa_name, district,
      crime_type, crime_category, last_outcome
    )
  
  return(crime_cleaned)
}

crime_data_cleaned <- clean_crime_data()

# Save cleaned crime data
write_csv(crime_data_cleaned, "cleaned_data/crime/crime_data_cleaned.csv")
cat(paste("  Total crime records cleaned:", nrow(crime_data_cleaned), "\n\n"))



# 3. CLEAN BROADBAND DATA

cat("3. Cleaning Broadband Data...\n")

# Read postcode to LSOA mapping for county identification
postcode_lsoa <- read_csv(
  "raw_data/population_lsoa/postcode_to_lsoa.csv",
  show_col_types = FALSE
)

# Clean postcode mapping
postcode_lsoa_clean <- postcode_lsoa %>%
  select(
    postcode = pcds,
    lsoa_code = lsoa11cd,
    lsoa_name = lsoa11nm,
    district = ladnm
  ) %>%
  mutate(
    postcode = gsub(" ", "", toupper(postcode)),
    # Identify county from district/lsoa_name
    county = case_when(
      grepl("Cheshire|Chester|Crewe|Macclesfield|Congleton|Ellesmere|Halton|Warrington", 
            district, ignore.case = TRUE) ~ "Cheshire",
      grepl("Cumberland|Cumbria|Carlisle|Allerdale|Barrow|Copeland|Eden|South Lakeland", 
            district, ignore.case = TRUE) ~ "Cumberland",
      grepl("Cheshire", lsoa_name, ignore.case = TRUE) ~ "Cheshire",
      grepl("Cumberland|Cumbria|Carlisle|Barrow|Eden|Copeland|Allerdale|South Lakeland", 
            lsoa_name, ignore.case = TRUE) ~ "Cumberland",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(county))

# Get unique postcodes for target counties
target_postcodes <- unique(postcode_lsoa_clean$postcode)

# Clean broadband performance data
cat("  - Cleaning broadband performance data...\n")
broadband_perf <- read_csv(
  "raw_data/broadband/201805_fixed_pc_performance_r03.csv",
  show_col_types = FALSE
)

broadband_perf_cleaned <- broadband_perf %>%
  # Clean postcode for joining
  mutate(postcode_clean = gsub(" ", "", toupper(postcode))) %>%
  # Filter for target counties
  filter(postcode_clean %in% target_postcodes) %>%
  # Join to get county and district info
  left_join(
    postcode_lsoa_clean %>% select(postcode, county, district, lsoa_code, lsoa_name),
    by = c("postcode_clean" = "postcode")
  ) %>%
  # Select and rename relevant columns
  select(
    postcode = postcode_space,
    postcode_area = `postcode area`,
    county, district, lsoa_code, lsoa_name,
    median_download_speed = `Median download speed (Mbit/s)`,
    avg_download_speed = `Average download speed (Mbit/s)`,
    min_download_speed = `Minimum download speed (Mbit/s)`,
    max_download_speed = `Maximum download speed (Mbit/s)`,
    median_upload_speed = `Median upload speed (Mbit/s)`,
    avg_upload_speed = `Average upload speed (Mbit/s)`,
    min_upload_speed = `Minimum upload speed (Mbit/s)`,
    max_upload_speed = `Maximum upload speed (Mbit/s)`,
    avg_data_usage_gb = `Average data usage (GB)`
  ) %>%
  # Convert to numeric and handle NAs
  mutate(across(
    c(median_download_speed, avg_download_speed, min_download_speed, max_download_speed,
      median_upload_speed, avg_upload_speed, min_upload_speed, max_upload_speed,
      avg_data_usage_gb),
    as.numeric
  )) %>%
  # Remove rows with missing county
  filter(!is.na(county))

# Clean broadband coverage data
cat("  - Cleaning broadband coverage data...\n")
broadband_cov <- read_csv(
  "raw_data/broadband/201809_fixed_pc_coverage_r01.csv",
  show_col_types = FALSE
)

broadband_cov_cleaned <- broadband_cov %>%
  # Clean postcode for joining
  mutate(postcode_clean = gsub(" ", "", toupper(postcode))) %>%
  # Filter for target counties
  filter(postcode_clean %in% target_postcodes) %>%
  # Join to get county and district info
  left_join(
    postcode_lsoa_clean %>% select(postcode, county, district, lsoa_code, lsoa_name),
    by = c("postcode_clean" = "postcode")
  ) %>%
  # Select and rename relevant columns
  select(
    postcode,
    postcode_area = pca,
    county, district, lsoa_code, lsoa_name,
    all_premises = `All Premises`,
    matched_premises = `All Matched Premises`,
    sfbb_availability_pct = `SFBB availability (% premises)`,
    ufbb_availability_pct = `UFBB availability (% premises)`,
    fttp_availability_pct = `FTTP availability (% premises)`,
    unable_2mbps_pct = `% of premises unable to receive 2Mbit/s`,
    unable_5mbps_pct = `% of premises unable to receive 5Mbit/s`,
    unable_10mbps_pct = `% of premises unable to receive 10Mbit/s`,
    unable_30mbps_pct = `% of premises unable to receive 30Mbit/s`,
    nga_availability_pct = `% of premises able to receive NGA`
  ) %>%
  # Remove rows with missing county
  filter(!is.na(county))

# Save cleaned broadband data
write_csv(broadband_perf_cleaned, "cleaned_data/broadband/broadband_performance_cleaned.csv")
write_csv(broadband_cov_cleaned, "cleaned_data/broadband/broadband_coverage_cleaned.csv")

cat(paste("  Broadband performance records:", nrow(broadband_perf_cleaned), "\n"))
cat(paste("  Broadband coverage records:", nrow(broadband_cov_cleaned), "\n\n"))


# 4. CLEAN POPULATION DATA

cat("4. Cleaning Population Data...\n")

# Clean population data
population <- read_csv(
  "raw_data/population/population.csv",
  show_col_types = FALSE
)

population_cleaned <- population %>%
  rename(
    postcode_district = Postcode,
    population_2011 = Population_2011,
    population_2022 = Population_2022,
    population_2023 = Population_2023,
    population_2024 = Population_2024
  ) %>%
  mutate(
    # Clean postcode district
    postcode_district = gsub(" ", "", str_trim(postcode_district)),
    # Calculate population growth
    population_change_2011_2024 = population_2024 - population_2011,
    population_growth_pct = round((population_2024 - population_2011) / population_2011 * 100, 2)
  ) %>%
  filter(
    !is.na(population_2024),
    population_2024 > 0
  )

# Save cleaned population data
write_csv(population_cleaned, "cleaned_data/population/population_cleaned.csv")
cat(paste("  Population records cleaned:", nrow(population_cleaned), "\n\n"))



# 5. CLEAN POSTCODE TO LSOA MAPPING

cat("5. Cleaning Postcode to LSOA Mapping...\n")

# Save the cleaned postcode-LSOA mapping (filtered for target counties)
write_csv(postcode_lsoa_clean, "cleaned_data/population/postcode_lsoa_mapping.csv")
cat(paste("  Postcode-LSOA mappings for target counties:", nrow(postcode_lsoa_clean), "\n\n"))



# 6. CREATE SUMMARY STATISTICS

cat("6. Creating Summary Statistics...\n")

# House price summary by county and year
house_summary <- house_data_all %>%
  group_by(county_standardized, year) %>%
  summarise(
    total_transactions = n(),
    mean_price = round(mean(price), 2),
    median_price = median(price),
    min_price = min(price),
    max_price = max(price),
    sd_price = round(sd(price), 2),
    .groups = "drop"
  )

# Crime summary by county, year, and crime type
crime_summary <- crime_data_cleaned %>%
  group_by(county, year, crime_type) %>%
  summarise(
    total_crimes = n(),
    .groups = "drop"
  )

# Broadband summary by county
broadband_summary <- broadband_perf_cleaned %>%
  group_by(county, district) %>%
  summarise(
    postcodes_count = n(),
    mean_download_speed = round(mean(avg_download_speed, na.rm = TRUE), 2),
    median_download_speed = round(median(median_download_speed, na.rm = TRUE), 2),
    max_download_speed = round(max(max_download_speed, na.rm = TRUE), 2),
    mean_upload_speed = round(mean(avg_upload_speed, na.rm = TRUE), 2),
    .groups = "drop"
  )

# Save summaries
write_csv(house_summary, "cleaned_data/house/house_price_summary.csv")
write_csv(crime_summary, "cleaned_data/crime/crime_summary.csv")
write_csv(broadband_summary, "cleaned_data/broadband/broadband_summary.csv")

cat("  Summaries saved!\n\n")



# CLEANING COMPLETE

cat("=== Data Cleaning Complete! ===\n\n")
cat("Output files created in 'cleaned_data' folder:\n")
cat("  - house/house_prices_cleaned.csv\n")
cat("  - house/house_price_summary.csv\n")
cat("  - crime/crime_data_cleaned.csv\n")
cat("  - crime/crime_summary.csv\n")
cat("  - broadband/broadband_performance_cleaned.csv\n")
cat("  - broadband/broadband_coverage_cleaned.csv\n")
cat("  - broadband/broadband_summary.csv\n")
cat("  - population/population_cleaned.csv\n")
cat("  - population/postcode_lsoa_mapping.csv\n")


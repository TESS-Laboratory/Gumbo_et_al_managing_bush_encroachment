
library(tidyverse)
library(stringi)
library(dataMaid)


# Loading dataset

WC <- read_csv("data/raw/March2026/WOODYP2426OG.csv")

# ----------------------------
# QUALITY CHECK (QC)
# ----------------------------

cat("---- BASIC STRUCTURE ----\n")
str(WC)
summary(WC)

cat("\n---- HEAD OF DATA ----\n")
print(head(WC))

# Checking for missing values
cat("\n---- MISSING VALUES ----\n")
print(colSums(is.na(WC)))

# Checking for duplicate rows
cat("\n---- DUPLICATES ----\n")
duplicated_rows <- WC[duplicated(WC), ]
cat("Number of duplicated rows: ", nrow(duplicated_rows), "\n")

# Data types of each column
cat("\n---- DATA TYPES ----\n")
print(sapply(WC, class))

# Range and summary of numeric variables
cat("\n---- HEIGHT SUMMARY ----\n")
print(summary(WC$`Max_height(m)`))

cat("\n---- Fencing ----\n")
print(summary(WC$Fenced))

# Unique values for categorical variables
cat("\n---- UNIQUE TREATMENTS ----\n")
print(unique(WC$Treatment))

cat("\n---- UNIQUE SPECIES ----\n")
print(length(unique(WC$Species_name)))
print(head(unique(WC$Species_name), 50))  # show first 10 species



####### ----------------------------########################################
# QUALITY ASSURANCE (QA)
# ----------------------------

# Cross-tabulations to check data consistency
cat("\n---- PLOT vs SUBPLOT COMBINATION ----\n")
print(table(WC$Plot, WC$Subplot))

cat("\n---- YEAR vs SUBPLOT COMBINATION ----\n")
print(table(WC$Year, WC$Subplot))

# Controlled vocabulary check
expected_treatments <- c("C", "F", "TF",
                         "TFB", "THF")
invalid_treatments <- setdiff(unique(WC$Treatment), expected_treatments)
cat("\n---- INVALID TREATMENT VALUES ----\n")
print(invalid_treatments)


# ----------------------------
# OPTIONAL: Automated QA/QC Report
# ----------------------------

# Generate HTML QA/QC report
makeDataReport(
  WC,
  output  = "html",
  replace = TRUE,
  file    = "outputs/QAQC_Report1"
)

##########################################################

# Convert Species_name to UTF-8 encoding
WC <- WC %>%
  mutate(Species_name = stri_enc_toutf8(Species_name))


# Check for Missing Values
missing_spp <- sum(is.na(WC$Species_name))
cat("Missing values in Species_name:", missing_spp, "\n")


# Trimming spaces
WC <- WC %>%
  mutate(Site = str_trim(Site),
         Species_name = str_trim(Species_name))

# Checking for consistency
unique_sites <- unique(WC$Site)
unique_species <- unique(WC$Species_name)

print("Unique values in 'Site' after standardisation:")
print(unique_sites)

print("Unique values in 'Species_name' after standardisation:")
print(unique_species)


# Summarising Unique Entries
unique_spp <- WC %>%
  count(Species_name) %>%
  arrange(desc(n))


#######QA AND QC ON SITE, PLOTS, SUBPLOTS

# 1. Checking for missing Values 
missing_values <- WC %>%
  summarize(
    Missing_Site = sum(is.na(Site)),
    Missing_Plot = sum(is.na(Plot)),
    Missing_Subplot = sum(is.na(Subplot))
  )
cat("Missing values in variables:\n")
print(missing_values)

# 2. Checking for Duplicate Combinations
duplicates <- WC %>%
  dplyr::group_by(Site, Plot, Subplot) %>%
  dplyr::summarize(count = n()) %>%
  dplyr::filter(count > 2)

cat("Duplicate combinations of Site, Plot, and Subplot:\n")
print(duplicates)

# 3. Validating against expected values
# Example: Defining expected values for Site, Plot, and Subplot
expected_sites <- c("A", "B", "C", "D", "E", "F")
expected_subplots <- c("Z1", "Z2", "Z3", "Z4")

invalid_entries <- WC %>%
  dplyr::filter(
    !Site %in% expected_sites |
      Plot < 1 | Plot > 100 |  # Example range for Plot (adjust as needed)
      !Subplot %in% expected_subplots
  )

cat("Invalid entries:\n")
print(invalid_entries)

# 4. Standardising Formatting
WC <- WC %>%
  mutate(
    Site = str_to_upper(str_trim(Site)),        # Convert Site to uppercase
    Subplot = str_to_upper(str_trim(Subplot)), # Convert Subplot to uppercase
    Plot = as.integer(Plot)                    # Ensure Plot is an integer
  )

# 5. Logical Consistency Check
# Example: Ensuring each Plot belongs to a unique Site
logical_issues <- WC %>%
  dplyr::group_by(Plot) %>%
  dplyr::summarize(unique_sites = n_distinct(Site)) %>%
  dplyr::filter(unique_sites > 1)

cat("Logical consistency issues:\n")
print(logical_issues)

# View the cleaned data
head(WC)



###### Applying harmonised species names
# Replace field names with accepted World Flora Online names from the harmonised
# woody species table. That table is created by "3.Taxonomic harmonisation.R",
# which works only from the raw data, so it can be run before this step.
# Names with no harmonised match (e.g. "sp." records and missing values) are kept as recorded.
woody_names <- read_csv(
  "data/processed/Harmonised Taxonomisation/Harmonised_WPspp26.csv",
  col_select = c(Species_name, scientificName)
)

n_rows_before <- nrow(WC)
WC <- WC %>%
  left_join(woody_names, by = "Species_name") %>%
  mutate(Species_name = coalesce(scientificName, Species_name)) %>%
  select(-scientificName)
stopifnot(nrow(WC) == n_rows_before)  # join must not duplicate rows


###### saving cleaned data
write_csv(WC, "data/processed/March2026/WOODYP2426.csv")

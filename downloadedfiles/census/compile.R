# ================================================
# Combine ACS S1901 "Median income (dollars)" by state across many CSVs
# - Reads all CSVs from a specific folder
# - Extracts: Year, State, Median income (Households) [+ optional MOE]
# - Saves a single combined CSV
# ================================================

# install.packages("tidyverse")  # uncomment if not installed
library(tidyverse)

# -------- Settings (EDIT THESE) --------
# 1) Path to the folder that contains your 10 CSVs:
data_folder <- "C:/Users/f003cc3/Documents/hds/HSE 722 Data Visualization/HDS-DataViz/finalproject/data/downloadedfiles/census"   # <-- change this to your folder

# 2) Which unit do you want? (you can later change to "Families", "Married-couple families", "Nonfamily households")
unit        <- "Households"

# 3) Include Margin of Error as an extra column?
include_moe <- FALSE

# 4) File name for the combined CSV (it will be written to data_folder)
out_file    <- file.path(
    data_folder,
    paste0("median_income_by_state_", tolower(gsub("\\s+", "_", unit)), "_combined.csv")
)

# -------- Helpers --------
# Find first 4-digit year (2000–2099) in a file name
year_from_name <- function(fname) {
    m <- stringr::str_match(basename(fname), "\\b(20\\d{2})\\b")[, 2]
    ifelse(is.na(m), NA_integer_, as.integer(m))
}

# Escape any special characters in 'unit' for a regex
escape_unit_for_regex <- function(u) {
    stringr::str_replace_all(u, "([\\W])", "\\\\\\1")
}

# Extract one file -> tibble with Year, State, median (and optional MOE)
extract_one_file <- function(path, unit = "Households", include_moe = FALSE) {
    df <- readr::read_csv(path, show_col_types = FALSE)
    if (ncol(df) < 2) stop(paste0("Unexpected CSV structure in: ", basename(path)))
    
    # Row labels live in first column; find the Median income row
    label_col <- names(df)[1]
    median_row <- df %>% filter(.data[[label_col]] == "Median income (dollars)")
    if (nrow(median_row) == 0) {
        median_row <- df %>%
            filter(stringr::str_detect(.data[[label_col]], regex("Median income", ignore_case = TRUE)))
    }
    if (nrow(median_row) == 0) {
        stop(paste0("Could not find 'Median income (dollars)' in: ", basename(path)))
    }
    
    # Pattern for "<State>!!<UNIT>!!Estimate"
    unit_esc <- escape_unit_for_regex(unit)
    pat_est  <- paste0("^(.+?)!!", unit_esc, "!!Estimate$")
    
    est_cols <- names(df)[stringr::str_detect(names(df), pat_est)]
    if (length(est_cols) == 0) {
        stop(paste0("No '", unit, "!!Estimate' columns in: ", basename(path)))
    }
    
    # Pivot Estimates long
    est_long <- median_row %>%
        select(all_of(est_cols)) %>%
        pivot_longer(
            cols      = everything(),
            names_to  = "raw_col",
            values_to = "median_chr"
        ) %>%
        mutate(
            State = stringr::str_replace(raw_col, pat_est, "\\1"),
            `Median income (Households)` = readr::parse_number(median_chr),
            .keep = "unused"
        )
    
    # Optionally add MOE: "<State>!!<UNIT>!!Margin of Error"
    if (isTRUE(include_moe)) {
        pat_moe <- paste0("^(.+?)!!", unit_esc, "!!Margin of Error$")
        moe_cols <- names(df)[stringr::str_detect(names(df), pat_moe)]
        
        if (length(moe_cols) > 0) {
            moe_long <- median_row %>%
                select(all_of(moe_cols)) %>%
                pivot_longer(
                    cols      = everything(),
                    names_to  = "raw_col_moe",
                    values_to = "moe_chr"
                ) %>%
                mutate(
                    State = stringr::str_replace(raw_col_moe, pat_moe, "\\1"),
                    `MOE (Households)` = readr::parse_number(moe_chr),
                    .keep = "unused"
                )
            
            est_long <- est_long %>%
                left_join(moe_long, by = "State")
        } else {
            warning("No MOE columns found in: ", basename(path))
        }
    }
    
    # Add Year and order columns
    est_long %>%
        mutate(Year = year_from_name(path)) %>%
        relocate(Year, State) %>%
        arrange(Year, State)
}

# -------- Collect files & combine --------
files <- list.files(path = data_folder, pattern = "\\.csv$", full.names = TRUE)
if (length(files) == 0) {
    stop(paste0("No CSV files found in folder: ", data_folder))
}

combined <- purrr::map_dfr(files, ~extract_one_file(.x, unit = unit, include_moe = include_moe))

# Make Year an integer if all years were detected
if (!any(is.na(combined$Year))) {
    combined <- combined %>% mutate(Year = as.integer(Year))
} else {
    warning("Some rows have missing Year (couldn't infer from filename).")
}

# Save
readr::write_csv(combined, out_file)
message("Saved ", nrow(combined), " rows to: ", out_file)

# Quick summary in console
summary_tbl <- combined %>%
    arrange(Year, State) %>%
    group_by(Year) %>%
    summarise(states = n(), .groups = "drop")
print(summary_tbl)
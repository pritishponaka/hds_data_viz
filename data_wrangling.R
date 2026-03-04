## This file will create the dataset for national levl, state level cancer data and national level census data.

library(tidyverse)

#function to read csv files from a folder. There are 3 folders.
# 1. nhdata - NH cancer data files directory..
# 2. usdata - US cancer data files directory.
# 3. census - census data files directory (median household income).
read_csv_dir <- function(path, ...) {
    list.files(path, pattern = "\\.csv$", full.names = TRUE) |>     #pattern matching ending with CSV
        lapply(read.delim, ...) |>
        do.call(rbind, args = _)
}
#Read the csv files from the three directories.
combined_data_nh     <- read_csv_dir("./finalproject/data/downloadedfiles/nhdata/", fileEncoding = "UTF-16LE")  #this one needs fileencoding as it is not in the UTF-8 format.
combined_data_us     <- read_csv_dir("./finalproject/data/downloadedfiles/usdata/", sep = ",")
combined_data_census <- read_csv_dir("./finalproject/data/downloadedfiles/census/", sep = ",")

#check unique values.
unique(combined_data_nh$Selected.geography)

unique(combined_data_nh$Indicator)

# clean df
nhcancerdata <- combined_data_nh |> 
                                    filter(!Selected.geography %in% c('County: 2 selected', "County: Rest of Hillsborough", "City: Manchester"))

uscancerdata <- combined_data_us |> filter(is.na(States.Code) == FALSE) |> select (Year, Cancer.Sites, States, Age.Adjusted.Rate)
colnames(uscancerdata) <- c("Year", "Cancer_Type", "State", "Age_Adjusted_Rate")

censusdata_mod <- combined_data_census |>
                        select(Year, Label..Grouping., ends_with("..Households..Estimate"))

censusdata_mod_2 <- censusdata_mod[censusdata_mod$Label..Grouping. == "Median income (dollars)", ]

censusdata_mod3 <- pivot_longer(censusdata_mod_2, cols=-Year, names_to="State", values_to="median_house_income") |> filter(State != "Label..Grouping.")
    
censusdata_mod3$State <- str_replace(censusdata_mod3$State, "..Households..Estimate", "")

censusdata_mod3$State <- str_replace_all(censusdata_mod3$State, "\\.", " ")
    
# combined_data_census[combined_data_census$GEO_ID != 'Geography', c("Year", "NAME", "S1901_C01_012E")]
# 
colnames(censusdata_mod3) <- c("Year", "State", "median_house_income")

# final dataset
usdata <- uscancerdata |> filter(!is.na(Year) & Year >= 2013) |> left_join(censusdata_mod3, by = c("Year", "State")) 


usdata <- usdata |>
    mutate(median_house_income = as.numeric(gsub(",", "", median_house_income)),
           
           
           Cancer_Type = case_when(
                   Cancer_Type == "Brain and Other Nervous System"        ~ "Brain Cancer",
                   Cancer_Type == "Urinary Bladder, invasive and in situ" ~ "Bladder Cancer",
                   Cancer_Type == "Female Breast"                         ~ "Breast Cancer (Female - Invasive)",
                   # Cancer_Type == "Female Breast, In Situ"                ~ "Breast Cancer (Female - In Situ)",
                   TRUE                                                   ~ "All Cancer Types"
               )
           )
    



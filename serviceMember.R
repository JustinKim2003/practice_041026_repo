# Wrangle the Armed Forces Data ----
## Wrangle the Armed Forces Data so that we can have the tidied version
## of the data. A case should be an individual members of the Armed Forces and we need to 
## show the branch they serve in, their pay grade, their sex, and their rank.

# Step 1: Load Packages.
library(tidyverse)
library(googlesheets4)

gs4_deauth()

# Step 2: Load Data.
armedForceRaw <- read_sheet(
  "https://docs.google.com/spreadsheets/d/19xQnI1cBh6Jkw7eP8YQuuicMlVDF7Gr-nXCb5qbwb_E/edit?gid=597536282#gid=597536282"
)

# Step 3: Check the data import. 
#str(armedForceRaw)
#View(armedForceRaw)

# Step 4: Rename the first column. 
armedForceCleaned <- armedForceRaw |>
  rename(pay_grade = `Active-Duty Personnel`) |>
  
# Step 5: Remove unnecessary rows (e.g. "Total").
filter(!str_detect(pay_grade, 'Total')) |>
slice_head(n = -1) |>

# Step 6: Remove unnecessary columns (e.g. "Total").
dplyr::select(-c(4,7,10,13,16,17,18,19)) |>
  
# Step 7: Rename the columns.
rename(army_male = ...2,
       army_female = ...3,
       navy_male = ...5,
       navy_female = ...6,
       marinecorps_male = ...8,
       marinecorps_female = ...9,
       airforce_male = ...11,
       airforce_female = ...12,
       spaceforce_male = ...14,
       spaceforce_female = ...15
    ) |>
##Step 7a: Remove rows containing branch and gender, since new columns contain it.
dplyr::slice(-1:-2) |>

# Step 8: Convert the data frame structure by separating military branch and sex. 
pivot_longer(cols = -pay_grade,
             names_to = c("military_branch", "sex"),
             names_sep = "_",
             values_to = "members"
             ) |>

# Step 9: Create a rank column and its value according to the branch.
##Step 9A: Army
mutate(rank = case_when(
    military_branch == "army" & pay_grade == "E1" ~ "PVT",
    military_branch == "army" & pay_grade == "E2" ~ "PV2",
    military_branch == "army" & pay_grade == "E3" ~ "PFC",
    military_branch == "army" & pay_grade == "E4" ~ "CPL",
    military_branch == "army" & pay_grade == "E5" ~ "SGT",
    military_branch == "army" & pay_grade == "E6" ~ "SSG",
    military_branch == "army" & pay_grade == "E7" ~ "SFC",
    military_branch == "army" & pay_grade == "E8" ~ "1SG",
    military_branch == "army" & pay_grade == "E9" ~ "SGM",
    military_branch == "army" & pay_grade == "W1" ~ "WO1",
    military_branch == "army" & pay_grade == "W2" ~ "CW2",
    military_branch == "army" & pay_grade == "W3" ~ "CW3",
    military_branch == "army" & pay_grade == "W4" ~ "CW4",
    military_branch == "army" & pay_grade == "W5" ~ "CW5",
    military_branch == "army" & pay_grade == "O1" ~ "2LT",
    military_branch == "army" & pay_grade == "O2" ~ "1LT",
    military_branch == "army" & pay_grade == "O3" ~ "CPT",
    military_branch == "army" & pay_grade == "O4" ~ "MAJ",
    military_branch == "army" & pay_grade == "O5" ~ "LTC",
    military_branch == "army" & pay_grade == "O6" ~ "COL",
    military_branch == "army" & pay_grade == "O7" ~ "BG",
    military_branch == "army" & pay_grade == "O8" ~ "MG",
    military_branch == "army" & pay_grade == "O9" ~ "LTG",
    military_branch == "army" & pay_grade == "O10" ~ "GEN",

##Step 9B: Marine Corps
  military_branch == "marinecorps" & pay_grade == "E1" ~ "Pvt",
  military_branch == "marinecorps" & pay_grade == "E2" ~ "PFC",
  military_branch == "marinecorps" & pay_grade == "E3" ~ "LCpl",
  military_branch == "marinecorps" & pay_grade == "E4" ~ "Cpl",
  military_branch == "marinecorps" & pay_grade == "E5" ~ "Sgt",
  military_branch == "marinecorps" & pay_grade == "E6" ~ "SSgt",
  military_branch == "marinecorps" & pay_grade == "E7" ~ "GySgt",
  military_branch == "marinecorps" & pay_grade == "E8" ~ "1stSgt",
  military_branch == "marinecorps" & pay_grade == "E9" ~ "MGySgt",
  military_branch == "marinecorps" & pay_grade == "W1" ~ "WO1",
  military_branch == "marinecorps" & pay_grade == "W2" ~ "CW2",
  military_branch == "marinecorps" & pay_grade == "W3" ~ "CW3",
  military_branch == "marinecorps" & pay_grade == "W4" ~ "CW4",
  military_branch == "marinecorps" & pay_grade == "W5" ~ "CW5",
  military_branch == "marinecorps" & pay_grade == "O1" ~ "2ndLt",
  military_branch == "marinecorps" & pay_grade == "O2" ~ "1stLt",
  military_branch == "marinecorps" & pay_grade == "O3" ~ "Capt",
  military_branch == "marinecorps" & pay_grade == "O4" ~ "Maj",
  military_branch == "marinecorps" & pay_grade == "O5" ~ "LtCol",
  military_branch == "marinecorps" & pay_grade == "O6" ~ "Col",
  military_branch == "marinecorps" & pay_grade == "O7" ~ "BGen",
  military_branch == "marinecorps" & pay_grade == "O8" ~ "MajGen",
  military_branch == "marinecorps" & pay_grade == "O9" ~ "LTGen",
  military_branch == "marinecorps" & pay_grade == "O10" ~ "GEN",

##Step 9C: Navy
  military_branch == "navy" & pay_grade == "E1" ~ "SR",
  military_branch == "navy" & pay_grade == "E2" ~ "SA",
  military_branch == "navy" & pay_grade == "E3" ~ "SN",
  military_branch == "navy" & pay_grade == "E4" ~ "PO3",
  military_branch == "navy" & pay_grade == "E5" ~ "PO2",
  military_branch == "navy" & pay_grade == "E6" ~ "PO1",
  military_branch == "navy" & pay_grade == "E7" ~ "CPO",
  military_branch == "navy" & pay_grade == "E8" ~ "SPO",
  military_branch == "navy" & pay_grade == "E9" ~ "MCPO", 
  military_branch == "navy" & pay_grade == "W1" ~ "WO1",
  military_branch == "navy" & pay_grade == "W2" ~ "CW2",
  military_branch == "navy" & pay_grade == "W3" ~ "CW3",
  military_branch == "navy" & pay_grade == "W4" ~ "CW4",
  military_branch == "navy" & pay_grade == "W5" ~ "CW5",
  military_branch == "navy" & pay_grade == "O1" ~ "ENS",
  military_branch == "navy" & pay_grade == "O2" ~ "LTJG",
  military_branch == "navy" & pay_grade == "O3" ~ "LT",
  military_branch == "navy" & pay_grade == "O4" ~ "LCDR",
  military_branch == "navy" & pay_grade == "O5" ~ "CDR",
  military_branch == "navy" & pay_grade == "O6" ~ "CAPT",
  military_branch == "navy" & pay_grade == "O7" ~ "RDML",
  military_branch == "navy" & pay_grade == "O8" ~ "RADM",
  military_branch == "navy" & pay_grade == "O9" ~ "VADM",
  military_branch == "navy" & pay_grade == "O10" ~ "ADM",


##Step 9D: Air Force
  military_branch == "airforce" & pay_grade == "E1" ~ "AB",
  military_branch == "airforce" & pay_grade == "E2" ~ "Amn",
  military_branch == "airforce" & pay_grade == "E3" ~ "A1C",
  military_branch == "airforce" & pay_grade == "E4" ~ "SrA",
  military_branch == "airforce" & pay_grade == "E5" ~ "SSgt",
  military_branch == "airforce" & pay_grade == "E6" ~ "TSgt",
  military_branch == "airforce" & pay_grade == "E7" ~ "MSgt",
  military_branch == "airforce" & pay_grade == "E8" ~ "SMSgt",
  military_branch == "airforce" & pay_grade == "E9" ~ "CMSgt", 
  military_branch == "airforce" & pay_grade == "W1" ~ "WO1",
  military_branch == "airforce" & pay_grade == "W2" ~ "CW2",
  military_branch == "airforce" & pay_grade == "W3" ~ "CW3",
  military_branch == "airforce" & pay_grade == "W4" ~ "CW4",
  military_branch == "airforce" & pay_grade == "W5" ~ "CW5",
  military_branch == "airforce" & pay_grade == "O1" ~ "2d Lt",
  military_branch == "airforce" & pay_grade == "O2" ~ "1st Lt",
  military_branch == "airforce" & pay_grade == "O3" ~ "Capt",
  military_branch == "airforce" & pay_grade == "O4" ~ "Maj",
  military_branch == "airforce" & pay_grade == "O5" ~ "Lt Col",
  military_branch == "airforce" & pay_grade == "O6" ~ "Col",
  military_branch == "airforce" & pay_grade == "O7" ~ "Brig Gen",
  military_branch == "airforce" & pay_grade == "O8" ~ "Maj Gen",
  military_branch == "airforce" & pay_grade == "O9" ~ "Lt Gen",
  military_branch == "airforce" & pay_grade == "O10" ~ "Gen",

##Step 9E: Space Force (No Warrant Officers in this branch)
  military_branch == "spaceforce" & pay_grade == "E1" ~ "Spc1",
  military_branch == "spaceforce" & pay_grade == "E2" ~ "Spc2",
  military_branch == "spaceforce" & pay_grade == "E3" ~ "Spc3",
  military_branch == "spaceforce" & pay_grade == "E4" ~ "Spc4",
  military_branch == "spaceforce" & pay_grade == "E5" ~ "SSgt",
  military_branch == "spaceforce" & pay_grade == "E6" ~ "TSgt",
  military_branch == "spaceforce" & pay_grade == "E7" ~ "MSgt",
  military_branch == "spaceforce" & pay_grade == "E8" ~ "SMSgt",
  military_branch == "spaceforce" & pay_grade == "E9" ~ "CMSgt", 
  military_branch == "spaceforce" & pay_grade == "O1" ~ "2d Lt",
  military_branch == "spaceforce" & pay_grade == "O2" ~ "1st Lt",
  military_branch == "spaceforce" & pay_grade == "O3" ~ "Capt",
  military_branch == "spaceforce" & pay_grade == "O4" ~ "Maj",
  military_branch == "spaceforce" & pay_grade == "O5" ~ "Lt Col",
  military_branch == "spaceforce" & pay_grade == "O6" ~ "Col",
  military_branch == "spaceforce" & pay_grade == "O7" ~ "Brig Gen",
  military_branch == "spaceforce" & pay_grade == "O8" ~ "Maj Gen",
  military_branch == "spaceforce" & pay_grade == "O9" ~ "Lt Gen",
  military_branch == "spaceforce" & pay_grade == "O10" ~ "Gen")
) |>

# Step 10: Filter out rows that contain "N/A*".
filter(members != "N/A*") |>

# Step 11: Expand the grouped members into multiple row.
mutate(members = as.numeric(members)) |>
uncount(weights = members, .remove = TRUE)

# Step 12: Check and revise the code.
#str(armedForceCleaned)
#View(armedForceCleaned)

# Step 1: Load packages.
library(janitor)
library(knitr)
library(kableExtra)

# Step 2: Filter the pay grade that contains the letter "W" to extract the data of Warrant Officers.
warrantOff <- armedForceCleaned |>
  dplyr::filter(str_detect(pay_grade, 'W')) 

# Step 3: Filter by each gender and create a frequency table by military_branch and rank.
maleWO <- warrantOff |>
  dplyr::filter(sex == "male") |>
  janitor::tabyl(military_branch, rank)
  
femaleWO <- warrantOff |>
  dplyr::filter(sex == "female") |>
  janitor::tabyl(military_branch, rank)

# Step 4: Create a rendered table.
maleWO |>
  kable(
    caption = "Male Warrant Officer Frequency Table by Justin Kim",
    align = "lccccc"
  ) |>
kable_classic(
  lightable_options = "striped",
  font_size = 12
)

femaleWO |>
  kable(
    caption = "Female Warrant Officer Frequency Table by Justin Kim",
    align = "lccccc"
  ) |>
kable_classic(
  lightable_options = "striped",
  font_size = 12
  )

# Step 5: Check and revise the code.
str(maleWO)
View(maleWO)

str(femaleWO)
View(femaleWO)


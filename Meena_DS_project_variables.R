# LIBRARIES
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

# READ IN DATA
cancer <- read_tsv('~/Desktop/brca_tcga_clinical_data.tsv')


# SELECT COLUMNS TO CLEAN
cols_to_clean <- cancer |>
  select(disease_free = "Disease Free (Months)", 
         ER_status = "ER Status By IHC", 
         PR_status = "PR status by ihc", 
         HER2_status = "IHC-HER2", 
         HER2_positive = "HER2 ihc percent positive"
         )


# CLEAN THE COLUMNS
cols_cleaned <- cols_to_clean |>
  # remove rows where the HER2 status and % positive are both missing
  filter(!(
    is.na(HER2_positive) == TRUE & is.na(HER2_status) == TRUE)
    )|>
  # if the lower bound of HER2 % positive is < 50, make the HER2 status negative
  # if the lower bound of HER2 % positive is > 50, make the HER2 status positive
  mutate(HER2_positive = 
    ifelse(HER2_positive == "<10%", 9,
          as.numeric(substr(HER2_positive, 1,2))
          ), 
    HER2_status = ifelse(HER2_status %in% c("Inderminate","Equivocal") & HER2_positive <50, 
           "Negative", HER2_status
           ), 
    HER2_status = ifelse(HER2_status %in% c("Inderminate","Equivocal") & HER2_positive >50, 
                          "Positive", HER2_status
          )
    )|>
  # remove any remaining "Indeterminate" and "Equivocal" rows
  filter(!(
    is.na(HER2_positive) == TRUE & is.na(HER2_status) == TRUE), 
    HER2_status %in% c("Positive", "Negative"), 
    ER_status %in% c("Positive", "Negative"), 
    PR_status %in% c("Positive", "Negative")
  )|>
  select(disease_free, ER_status, PR_status, HER2_status)|>
  # impute disease_free with the median
  mutate(
    disease_free = replace_na(disease_free, median(disease_free, na.rm = TRUE))
    )



# PLOT X,Y RELATIONSHIPS
cols_cleaned|>
  ggplot(aes(x = ER_status, y = disease_free))+
  geom_boxplot()

cols_cleaned|>
  ggplot(aes(x = PR_status, y = disease_free))+
  geom_boxplot()

cols_cleaned|>
  ggplot(aes(x = HER2_status, y = disease_free))+
  geom_boxplot()

# NONE OF THE ABOVE VARIABLES ARE GOOD CANDIDATES

# let's try again with 3 more variables
# candidates: Diagnosis age, Ethnic Category, Menopause, mutation count,
# Patient primary tumor site, Race Category, Surgical procedure first

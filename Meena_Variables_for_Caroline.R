
# THIS IS A LIST OF THE VARIABLES YOU CAN USE
# response: survival_status, disease_free_status
# predictor: race, menopause, tumor_site_counts

# STARTING MODEL IDEAS (ADD MORE PREDICTORS AS YOU GO):
# logistic regression: survival_status ~ race
# logistic regression: survival_status ~ menopause
# logistic regression: survival_status ~ tumor_site_counts
# logistic regression: disease_free_status ~ race
# logistic regression: disease_free_status ~ menopause
# logistic regression: disease_free_status ~ tumor_site_counts


# IN THE CODE BELOW, I COLLECTED AND CLEANED THESE VARIABLES, SO YOU DON'T HAVE TO
# I ALSO INCLUDED THE CODE FOR PLOTING THE RELATIONSHIP BETWEEN THE RESPONSE AND PREDICTOR




# LIBRARIES
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)



# READ IN THE DATA
cancer <- read_tsv('~/Desktop/brca_tcga_clinical_data.tsv')




# GET THE X AND Y VARIABLES
new_cols_to_clean <- cancer |>
  select(
    # Potential Response Y Variables
    disease_free_status = "Disease Free Status",
    disease_months = "Disease Free (Months)", 
    survival_status = "Overall Survival Status",
    survival_months = "Overall Survival (Months)",
    # Potential Predictor X Variables
    hispanic = "Ethnicity Category",
    race = "Race Category", 
    menopause = "Menopause Status", 
    tumor_site = "Patient Primary Tumor Site"
  )





# CLEAN THE VARIABLES
new_cols_cleaned <- new_cols_to_clean |>
  # clean disease_free_status
  mutate(
    disease_free_status = replace_na(disease_free_status, "Unknown")
  )|>
  # clean disease_months
  mutate(disease_months = ifelse(is.na(disease_months), 
                                 median(disease_months, na.rm = TRUE), 
                                 disease_months), 
         disease_months = ifelse(disease_months <0, 
                                 0, 
                                 disease_months)
  )|>
  # clean survival_months
  mutate(
    survival_months = replace_na(survival_months, median(survival_months, na.rm = TRUE)), 
    survival_months = ifelse(survival_months <0, 0, survival_months)
  )|>
  # clean survival_status
  mutate(
    survival_status = replace_na(survival_status, "Unknown")
  )|>
  # clean hispanic
  mutate(hispanic = replace_na(hispanic, "unknown"))|>
  # clean race
  mutate(race = replace_na(race, "unknown"))|>
  # clean menopause
  mutate(menopause = replace_na(menopause, "unknown"))|>
  # clean tumor_site
  mutate(tumor_site = replace_na(tumor_site, "unknown"), 
         tumor_site_counts = as.factor(str_count(tumor_site, fixed("|"))), 
         tumor_left_right = substr(tumor_site, 1,1)
  )




# PLOT THE RELATIONSHIPS


# SURVIVAL_STATUS ~ RACE
race_cols2 <- new_cols_cleaned |>
  group_by(race)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
race_cols2 |>
  ggplot(aes(x = race, y = proportions, fill = survival_status))+
  #theme(axis.text.x = element_text(angle = 90))+
  geom_col(position = "dodge")

# SURVIVAL_STATUS ~ MENOPAUSE
menopause_cols2 <- new_cols_cleaned |>
  group_by(menopause)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
menopause_cols2 |>
  ggplot(aes(x = menopause, y = proportions, fill =survival_status))+
  #theme(axis.text.x = element_text(angle = 90))+
  geom_col(position = "dodge")

# SURVIVAL_STATUS ~ TUMOR_SITE_COUNTS
new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(survival_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_site_counts, y = props, fill = survival_status))+
  geom_col(position = "dodge")




# DISEASE_FREE_STATUS ~ RACE
new_cols_cleaned |>
  group_by(race)|>
  count(disease_free_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = race, y = props, fill = disease_free_status))+
  geom_col(position = "dodge")

# DISEASE_FREE_STATUS ~ MENOPAUSE
new_cols_cleaned |>
  group_by(menopause)|>
  count(disease_free_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = menopause, y = props, fill = disease_free_status))+
  geom_col(position = "dodge")

# DISEASE_FREE_STATUS ~ TUMOR_SITE_COUNTS
new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(disease_free_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_site_counts, y = props, fill = disease_free_status))+
  geom_col(position = "dodge")




  








library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)


cancer <- read_tsv('~/Desktop/brca_tcga_clinical_data.tsv')


new_cols_to_clean <- cancer |>
  select(
    # Potential Response Y Variables
    disease_months = "Disease Free (Months)", 
    survival_status = "Overall Survival Status",
    survival_months = "Overall Survival (Months)",
    disease_free_status = "Disease Free Status", 
    # Potential Predictor X Variables
    hispanic = "Ethnicity Category",
    race = "Race Category", 
    menopause = "Menopause Status", 
    tumor_site = "Patient Primary Tumor Site"
  )



# CLEAN THE VARIABLES
new_cols_cleaned <- new_cols_to_clean |>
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
  )|> # clean disease_free_status
  mutate(
    disease_free_status = replace_na(disease_free_status, "Unknown")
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


unique(new_cols_cleaned$disease_free_status)

# Try to group tumor_site category based on |
# plot tumor site counts against response variables
new_cols_cleaned |>
  ggplot(aes(x = tumor_site_counts, y = disease_months))+
  geom_boxplot()+
  coord_cartesian(ylim = c(10,65))

new_cols_cleaned |>
  ggplot(aes(x = tumor_site_counts, y = survival_months))+
  geom_boxplot()+
  coord_cartesian(ylim = c(10,80))

new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(disease_free_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_site_counts, y = props, fill = disease_free_status))+
  geom_col(position = "dodge")

new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(survival_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_site_counts, y = props, fill = survival_status))+
  geom_col(position = "dodge")


# now try just tumor locations on left or right in general
# plot tumor left/right against response variable
new_cols_cleaned |>
  ggplot(aes(x = tumor_left_right, y = disease_months))+
  geom_boxplot()+
  coord_cartesian(ylim = c(10,50))

new_cols_cleaned |>
  ggplot(aes(x = tumor_left_right, y = survival_months))+
  geom_boxplot()+
  coord_cartesian(ylim = c(10,60))

new_cols_cleaned |>
  group_by(tumor_left_right)|>
  count(survival_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_left_right, y = props, fill = survival_status))+
  geom_col(position = "dodge")

new_cols_cleaned |>
  group_by(tumor_left_right)|>
  count(disease_free_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = tumor_left_right, y = props, fill = disease_free_status))+
  geom_col(position = "dodge")





# What does disease free/survival months actually mean?
# plot disease free status vs disease free months
new_cols_cleaned |>
  ggplot(aes(x = disease_free_status, y = disease_months ))+
  geom_boxplot()+
  coord_cartesian(ylim = c(0,55))


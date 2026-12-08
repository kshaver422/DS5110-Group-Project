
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
library(patchwork)



# READ IN THE DATA
cancer <- read_tsv('~/Desktop/brca_tcga_clinical_data.tsv')

sum(is.na(cancer$`Disease Free (Months)`))
nrow(cancer)
100/1108


# GET THE X AND Y VARIABLES
new_cols_to_clean <- cancer |>
  select(
    # Potential Response Y Variables
    disease_free_status = "Disease Free Status",
    disease_months = "Disease Free (Months)", 
    survival_status = "Overall Survival Status",
    survival_months = "Overall Survival (Months)",
    # Potential Predictor X Variables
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
  mutate(
    # disease_months = ifelse(is.na(disease_months), 
    #                              median(disease_months, na.rm = TRUE), 
    #                              disease_months), 
         disease_months = ifelse(disease_months <0, 
                                 0, 
                                 disease_months)
  )|>
  drop_na(disease_months)|>
  # clean survival_months
  mutate(
    survival_months = replace_na(survival_months, median(survival_months, na.rm = TRUE)), 
    survival_months = ifelse(survival_months <0, 0, survival_months)
  )|>
  # clean survival_status
  mutate(
    survival_status = replace_na(survival_status, "Unknown")
  )|>
  # clean race
  mutate(race = replace_na(race, "unknown"))|>
  # clean menopause
  mutate(menopause = replace_na(menopause, "unknown"))|>
  # clean tumor_site
  mutate(tumor_site = replace_na(tumor_site, "unknown"), 
         tumor_site_counts = as.factor(str_count(tumor_site, fixed("|")) - 1), 
         tumor_left_right = substr(tumor_site, 1,1)
  )


# ANN's work
```{r dataload}
brca_raw <- read_tsv("C:/Ann Titus/PlusOne Semester 1/DS5110/brca_tcga_clinical_data (1).tsv")

brca <- brca_raw %>%
  transmute(
    surgery = `Surgical procedure first`,
    mutation_count = `Mutation Count`,
    age = `Diagnosis Age`,
    disease_months = `Disease Free (Months)`,
    survival_months = `Overall Survival (Months)`,
    survival_status = `Overall Survival Status`
  )
```



```{r dataclean}
brca <- brca %>%
  mutate(
    disease_months = pmax(disease_months, 0),
    survival_months = pmax(survival_months, 0),
    survival_status = case_when(
      str_detect(survival_status, "DECEASED") ~ "Deceased",
      str_detect(survival_status, "LIVING") ~ "Living",
      TRUE ~ NA_character_
    ) %>% factor(levels = c("Living", "Deceased")),
    surgery = replace_na(surgery, "Unknown") %>% factor(),
    log_mutation = log10(mutation_count)
  )
```


```{r datacheck}
head(brca)
summary(brca)
missing
count(brca, surgery)
count(brca, survival_status)

brca %>%
  group_by(surgery)%>%
  summarise(
    n = n(),
    median_age = median(age, na.rm = TRUE),
    median_mutations = median(mutation_count, na.rm = TRUE),
    median_disease_mo = median(disease_months, na.rm = TRUE),
    median_survival_mo = median(survival_months, na.rm = TRUE)
  )

```



# PLOT THE RELATIONSHIPS


# SURVIVAL_STATUS ~ RACE
race_cols2 <- new_cols_cleaned |>
  group_by(race)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
race_plot <- race_cols2 |>
  ggplot(aes(x = race, y = proportions, fill = survival_status))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Race", y = "Proportions", title = "Race VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))
race_plot

# SURVIVAL_STATUS ~ MENOPAUSE
menopause_cols2 <- new_cols_cleaned |>
  group_by(menopause)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
menopause_plot <- menopause_cols2 |>
  ggplot(aes(x = menopause, y = proportions, fill =survival_status))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Menopause", y = "Proportions", title = "Menopause VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))
menopause_plot

# SURVIVAL_STATUS ~ TUMOR_SITE_COUNTS
tumor_site_plot <- new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(survival_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = as.factor(tumor_site_counts), y = props, fill = survival_status))+
  geom_col(position = "dodge")+
  labs(x = "Tumor Size", y = "Proportions", title = "Tumor Size VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))
tumor_site_plot

# SURVIVAL_STATUS ~ HISPANIC
hisp_cols2 <- new_cols_cleaned |>
  group_by(hispanic)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
hisp_plot <- hisp_cols2 |>
  ggplot(aes(x = hispanic, y = proportions, fill =survival_status))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Hispanic", y = "Proportions", title = "Hispanic VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))
hisp_plot

# surgery vs status

surgery_status <- brca %>%
  filter(!is.na(survival_status)) %>%
  group_by(surgery) %>%
  count(survival_status) %>%
  mutate(proportions = n/sum(n))
surgery_plot <- surgery_status %>%
  ggplot(aes(x = surgery, y = proportions, fill = survival_status)) +
  geom_col(position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  scale_fill_discrete(name = "Survival")+
  labs(x = "Surgery", y = "Proportions", title = "Surgery VS Survival")

#age vs status
age_plot <- brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = age)) +
  geom_boxplot()+
  labs(x = "Survival Status", y = "Diagnosis Age", title = "Age VS Survival")
age_plot

# status  mutation count
mutation_plot <- brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = log_mutation)) +
  geom_boxplot()+
  labs(x = "Survival Status", y = "Log Mutation", title = "Log Mutation VS Survival")

# status vs disease free months
disease_free_plot <- new_cols_cleaned |>
  ggplot(aes(x = survival_status, y = disease_months))+
  geom_boxplot()+
  labs(x = "Survival Status", y = "Disease Free", title = "Months VS Survival")+
  scale_x_discrete(labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))



(menopause_plot + hisp_plot + tumor_site_plot + race_plot ) + 
  plot_layout(nrow = 2, ncol = 2)

(surgery_plot + age_plot+ mutation_plot + disease_free_plot) + 
  plot_layout(nrow = 2, ncol = 2)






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





  


  








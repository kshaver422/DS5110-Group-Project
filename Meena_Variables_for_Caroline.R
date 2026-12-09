# LIBRARIES
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(patchwork)



# READ IN THE DATA: PART 1
cancer <- read_tsv('~/Downloads/brca_tcga_clinical_data.tsv')



# GET THE X AND Y VARIABLES: PART 1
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
    tumor_site = "Patient Primary Tumor Site", 
    ER_status = "ER Status By IHC",
    PR_status = "PR status by ihc", 
    HER_status = "IHC-HER2"
  )





# CLEAN THE VARIABLES: PART 1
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






# READ IN DATA: PART 2
brca_raw <- read_tsv("C:/Ann Titus/PlusOne Semester 1/DS5110/brca_tcga_clinical_data (1).tsv")



# GET THE VARIABLES: PART 2
brca <- brca_raw %>%
  transmute(
    surgery = `Surgical procedure first`,
    mutation_count = `Mutation Count`,
    age = `Diagnosis Age`,
    disease_months = `Disease Free (Months)`,
    survival_months = `Overall Survival (Months)`,
    survival_status = `Overall Survival Status`
  )




# CLEAN THE VARIABLES: PART 2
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



# DATA CHECK
head(brca)
summary(brca)
missing
count(brca, surgery)
count(brca, survival_status)


# CLEAN THE DATA: PART 3
brca %>%
  group_by(surgery)%>%
  summarise(
    n = n(),
    median_age = median(age, na.rm = TRUE),
    median_mutations = median(mutation_count, na.rm = TRUE),
    median_disease_mo = median(disease_months, na.rm = TRUE),
    median_survival_mo = median(survival_months, na.rm = TRUE)
  )





# PLOT THE RELATIONSHIPS



# SURVIVAL_STATUS ~ RACE
race_cols2 <- new_cols_cleaned |>
  group_by(race)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
race_plot <- race_cols2 |>
  ggplot(aes(x = race, y = proportions, fill = survival_status))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  # scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Race", y = "Proportions", title = "Race VS Survival")+
  scale_fill_discrete(name = "Survival", 
                      labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))+
  scale_x_discrete(labels = 
                     c("BLACK OR AFRICAN AMERICAN" = "Black", 
                       "AMERICAN INDIAN OR ALASKA NATIVE" = "Native", 
                       "ASIAN" = "Asian", 
                       "WHITE" = "White", 
                       "UNKNOWN" = "Unknown")
                   )

# SURVIVAL_STATUS ~ MENOPAUSE
menopause_cols2 <- new_cols_cleaned |>
  group_by(menopause)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n), 
         menopause = word(menopause)
         )
menopause_plot <- menopause_cols2 |>
  ggplot(aes(x = menopause, y = proportions, fill =as.factor(survival_status)))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  # scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Menopause", y = "Proportions", title = "Menopause VS Survival")+
  scale_fill_discrete(name = "Survival", 
                      labels = c("0" = "Living", "1" = "Deceased"))+
  scale_x_discrete(labels =
                     c("Indeterminate" = "Ind.")
                   )



# SURVIVAL_STATUS ~ TUMOR_SITE_COUNTS
tumor_site_plot <- new_cols_cleaned |>
  group_by(tumor_site_counts)|>
  count(survival_status)|>
  mutate(props = n/sum(n))|>
  ggplot(aes(x = as.factor(tumor_site_counts), y = props, fill = survival_status))+
  geom_col(position = "dodge")+
  labs(x = "Tumor Size", y = "Proportions", title = "Tumor Size VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))



# SURVIVAL_STATUS ~ HISPANIC
hisp_cols2 <- new_cols_cleaned |>
  group_by(hispanic)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))
hisp_plot <- hisp_cols2 |>
  ggplot(aes(x = hispanic, y = proportions, fill =survival_status))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  # scale_x_discrete(labels = function(x) str_trunc(x, width = 8))+
  geom_col(position = "dodge")+
  labs(x = "Hispanic", y = "Proportions", title = "Hispanic VS Survival")+
  scale_fill_discrete(name = "Survival", 
                      labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))+
  scale_x_discrete(labels = 
                     c( "HISPANIC OR LATINO" = "Hisp.", "NOT HISPANIC OR LATINO" = "Not Hisp.", "UNKNOWN" = "Unkown")
                   )


# SURVIVAL_STATUS ~ SURGERY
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
  labs(x = "Surgery", y = "Proportions", title = "Surgery VS Survival")+
  scale_x_discrete(labels = c("Modified Radical Mastectomy" = "Rad. Mast.", 
                              "Lumpectomy" = "Lump.", 
                              "Simple Mastectomy" = "Simp Mast." 
                              )
                  )



# SURVIVAL_STATUS ~ AGE
age_plot <- brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = age)) +
  geom_boxplot()+
  labs(x = "Survival Status", y = "Diagnosis Age", title = "Age VS Survival")
age_plot


# STATUS ~ MUTATION COUNT
mutation_plot <- brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = log_mutation)) +
  geom_boxplot()+
  labs(x = "Survival Status", y = "Log Mutation", title = "Log Mutation VS Survival")


# SURVIVAL_STATUS ~ DISEASE_MONTHS 
disease_free_plot <- new_cols_cleaned |>
  ggplot(aes(x = survival_status, y = disease_months))+
  geom_boxplot()+
  labs(x = "Survival Status", y = "Disease Free", title = "Months VS Survival")+
  scale_x_discrete(labels = c("0:LIVING" = "Living", "1:DECEASED" = "Deceased"))



(menopause_plot + hisp_plot + tumor_site_plot + race_plot ) + 
  plot_layout(nrow = 2, ncol = 2)

( surgery_plot + age_plot+ mutation_plot + disease_free_plot) + 
  plot_layout(nrow = 2, ncol = 2)






# SURVIVAL_STATUS ~ ER_STATUS
ER_plot <- new_cols_cleaned |>
  group_by(ER_status)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))|>
  filter(
    !(is.na(ER_status))
  )|>
  ggplot(aes(x = ER_status, y = proportions, fill = survival_status))+
  geom_col(position = "dodge")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "ER Status", title = "ER VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING"="Living", "1:DECEASED"="Deceased"))
ER_plot


# SURVIVAL_STATUS ~ PR_STATUS
PR_plot <- new_cols_cleaned |>
  group_by(PR_status)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))|>
  filter(
    PR_status %in% c("Negative", "Positive")
  )|>
  ggplot(aes(x = PR_status, y = proportions, fill = survival_status))+
  geom_col(position = "dodge")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "PR Status", title = "PR VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING"="Living", "1:DECEASED"="Deceased"))
PR_plot


# SURVIVAL_STATUS ~ HER_STATUS
HER_plot <- new_cols_cleaned |>
  group_by(HER_status)|>
  count(survival_status)|>
  mutate(proportions = n/sum(n))|>
  filter(
    HER_status %in% c("Negative", "Positive")
  )|>
  ggplot(aes(x = HER_status, y = proportions, fill = survival_status))+
  geom_col(position = "dodge")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "HER Status", title = "HER VS Survival")+
  scale_fill_discrete(name = "Survival", labels = c("0:LIVING"="Living", "1:DECEASED"="Deceased"))

(PR_plot + ER_plot + HER_plot) +
  plot_layout(nrow = 2, ncol = 2)

  



# CHECK FOR OVERLAP

# AGE VS SURGERY
brca %>%
  ggplot(aes(x = surgery, y = age)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# MUTATION COUNT VS SURGERY
brca %>%
  ggplot(aes(x = surgery, y = log_mutation)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# AGE VS MUTATION COUNT
brca %>%
  ggplot(aes(x = age, y = log_mutation)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")


  








library(tidyverse)
library(modelr)
install.packages("lattice")
library(caret)
library(car)
dataRaw <- read_tsv("~/Downloads/brca_tcga_clinical_data.tsv")

# from Meena:

# GET THE X AND Y VARIABLES
new_cols_to_clean <- dataRaw |>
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
    tumor_site = "Patient Primary Tumor Site",
    # adding Ann's variables here
    surgery = "Surgical procedure first",
    mutation_count = "Mutation Count",
    age = "Diagnosis Age"
  )

# CLEAN THE VARIABLES
new_cols_cleaned <- new_cols_to_clean |>
  # clean disease_free_status
  mutate(
    disease_free_status = replace_na(disease_free_status, "2:Unknown")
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
    survival_months = ifelse(survival_months <0, 
                             0, 
                             survival_months)
  )|>
  # clean survival_status
  mutate(
    survival_status = replace_na(survival_status, "2:UNKNOWN")
  )|>
  # clean hispanic
  mutate(hispanic = replace_na(hispanic, "UNKNOWN"))|>
  # clean race
  mutate(race = replace_na(race, "UNKNOWN"))|>
  # clean menopause
  mutate(menopause = replace_na(menopause, "Unknown (Unknown)"))|>
  # clean tumor_site
  mutate(tumor_site = replace_na(tumor_site, "Unknown"), 
         tumor_site_counts = as.factor(str_count(tumor_site, fixed("|"))), 
         tumor_left_right = substr(tumor_site, 1,1)
  )|>
  # clean surgery
  mutate(surgery = replace_na(surgery, "Unknown"))|>
  # clean mutation_count
  mutate(mutation_count = replace_na(mutation_count, as.numeric("0")),
         log_mutation = log10(mutation_count))|>
  # clean age
  mutate(age = replace_na(age, as.numeric("0")))

# Caroline starts here

# for modeling: replace status codes with their numeric indicators
new_cols_cleaned$disease_free_status <- as.numeric(
  sub(":.*", "", new_cols_cleaned$disease_free_status))
new_cols_cleaned$survival_status <- as.numeric(
  sub(":.*", "", new_cols_cleaned$survival_status))
# for readability
new_cols_cleaned$menopause <- sub(" .*", "", new_cols_cleaned$menopause)

# response: survival_status, disease_free_status, survival_months, disease_months
# predictor: hispanic, race, menopause, tumor_site_counts, surgery

# starting with surgery as a baseline...

#BASELINE 1: SURGERY VERSUS SURVIVAL MONTHS

surgerySurvivalMonths <- lm(survival_months ~ surgery, data=new_cols_cleaned)
summary(surgerySurvivalMonths)

new_cols_cleaned %>%
  add_residuals(surgerySurvivalMonths, "resid") %>%
  ggplot(aes(x=surgery)) +
  geom_point(aes(y=resid)) +
  labs(x="Surgical Procedure", y="Residuals") +
  theme_minimal()

new_cols_cleaned %>%
  add_residuals(surgerySurvivalMonths, "resid") %>%
  ggplot(aes(sample=resid)) +
  geom_qq() +
  theme_minimal()

# BASELINE 2: SURGERY VERSUS DISEASE MONTHS

surgeryDiseaseMonths <- lm(survival_months ~ surgery, data=new_cols_cleaned)
summary(surgeryDiseaseMonths)

new_cols_cleaned %>%
  add_residuals(surgeryDiseaseMonths, "resid") %>%
  ggplot(aes(x=surgery)) +
  geom_point(aes(y=resid)) +
  labs(x="Surgical Procedure", y="Residuals") +
  theme_minimal()

new_cols_cleaned %>%
  add_residuals(surgeryDiseaseMonths, "resid") %>%
  ggplot(aes(sample=resid)) +
  geom_qq() +
  theme_minimal()

# BASELINE 3: SURGERY VERSUS SURVIVAL STATUS

surgerySurvivalStatus <- lm(survival_status ~ surgery, data=new_cols_cleaned)
summary(surgerySurvivalStatus)

new_cols_cleaned %>%
  add_residuals(surgerySurvivalStatus, "resid") %>%
  ggplot(aes(x=surgery)) +
  geom_point(aes(y=resid)) +
  labs(x="Surgical Procedure", y="Residuals") +
  theme_minimal()

new_cols_cleaned %>%
  add_residuals(surgerySurvivalStatus, "resid") %>%
  ggplot(aes(sample=resid)) +
  geom_qq() +
  theme_minimal()

# BASELINE 4: SURGERY VERSUS DISEASE FREE STATUS

surgeryDiseaseStatus <- lm(disease_free_status ~ surgery, data=new_cols_cleaned)
summary(surgeryDiseaseStatus)

new_cols_cleaned %>%
  add_residuals(surgeryDiseaseStatus, "resid") %>%
  ggplot(aes(x=surgery)) +
  geom_point(aes(y=resid)) +
  labs(x="Surgical Procedure", y="Residuals") +
  theme_minimal()

new_cols_cleaned %>%
  add_residuals(surgeryDiseaseStatus, "resid") %>%
  ggplot(aes(sample=resid)) +
  geom_qq() +
  theme_minimal()

# Best R-squared value: survival_status ~ surgery

step(surgerySurvivalStatus,
     scope = list(lower = survival_status ~ surgery,
                  upper = survival_status ~ surgery + hispanic + race + menopause + tumor_site_counts + age + mutation_count),
     direction = "forward",
     data = new_cols_cleaned)

# Result: survival_status ~ surgery + menopause + hispanic (AIC < 0)

modelSurvivalStatus <- lm(survival_status ~ surgery + menopause + hispanic, 
                          data=new_cols_cleaned)
summary(modelSurvivalStatus)

new_cols_cleaned %>%
  add_residuals(modelSurvivalStatus, "resid") %>%
  ggplot(aes(x=surgery)) +
  geom_point(aes(y=resid)) +
  labs(x="Full Model", y="Residuals") +
  theme_minimal()

new_cols_cleaned %>%
  add_residuals(modelSurvivalStatus, "resid") %>%
  ggplot(aes(sample=resid)) +
  geom_qq() +
  theme_minimal()+
  labs(x = "theoretical", y = "sample")



# Meena

# I think we need to use glm()

# MODELING:
# drop survival_status == 2 so it is a 0/1 variable
# there are only 4 of these, so it shouldn't be a big deal
new_cols_cleaned2 <- new_cols_cleaned |>
  filter(
    survival_status %in% c(0,1)
  )

# check survival_status is 0/1
unique(new_cols_cleaned2$survival_status)
nrow(new_cols_cleaned2) # 1108 before dropping survival_status == 2
sum(new_cols_cleaned2$survival_status == 2)



# get best model using AIC
glm_starting_model <- glm(formula = survival_status ~ surgery, 
                          family = binomial(link = "logit"), 
                          data = new_cols_cleaned2)
step(glm_starting_model,
     scope = list(lower = survival_status ~ surgery,
                  upper = survival_status ~ surgery + hispanic + race + menopause + tumor_site_counts + 
                    age + mutation_count+ disease_months),
     direction = "forward",
     data = new_cols_cleaned2)



# test glm model
glm_model <- glm(formula = survival_status ~ surgery + menopause + hispanic + 
                   disease_months + age + race + tumor_site_counts, 
                 family = binomial(link = "logit"),
                 data = new_cols_cleaned2)
summary(glm_model)

# qqplot
new_cols_cleaned2 |>
  add_residuals(glm_model, "resid3")|>
  ggplot(aes(sample = resid3))+
  geom_qq()+
  geom_qq_line()+
  labs(x = "theoretical", y = "sample")



# evaluate using confusion matrix
predicted = new_cols_cleaned2$survival_status

cm <- confusionMatrix(data = predicted, reference = actual, positive = "Yes")


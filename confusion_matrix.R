library(tidyverse)
library(modelr)
library(caret)
library(car)
library(modelr)
dataRaw <- read_tsv("~/Downloads/brca_tcga_clinical_data.tsv")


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





# for modeling: replace status codes with their numeric indicators
new_cols_cleaned$disease_free_status <- as.numeric(
  sub(":.*", "", new_cols_cleaned$disease_free_status))
new_cols_cleaned$survival_status <- as.numeric(
  sub(":.*", "", new_cols_cleaned$survival_status))
# for readability
new_cols_cleaned$menopause <- sub(" .*", "", new_cols_cleaned$menopause)





# Partition data: train, test, validate
set.seed(2)
parts<- resample_partition(new_cols_cleaned2,
                                    p=c(train=0.6,
                                        valid=0.2,
                                        test=0.2))
train_data <- as.data.frame(parts$train)
valid_data <- as.data.frame(parts$valid)
test_data <- as.data.frame(parts$test)



# Training
fit_t <-  glm(formula = survival_status ~ surgery + menopause + hispanic + 
                 disease_months + age + race + tumor_site_counts , 
               family = binomial(link = "logit"),
               data = train_data)



# Predictions
predicted <- predict(fit_t, newdata = test_data, type = "response")
predicted_factor <- factor(
        ifelse(predicted > 0.5, 1, 0), levels = c(0,1)
          )
actual <- factor(
      test_data$survival_status, levels = c(0,1)
      )



# Evaluate using confusion matrix
cm <- confusionMatrix(data = predicted_factor,
                      reference = actual, 
                      )
cm




```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
library(tidyverse)
```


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
```{r surgeryvsmonths}
# surgery vs survival months
brca %>%
  ggplot(aes(x = surgery, y = survival_months)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# surgery vs disease free months
brca %>%
  ggplot(aes(x = surgery, y = disease_months)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

```

```{r age/mutationvsmonths}

# age vs survival months
brca %>%
  ggplot(aes(x = age, y = survival_months)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")

# age vs disease free months

brca %>%
  ggplot(aes(x = age, y = disease_months)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")

# mutation count vs survival month

brca %>%
  ggplot(aes(x = log_mutation, y = survival_months)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")

# mutation ct vs disease free month

brca %>%
  ggplot(aes(x = log_mutation, y = disease_months)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")

```

```{r allthreevssurvival}

# surgery vs status

surgery_status <- brca %>%
  filter(!is.na(survival_status)) %>%
  group_by(surgery) %>%
  count(survival_status) %>%
  mutate(proportions = n/sum(n))

surgery_status %>%
  ggplot(aes(x = surgery, y = proportions, fill = survival_status)) +
  geom_col(position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#age vs status

brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = age)) +
  geom_boxplot()

# mutation ct vs status

brca %>%
  filter(!is.na(survival_status))%>%
  ggplot(aes(x = survival_status, y = log_mutation)) +
  geom_boxplot()

```
```{r predictorrelationship}
# for caroline to know if the variables overlap

# age vs surgery
brca %>%
  ggplot(aes(x = surgery, y = age)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# mutation ct vs surgery
brca %>%
  ggplot(aes(x = surgery, y = log_mutation)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# age vs mutation ct

brca %>%
  ggplot(aes(x = age, y = log_mutation)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm")

write_csv(brca, "cleaned_surgery_mutation_age.csv")
  

```

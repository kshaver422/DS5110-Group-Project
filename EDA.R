# DS5110 Group Project
# Contributors:Meena Ropp, Saniya Sabharwal, Kaitlyn Shaver, Ann Titus, Caroline Vanderlee
# Date of Last Edit: 12/08

library(readr)
library(tidyr)
library(dplyr)
library(ggplot2)

data<-read.delim("C:/Users/saniy/Documents/Fall 2026/Essentials of Data Science/brca_tcga_clinical_data.tsv")
#Remove the few patients who do not have breast cancer
breastdata <- data[data$Cancer.Type == "Breast Cancer", ]

#clean data
cleandata<-breastdata[,c("Patient.ID", "Disease.Free..Months.",
                         "Surgical.procedure.first", "ER.Status.By.IHC", 
                         "PR.status.by.ihc", "IHC.HER2", "Overall.Survival..Months.")]

#disease free months by surgical procedure
ggplot(cleandata,aes(x=Surgical.procedure.first, y=Disease.Free..Months., 
                     fill=Surgical.procedure.first))+
  geom_boxplot()+
  labs(x="Type of Surgical Procedure", y="Number of Months Disease Free",
       title="Disease-free Months by Surgical Procedure Type")+
  theme(legend.position = "none")
#Just curious to see how many patients of each type we have
table(cleandata$Surgical.procedure.first, useNA = "ifany")
#Tbh I dont see a big difference here unfortunately (also checked OS and it looks similar)

# Receptor status vs disease free months
cleandata$Disease.Free..Months. <- suppressWarnings(as.numeric(as.character(cleandata$Disease.Free..Months.)))

#Put the three receptors into long format so they can be plotted side by side
receptordata <- cleandata %>%
  select(Patient.ID, Disease.Free..Months., ER.Status.By.IHC, PR.status.by.ihc, IHC.HER2) %>%
  rename(ER = ER.Status.By.IHC, PR = PR.status.by.ihc, HER2 = IHC.HER2) %>%
  pivot_longer(cols = c(ER, PR, HER2), names_to = "Receptor", values_to = "Status") %>%
  #Keep only patients with a disease free time and a clear Positive/Negative result
  #(drops NA, "Indeterminate", "Equivocal", etc.)
  filter(!is.na(Disease.Free..Months.), Status %in% c("Positive", "Negative")) %>%
  mutate(Receptor = factor(Receptor, levels = c("ER", "PR", "HER2")),
         Status = factor(Status, levels = c("Negative", "Positive")))

#Boxplots
ggplot(receptordata, aes(x = Status, y = Disease.Free..Months., fill = Status)) +
  geom_boxplot() +
  facet_wrap(~Receptor) +
  scale_fill_manual(values = c("Negative" = "#E07B6A", "Positive" = "#6A9FD8")) +
  labs(x = "Receptor Status (IHC)", y = "Number of Months Disease Free",
       title = "Disease-free Months by Receptor Status") +
  theme(legend.position = "none")

#Just curious to see how many patients of each type we have
table(receptordata$Receptor, receptordata$Status)

#---- Statistical tests ----
#Receptor status vs disease free months: two-sample t-tests
ttest_results <- lapply(c("ER", "PR", "HER2"), function(r) {
  sub <- receptordata[receptordata$Receptor == r, ]
  t.test(Disease.Free..Months. ~ Status, data = sub)   #Welch test (default, unequal variances)
})
names(ttest_results) <- c("ER", "PR", "HER2")
ttest_results

#Summary table of the t-tests
data.frame(
  Receptor = names(ttest_results),
  Mean_Negative = sapply(ttest_results, function(x) unname(x$estimate[1])),
  Mean_Positive = sapply(ttest_results, function(x) unname(x$estimate[2])),
  t = sapply(ttest_results, function(x) unname(x$statistic)),
  p_value = sapply(ttest_results, function(x) x$p.value),
  row.names = NULL
)

#One-way ANOVA: disease free months by surgical procedure
surgdata <- cleandata[!is.na(cleandata$Surgical.procedure.first) &
                        !is.na(cleandata$Disease.Free..Months.), ]
surg_anova <- aov(Disease.Free..Months. ~ Surgical.procedure.first, data = surgdata)
summary(surg_anova)

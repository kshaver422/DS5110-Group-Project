# DS5110 Group Project
# Contributors:Meena Ropp, Saniya Sabharwal, Kaitlyn Shaver, Ann Titus, Caroline Vanderlee
# Date of Last Edit: 11/19

#Load Dataset
library(readr)
data<-read.delim("~/Downloads/brca_tcga_clinical_data.tsv")
#Remove the few patients who do not have breast cancer
breastdata <- data[data$Cancer.Type == "Breast Cancer", ]
#Isolate Columns of interest
cleandata<-breastdata[,c("Patient.ID", "Disease.Free..Months.",
                         "Surgical.procedure.first", "ER.Status.By.IHC", 
                         "PR.status.by.ihc", "IHC.HER2", "Overall.Survival..Months.")]
#Make boxplots for disease free months by surgical procedure
library(ggplot2)
ggplot(cleandata,aes(x=Surgical.procedure.first, y=Disease.Free..Months., 
                     fill=Surgical.procedure.first))+
  geom_boxplot()+
  labs(x="Type of Surgical Procedure", y="Number of Months Disease Free",
         title="Disease-free Months by Surgical Procedure Type")+
  theme(legend.position = "none")
#Just curious to see how many patients of each type we have
table(cleandata$Surgical.procedure.first, useNA = "ifany")
#Tbh I dont see a big difference here unfortunately (also checked OS and it looks similar)

## Saniya's Part
#---- Receptor status vs disease free months ----
#load libraries
library(dplyr)
library(tidyr)
library(ggplot2)

#this prevented errors
read_cbio <- function(path) {
  lines <- readLines(path, warn = FALSE)
  header_row <- which(!startsWith(lines, "#"))[1]
  read.delim(path, skip = header_row - 1, check.names = FALSE,
             na.strings = "", quote = "", comment.char = "")
}

#read in data
patient <- read_cbio(file.path ("C:/Users/saniy/Documents/Fall 2026/Essentials of Data Science/brca_tcga/data_clinical_patient.txt"))
samples <- read_cbio(file.path ("C:/Users/saniy/Documents/Fall 2026/Essentials of Data Science/brca_tcga/data_clinical_sample.txt"))

print(names(patient)[1:5])
stopifnot("PATIENT_ID" %in% names(patient), "PATIENT_ID" %in% names(samples))

data <- patient %>%
  select(Patient.ID = PATIENT_ID,
         Disease.Free..Months. = DFS_MONTHS,
         Surgical.procedure.first = SURGICAL_PROCEDURE_FIRST,
         ER.Status.By.IHC = ER_STATUS_BY_IHC,
         PR.status.by.ihc = PR_STATUS_BY_IHC,
         IHC.HER2 = IHC_HER2,
         Overall.Survival..Months. = OS_MONTHS) %>%
  inner_join(samples %>% select(Patient.ID = PATIENT_ID, Cancer.Type = CANCER_TYPE),
             by = "Patient.ID") %>%
  distinct(Patient.ID, .keep_all = TRUE)

breastdata <- data[data$Cancer.Type == "Breast Cancer", ]

#cleaned data
cleandata <- breastdata[, c("Patient.ID", "Disease.Free..Months.",
                            "Surgical.procedure.first", "ER.Status.By.IHC",
                            "PR.status.by.ihc", "IHC.HER2", "Overall.Survival..Months.")]

#Make sure disease free months is numeric 
cleandata$Disease.Free..Months. <- suppressWarnings(as.numeric(as.character(cleandata$Disease.Free..Months.)))

#Put the three receptors into long format
receptordata <- cleandata %>%
  select(Patient.ID, Disease.Free..Months., ER.Status.By.IHC, PR.status.by.ihc, IHC.HER2) %>%
  rename(ER = ER.Status.By.IHC, PR = PR.status.by.ihc, HER2 = IHC.HER2) %>%
  pivot_longer(cols = c(ER, PR, HER2), names_to = "Receptor", values_to = "Status") %>%
  #Keep only patients with a disease free time and a clear Positive/Negative result
  #(drops NA, "[Not Available]", "Indeterminate", "Equivocal", etc.)
  filter(!is.na(Disease.Free..Months.), Status %in% c("Positive", "Negative")) %>%
  mutate(Receptor = factor(Receptor, levels = c("ER", "PR", "HER2")),
         Status = factor(Status, levels = c("Negative", "Positive")))

#Boxplots: Negative vs Positive
ggplot(receptordata, aes(x = Status, y = Disease.Free..Months., fill = Status)) +
  geom_boxplot() +
  facet_wrap(~Receptor) +
  scale_fill_manual(values = c("Negative" = "pink", "Positive" = "lightblue")) +
  labs(x = "Receptor Status (IHC)", y = "Number of Months Disease Free",
       title = "Disease-free Months by Receptor Status") +
  theme(legend.position = "none")

#Patients per group
table(receptordata$Receptor, receptordata$Status)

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

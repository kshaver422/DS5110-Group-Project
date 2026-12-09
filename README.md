# DS5110-Group-Project
## Abstract

## brca_tcga_clinical_data.tsv
This file is the raw TSV data file from cBioPortal on Breast Invasive Carcinoma. This file was uploaded to all of the R files in this repository for cleaning and analysis.

## group_project.R
This R file contains the initial code for exploratory data analysis. Our group was originally planning on modeling a correlation between factors such as Surgical Procedure and Receptor Status and Disease Free Months before pivoting to Survival Status. This file does initial cleaning to isolate variables of interest and then outputs two boxplots which are then analyzed using ANOVA. There was no statistical difference in Disease Free Months by Surgical Procedure Type or by receptor status.

## variable_cleaning.R
As the title says, this R file contains the code for data cleaning and exploration of top candidate predictor variables. It isolates the variables of interest, and addresses the NA values by replacing them with Unknown if categorical and the median if a value. For survival status the living and deceased text was converted to a 0/1 factor variable. Column plots for survival status were made by race, menopause status, number of tumor sites, Hispanic, surgery type, age, mutation count, disease free months, and receptor status.

## modeling.R

## confusion_matrix.R

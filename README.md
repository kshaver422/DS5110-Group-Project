# DS5110-Group-Project
## Abstract
Breast cancer is among the most common cancers in women, and identifying the factors that influence breast cancer survival can inform treatment decisions, particularly because tumors differ in their expression of key receptors such as ER, PR, and HER2. Using clinical data from 1,108 TCGA breast cancer patients (via cBioPortal), we build a logistic regression model in R to predict overall survival status. After cleaning the data, we screened eleven candidate predictors, The receptor variables showed no visible relationship with survival and were dropped. Forward selection by AIC retained surgical procedure, menopause status, disease-free months, and tumor site count. We trained the model on 80% of our data and tested it on the remaining 20%. Accuracy was .626, balanced accuracy was .629, and AUC was .576. The precision was .964 for predicted survivors and .097 for predicted non-survivors. Clinical and demographic variables alone only discriminate survival slightly better than chance, so more data and varying methods are needed.

## brca_tcga_clinical_data.tsv
This file is the raw TSV data file from cBioPortal on Breast Invasive Carcinoma. This file was uploaded to all of the R files in this repository for cleaning and analysis.

## EDA.R
This R file contains the initial code for exploratory data analysis. Our group was originally planning on modeling a correlation between factors such as Surgical Procedure and Receptor Status and Disease Free Months before pivoting to Survival Status. This file does initial cleaning to isolate variables of interest and then outputs two boxplots which are then analyzed using ANOVA. There was no statistical difference in Disease Free Months by Surgical Procedure Type or by receptor status.

## variable_cleaning.R
As the title says, this R file contains the code for data cleaning and exploration of top candidate predictor variables. It isolates the variables of interest, and addresses the NA values by replacing them with Unknown if categorical and the median if a value. For survival status the living and deceased text was converted to a 0/1 factor variable. Column plots for survival status were made by race, menopause status, number of tumor sites, Hispanic, surgery type, age, mutation count, disease free months, and receptor status.

## modeling.R
This R file contains experimental models for predicting cancer survival. Using the step() function with the preliminary model survival_status ~ surgery, we used forward selection to generate the model with the lowest AIC score. This file also includes a series of graphs to perform model diagnostics.

## confusion_matrix.R
This R file contains our final model: 

survival_status ~ surgery + menopause + disease_months + tumor_site_counts

It also includes code for partitioning the cleaned data, fitting the logistic regression model, and generating a confusion matrix based on the predicted and actual survival status values. After observing a class imbalance in the survival status variable, we oversampled the minority class, "Deceased", and refit the model and regenerated the confusion matrix.  

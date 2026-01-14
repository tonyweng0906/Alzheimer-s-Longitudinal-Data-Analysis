# Alzheimer's Disease MRI Analysis Project

## 📊 Project Overview
This project analyzes longitudinal MRI data from Alzheimer's disease patients to understand cognitive decline progression, identify risk factors, and develop predictive models for dementia conversion. The study employs mixed-effects models to account for repeated measurements and individual variability in patient data.

## 🎯 Research Objectives
1. Understand the progression patterns of Alzheimer's disease
2. Identify factors influencing dementia status (age, gender, education, SES)
3. Examine correlations between demographic variables and Alzheimer's disease
4. Predict dementia/Alzheimer's progression
5. Determine differences between Converted patients and other groups

## 📁 Dataset
**Source**: [MRI and Alzheimer's Dataset from Kaggle](https://www.kaggle.com/datasets/jboysen/mri-and-alzheimers)

**Size**: 373 longitudinal records from approximately 150 patients

**Key Variables**:
- **Group**: Demented/Nondemented/Converted
- **Cognitive Measures**: MMSE (0-30), CDR (0-3)
- **MRI Measurements**: nWBV, eTIV, ASF
- **Demographics**: Age, Gender, EDUC (years), SES (1-5)
- **Time Variables**: Visit number, MR Delay

## 🔬 Key Variables Explained
- **CDR (Clinical Dementia Rating)**: 0=No dementia, 0.5=Very mild, 1=Mild, 2=Moderate, 3=Severe
- **MMSE (Mini-Mental State Examination)**: 27+=Normal, 24-26=MCI, 23-=Possible dementia
- **nWBV (Normalized Whole Brain Volume)**: Ratio of brain parenchyma to intracranial volume
- **eTIV (Estimated Total Intracranial Volume)**: Reference for brain size normalization
- **ASF (Atlas Scaling Factor)**: Individual-to-template brain volume ratio

## 🛠️ Technical Implementation

### Dependencies
```r
# Required R packages
install.packages(c("tidyverse", "ggplot2", "knitr", "dplyr", "lubridate",
                   "caret", "skimr", "lme4", "lmerTest", "corrplot",
                   "spida2", "nlme", "ggeffects", "gridExtra"))

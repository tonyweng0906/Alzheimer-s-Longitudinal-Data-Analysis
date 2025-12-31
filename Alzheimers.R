#' ---
#' title: "Research on MRI and Alzheimer's"
#' author: "Xin Weng"
#' date: "06/12/2025"
#' output:
#'   pdf_document: 
#'     latex_engine: xelatex  
#'     toc: true
#'     toc_depth: 3
#' ---
#' Last updated on: `r format(Sys.time(), '%B %d, %Y at %H:%M')`
#'
#' # Instructions
#'
#' Alzheimer's disease research is an indispensable focus for the middle-aged and elderly population.
#' With the growing severity of population aging, coupled with physiological/disease
#'  factors and lifestyle/environmental influences, Alzheimer's disease 
#'   has become increasingly prevalent.
#'  
#' In this study, researchers investigated approximately 150 patients.
#'  Each patient underwent at least two dementia diagnostic assessments, 
#'  with an interval of over one year between evaluations. While some patients 
#'  maintained either a dementia or non-dementia status throughout, a small 
#'  number transitioned from non-dementia to dementia status. The study aims 
#'  to predict the possibility of Alzheimer's disease progression using 
#'  specialized medical data collected during each assessment.
#'    
#' The goals of this project are:
#' 
#' 1. Understand the progression of Alzheimer's diseases.  
#' 2. What factors influence in Alzheimer's diseases  
#'  status? (e.g., physiological indicators like age, gender, etc.)  
#' 3. Do demographic variables (e.g., educational attainment, SES) correlate
#'  with Alzheimer's disease?  
#' 4. Can you predict dementia? Alzheimer’s?  
#' 5. Determine the difference between the Converted group and other groups, 
#' and find some clues to determine whether a patient will convert from 
#' non-dementia to dementia  
#' 
#'
#+ setup_options_1, include=FALSE
library(tidyverse)
library(ggplot2)
library(knitr)
library(dplyr)
library(lubridate)  
library(caret)   
library(skimr)
library(lme4)
library(lmerTest)
library(corrplot)
setwd('C:/Users/翁歆/Desktop/MATH6642/Project MBI')
df<-read.csv('oasis_longitudinal.csv')
#'
#' 
#' # Description of Dataset
#' 
#' 
#' ## Data variables
#'  
#'  \begin{verbatim}
#'  
#'  Subject ID               Unique Subject identification  
#'  MRI ID                   MRI Exam Identification
#'  Group                    Class (Demented/Nondemented/Converted)
#'  Visit                    Visit Order
#'  MR Delay                 Delay time since last test
#'  Gender                   Gender
#'  Hand                     Handedness
#'  Age                      Years of Age
#'  EDUC                     Years of Education
#'  SES                      Socioeconomic Status (Lowest: 5, Highest: 1)
#'  MMSE                     Mini Mental State Examination
#'  CDR                      Clinical Dementia Rating
#'  eTIV                     Estimated total intracranial volume
#'  nWBV                     Normalize Whole Brain Volume
#'  ASF                      Atlas Scaling Factor
#'  
#'  \end{verbatim}
#'
#' ## Variable explanation
#' 1. **CDR**(Clinical Dementia Rating) scoring criteria:  
#'    **0**: No dementia  
#'    **0.5**: Very mild dementia (possibly early AD)  
#'    **1**: Mild dementia  
#'    **2**: Moderate dementia  
#'    **3**: Severe dementia  
#' 2. **MMSE**(Mini-Mental State Examination) scoring criteria:  
#'    **Range**: 0-30  
#'    **27+**: Normal  
#'    **24-26**: Mild cognitive impairment (MCI)  
#'    **23-**: Possible dementia  
#' 3. **nWBV** (Normalized Whole Brain Volume):  
#'    **Definition**: The ratio of brain parenchyma volume to intracranial 
#'    volume.  
#'    **Significance**: AD patients usually show global brain atrophy, and a
#'     decrease in nWBV is significantly associated with disease progression.  
#' 4. **eTIV** (Estimated Total Intracranial Volume):  
#'    **Purpose**: Serves as a standardized reference (e.g., denominator of
#'     nWBV) to eliminate differences in head size between individuals.  
#' 5. **ASF** (Atlas Scaling Factor):  
#'    **Definition**: The volume ratio of the individual brain to the standard
#'     template brain (ASF=1 means a perfect match with the template)
#'  
#'
#+ include=FALSE
head(df)
#' 
#'
#'
#'
#'
summary(df)
#'
#'
#'
#+ include=FALSE
# Check for missing values
colSums(is.na(df))
#'
#' ## Dataset summary
#' 
#' 1. **Dataset Overview:**  
#'    **Sample size**: 373 records  
#'    **Variable type**: Numerical variables/Category variables  
#' 2. **Key Findings:**  
#'    **Patient age**: 60 to 98 years old  
#'    **Years of education (EDUC)**: Range: 6-23 years (median 15 years, mean 
#'    14.6 years), some people have a high level of education (>16 years, accounting for 25%)  
#'    **Socioeconomic status (SES)**: Range: 1~5 (median 2, mean 2.46)  
#'    Different patients have different frequencies of repeated
#'    examinations, and the time intervals are also different.  
#'    **Missing value**: There are 19 missing value of SES and 2 missing value of MMSE  
#'      
#' 
#' # Data Cleaning
#' 
#+ include=FALSE
# View variable types
glimpse(df)
#'
#'
# Convert the Group column to a factor
df$Group <- as.factor(df$Group)
#' 
#' ## Dealing with missing data
#' 
# Median interpolation (for skewed distributions)
df$SES <- ifelse(is.na(df$SES), median(df$SES, na.rm = TRUE), df$SES)
df$MMSE <- ifelse(is.na(df$MMSE), median(df$MMSE, na.rm = TRUE), df$MMSE)
#'  
#' # EDA
#'
#'
#' ## Correlation visualization
#'
#+ echo=FALSE
# Select numeric variable
numeric_data <- df %>% select(Age,EDUC,SES,MMSE,CDR,eTIV,nWBV,ASF)

# Calculate the correlation matrix
cor_matrix <- cor(numeric_data)

# Draw a heat map
corrplot(cor_matrix,
         method = "color",
         order = "hclust",
         tl.col = "black",
         tl.srt = 45,
         addCoef.col = "black",
         tl.cex = 0.8,      
         number.cex = 0.7,
         cl.cex = 0.8)    
#'
#' ## Important Correlation Finding
#' 
#' **EDUC Vs. SES**: Strong negative correlation, with people
#'  who have more years of education generally having higher social status.  
#' **eTIV Vs. ASF**: Strong negative correlation, 
#' $ASF = (\frac{Template/ intracranial/ volume}{eTIV})^{\frac{1}{3}}$  
#' **nWBV Vs. Age**: Strong negative correlation, as the age getting older, 
#' the smaller nWBV (Whole-Brain Volume) people have.  
#' **nWBV Vs. CDR**: Negative correlation, the smaller the Whole-Brain Volume, 
#' the higher the CDR. A higher CDR indicates a higher degree of dementia.  
#' **nWBV Vs. MMSE**: Positive correlation, higher Whole-Brain Volume represents
#'  a higher MMSE, and the higher the MMSE, the higher the cognitive level.  
#'
#'
#'
#'
#' ## Distribution of variable
#'
#'
#+ setup_options_2, include=FALSE
library(spida2)
#'
#' This dataset contains 373 observations, including 15 variables, covering
#' demographic information, cognitive assessment indicators, and medical treatment status:
#' 
#' **Group**: The data are divided into three categories according to cognitive status:
#'  Nondemented, Demented and Converted (later developed into dementia). 
#'  Most people are non-demented.  
#' **Gender**: The ratio of men to women is relatively balanced, with slightly more women than men.  
#' **Visits**: The number of visits is discretely distributed, 
#' concentrated between 1 and 3 times, and very rarely reaches 5 times.  
#' **MR.Delay** (delay time): right-skewed distribution,
#'  a few extreme values are delayed by more than 2000 days.
#' 
#+ echo=FALSE
xqplot(df[c("Group","Visit","MR.Delay","Gender","Age","EDUC","SES","MMSE","CDR","nWBV")])
#'
#'
#' Scatter plot of nWBV (normalized brain volume) vs. MMSE (cognitive score) by Group, 
#' with a smooth trend line added within each group.  
#' 
#'
#+ echo=FALSE
options(warn = -1) 
xyplot(nWBV ~ MMSE | Group, data = df, 
       type = c("p", "smooth"), 
       auto.key = TRUE)
options(warn = 0) 
#'
#' An interesting phenomenon: Most non-demented and Converted patients 
#' have a generally higher MMSE. The comparison between their Normalized Whole Brain Volume 
#' and MMSE is not very significant. However, the MMSE and nWBV indicators of 
#' demented patients show a certain positive correlation.
#' 
#' 
#' Here are the changes in CDR of all Converted patients during multiple examinations.
#+ echo=FALSE
xyplot(CDR ~ Visit | Subject.ID, data = subset(df, Group == "Converted"),
       type = "b" ,
       main = "CDR Score Change Over Visits in Converted patients")
#'
#'
#'
#' This is the relationship between the age of all patients and nWBV 
#' compare the three different groups.
#' It can be clearly seen that there is a positive correlation trend.  
#+ echo=FALSE
ggplot(df, aes(x = Age, y = nWBV, color = Subject.ID)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ Group) +
  theme(legend.position = "None")
#'
#' # Modeling
#'
#'
#'
#' ## Model 1: Linear Mixed Models
#'
#+ include=FALSE
library(nlme)
#'
#'
#' Exploring the relationship between CDR and other patient variables
#' 
#' Below is the process of modeling a mixed model for CDR and other variables.  
#' Note that the **MMSE** was not included because the MMSE and CDR measure similar 
#' cognitive functions and may dilute other variables.  
#' Use p-value and anova test to find the most suitable model  
#'
# random effect of Patient ID
model_lmm1 <- lme(CDR ~ Age+Gender+EDUC +SES+eTIV+nWBV+ASF ,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm1)
#'
#' P-value of ASF is much greater than 0.05, so try to remove ASF in modeling
#'
#Remove ASF
model_lmm2 <- lme(CDR ~ Age+Gender+EDUC +SES+eTIV+nWBV ,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm2)
#'
#' $H_{0}$: There is no significant difference in the goodness of fit between the two models  
#' $H_{1}$: The goodness of fit of the complex model (model_lmm1) is 
#' significantly better than that of the simplified model (model_lmm2)  
#' 
anova(model_lmm1, model_lmm2)
#' 
#' Anova test shows that p-value = 0.8094, greater than 0.05,which cannot reject $H_{0}$, so choose
#' to use simpler model (model_lmm2)  
#'
#' Continue the process and try to remove eTIV
#' 
#Remove eTIV
model_lmm3 <- lme(CDR ~ Age+Gender+EDUC +SES+nWBV ,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm3)

anova(model_lmm2, model_lmm3)
#' Anova test shows that p-value = 0.2184, greater than 0.05, which cannot reject $H_{0}$, so choose
#' to use more simple model (model_lmm3)  
#' 
#' Try to remove SES
#' 
# Remove SES
model_lmm4 <- lme(CDR ~ Age+Gender+EDUC+nWBV ,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm4)

anova(model_lmm3, model_lmm4)
#' Anova test shows that p-value = 0.4555, greater than 0.05, which cannot reject $H_{0}$, so choose
#' to use more simple model (model_lmm4)  
#' 
#' Try to remove Gender
#' 
# Remove Gender
model_lmm5 <- lme(CDR ~ Age+EDUC+nWBV,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm5)

anova(model_lmm4, model_lmm5)
#' Anova test shows that p-value = 0.2737, greater than 0.05, which cannot reject $H_{0}$, so choose
#' to use more simple model (model_lmm5)  
#' 
#' Since there are no more variables to remove, terminate the process.
#' 

#' 
#' Try to remove EDUC and see what happens
#' 
# Try to Remove EDUC
model_lmm6 <- lme(CDR ~ Age+nWBV ,random = ~ 1 | Subject.ID, 
                  data=df, method = "ML")
summary(model_lmm6)
anova(model_lmm5, model_lmm6)
#' 
#' The p-value = 0.0366, which is less than 0.05, so we reject $H_{0}$, choose the 
#' model have better fit(model_lmm5)
#' 
#' Next, try to compare different fixed effect: 
#' 
# Compare fixed effect
# final_model_lmm <- lme(CDR ~ Age+EDUC+nWBV ,random = ~ Age | Subject.ID, 
#                       data=df, method = "REML",
#                       control = lmeControl(maxIter = 500, msMaxIter = 500))
# Error:  cannot convergence
#'
#' The model does not converge, so use original fixed effect 
#' 
#' 
# Polt 
plot(resid(model_lmm5), main = "Residuals")
qqnorm(resid(model_lmm5)); qqline(resid(model_lmm5))
#' 
#' Considering that the patient underwent multiple measurements and the time
#'  intervals between each measurement were not consistent, other models will 
#'  be tried later.  
#'
#'
#' 
#'
#' To explore the relationship between nWBV and patient age and social status and EDUC
#'
model_lmmnWBV1 <- lme(nWBV ~ Age + EDUC+  SES ,random = ~ 1 | Subject.ID, 
                  data=df)

summary(model_lmmnWBV1)

#'
#' Using the same method, we removed the insignificant variables.
#'
model_lmmnWBV2 <- lme(nWBV ~ Age + SES ,random = ~ 1 | Subject.ID, 
                      data=df)

summary(model_lmmnWBV2)
#'
#' Final model 
#'
model_lmmnWBV3 <- lme(nWBV ~ Age  ,random = ~ 1 | Subject.ID, 
                      data=df)

summary(model_lmmnWBV3)
#'
#' The relationship between nWBV and patient social status and Education years is not signification 
#' 

#'
#' ## Model 2: Non-linear Mixed model 
#'
#' To verify whether age has a nonlinear relationship with nWBV, 
#' MR.Delay was used as a fixed effect covariate. Since the data were not
#'  uniform, a nonlinear mixed model was used for modeling.
#' 
#' 
#+ echo=FALSE
library(ggplot2)
ggplot(df, aes(Age, nWBV)) + 
  geom_point() + 
  geom_smooth(method = "nls", 
              formula = y ~ b0 + b1 * exp(-a * x),
              method.args = list(start = list(b0 = 0.5, b1 = 0.5, a = 0.05)),
              se = FALSE)
#'
#' Estimating initial values through polt
#'
# Use nlme fitting: nWBV = b0 + b1 * exp(-a * Age)
model_nlme1 <- nlme(
  nWBV ~ b0 + b1 * exp(-a * Age),           
  data = df,
  fixed = list(b0 ~ 1+sqrt(MR.Delay),
               b1 ~ 1+sqrt(MR.Delay),
               a ~ 1),                         
  random = list(Subject.ID = b0 ~ 1),               
  start = list(fixed = c(0.78, -0.005, 0.5, 0 , 0.05)),
  control = list( maxIter = 100, 
                  returnObject = TRUE),
)

summary(model_nlme1)
#' 
#' Since MR.Delay is not significant as a fixed effect covariate of b1,
#' try to remove it and perform a new modeling.
#' 
# 2
model_nlme2 <- nlme(
  nWBV ~ b0 + b1 * exp(-a * Age),           
  data = df,
  fixed = list(b0 ~ 1+sqrt(MR.Delay),
               b1 ~ 1,
               a ~ 1),                         
  random = list(Subject.ID = b0 ~ 1),               
  start = list(fixed = c(0.78, 0, 0.5 , 0.01)),
  control = list( maxIter = 100, 
                  returnObject = TRUE),
)

summary(model_nlme2)

anova(model_nlme1,model_nlme2)
#' 
#' p-value = 0.5837, greater than 0.05, so use more simple model. 
#' 
#' 
#' Since a is not significant, try removing it and using value 
#' 0.01 to see if the model performs better.
#' 
# 3
model_nlme3 <- nlme(
  nWBV ~ b0 + b1 * exp(-0.01 * Age),           
  data = df,
  fixed = list(b0 ~ 1+sqrt(MR.Delay),
               b1 ~ 1),                         
  random = list(Subject.ID = b0 ~ 1),               
  start = list(fixed = c(0.78, 0,0.5)),
  control = list( maxIter = 100, 
                  returnObject = TRUE),
)

summary(model_nlme3)

anova(model_nlme2,model_nlme3)
#' 
#' The p-value is not significant, and the model has been improved,
#' This shows that this data may not have a very significance non-linear relationship
#' between nWBV and Age
#' 
plot( model_nlme3, resid(. , type = 'p') ~ fitted(.))
qqnorm(resid(model_nlme3)); qqline(resid(model_nlme3))
#'
#' The Q-Q plot of this model looks much better than the previous one  
#'
#'
#' ## Model 3: Converted VS. Non-Demented/Demented
#'
#' Observe the differences between patients who converted and others who 
#' remain in the demented and non-demented state
#' 

# 1. MMSE change rate difference
mmse_model <- lmer(MMSE ~ Visit * Group + Age + EDUC + (1 | Subject.ID), data = df)
summary(mmse_model)
#'
#'
#'
#+ echo=FALSE
library(ggeffects)
# Visualization of prediction results
mmse_effects <- ggpredict(mmse_model, terms = c("Visit", "Group"))
plot(mmse_effects) 
#'
#'
#'
# 2. nWBV change rate difference
nwbv_model <- lmer(nWBV ~ Visit * Group + Age + EDUC + (1 | Subject.ID), data = df)
summary(nwbv_model)
#'
#'
#+ echo=FALSE
nwbv_effects <- ggpredict(nwbv_model, terms = c("Visit", "Group"))
plot(nwbv_effects)
#'
#'
# 3.CDR change rate difference
cdr_model <- lmer(CDR ~ Visit * Group + Age + EDUC + (1 | Subject.ID), data = df)
summary(cdr_model)
#'
#'
#'
#+ echo=FALSE
cdr_effects <- ggpredict(cdr_model, terms = c("Visit", "Group"))
plot(cdr_effects)
#'
#'
#'
#' # Summary
#' 
#' This project used three mixed-effect models to explore the relationship 
#' between cognitive function (CDR, MMSE) and brain structure index (nWBV) 
#' in patients with Alzheimer's disease (AD), as well as the influence of 
#' time and demographic factors. The following are the main findings:  
#' 
#' 1. Clinical Dementia Rating (CDR) Model:  
#'  **Model type**: Linear mixed effects model   
#'  **Key findings**:  
#'    a. **Age** increases the severity of dementia ($\beta$=-0.009, p=0.0139)  
#'    b. Those with higher **years of education (EDUC)** had lower CDR scores
#'     ($\beta$=-0.019, p=0.039), suggesting that education may have a protective effect.  
#'    c. **Brain volume (nWBV)** was significantly negatively correlated with CDR
#'     ($\beta$=-4.945, p<0.001). The more severe the brain atrophy, the higher the 
#'     degree of dementia.**This is the most representative indicator.**  
#'    d. **Random effects**: Inter-individual differences (Subject.ID) explained
#'     part of the variance (SD=0.31), and the model fit was good (AIC=53.96).  
#'     
#' 2. Model of nonlinear changes in brain volume (nWBV):  
#'  **Model type**: Nonlinear mixed effects model  
#'  **Key findings**:  
#'    a. **Age** and **nWBV** show an exponential decay relationship, which is consistent with the
#'      expectation that brain volume shrinks faster with age.  
#'    b. **Random effects**: Baseline brain volume varied  between 
#'    individuals (SD = 0.03), and the model fit is good (AIC = -1987.4)  
#'  
#' 3. Converted VS. Non-Demented/Demented model:  
#'  **Model type**: Linear mixed model  
#'    1. **Group differences in changes in brain volume (nWBV)**:  
#'       a. Overall brain volume decreased significantly over time
#'      ($\beta$=-6.83e-3, p=1.57e-5), but the rate of decline was slower in the 
#'       non-demented group (Visit:GroupNondemented $\beta$=6.06e-3, p=0.0002)  
#'       b. The rate of decline in the dementia group was not significantly different
#'      from the baseline (Visit: GroupDemented p=0.37), suggesting that their 
#'      brain atrophy has entered a stable acceleration period.  
#'       c. The Converted group may be somewhere in between.  
#'    2. **Changes of clinical dementia rating (CDR) between groups**:  
#'       a. The CDR of the Converted group increased significantly over time
#'      ($\beta$=0.178, p<0.05). In contrast, the rate of increase in the dementia 
#'      group and the non-dementia group was much slower than that in the 
#'      Converted group.  
#'       b. The dementia group had a relatively low level of CDR rise rate
#'     (Visit:GroupDemented, $\beta$ = -0.1052), while the non-dementia 
#'     group had basically no change (Visit:GroupNondemented, $\beta$ = -0.178)  
#'    3. **Changes of Mini-Mental State Examination (MMSE)**:  
#'       a. The MMSE in the dementia group decreased significantly over time 
#'      (Visit:GroupDemented $\beta$=-0.83, p=0.023), while there was no change in 
#'      the non-dementia group (p=0.13), which was consistent with the results 
#'      of nWBV and CDR.  
#'    4. **Converted VS. Non-Demented/Demented summary**:  
#'       a. Compared with the other groups, the baseline level of the Converted group
#'      was basically the same as that of the non-dementia group, but the decline
#'      rate of nWBV and MMSE in the Converted group was significantly higher 
#'      than that of the other two groups, and the increase rate of CDR was also
#'       significantly higher than that of the other two groups. The model 
#'       results meets expectations.  
#'    
#' 
#' # References
#' 
#' Dataset: 
#' MRI and Alzheimers, https://www.kaggle.com/datasets/jboysen/mri-and-alzheimers/data?select=oasis_longitudinal.csv
#' 



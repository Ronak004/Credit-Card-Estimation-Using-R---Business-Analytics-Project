# Credit Card Approval Estimation (R Analytics)

## Overview
This project builds a credit card approval prediction workflow in R, combining data cleaning, exploratory analysis, class imbalance handling, and supervised modeling. The final solution compares Logistic Regression and CART to support automated, data-driven credit application screening. :contentReference[oaicite:0]{index=0}

## Tech Stack
- R
- tidyverse (dplyr, ggplot2)
- data.table
- ROSE (class imbalance handling)
- rpart + rpart.plot (CART modeling and visualization)
- caTools (train-test split)

Files:
- `Credit Card Estimation R Code.R`
- `Credit Card Estimation_Business Analytics Report.pdf`

## R Data Analytics Techniques Used
### Data Cleaning and Feature Engineering
- Missing value auditing and removal / replacement logic for key predictors :contentReference[oaicite:1]{index=1}  
- Occupation cleaning rule: mapping pensioner-related cases into a cleaned occupation feature (`Type_Occupation_Cleaned`) :contentReference[oaicite:2]{index=2}  
- Age binning into interpretable groups using `cut()` :contentReference[oaicite:3]{index=3}  

### Exploratory Data Analysis (EDA)
- Proportion plots for approvals and demographic distributions using `ggplot2` :contentReference[oaicite:4]{index=4}  
- Faceted heatmaps of ownership patterns by age group :contentReference[oaicite:5]{index=5}  
- Grouped descriptive statistics using `group_by()` + `summarise()` :contentReference[oaicite:6]{index=6}  

### Modeling and Evaluation
- Balanced imbalanced classes using ROSE synthetic sampling before training :contentReference[oaicite:7]{index=7}  
- CART model training with `rpart()` and pruning using CP tuning + 1-SE style rule :contentReference[oaicite:8]{index=8}  
- Logistic Regression with `glm(..., family = binomial)` and log transforms (`log1p`) for skewed numeric features :contentReference[oaicite:9]{index=9}  
- Train/test split consistency across models for fair comparison :contentReference[oaicite:10]{index=10}  
- Confusion matrix evaluation + accuracy and precision computation :contentReference[oaicite:11]{index=11}  

## Model Comparison (Report Summary)
- Logistic Regression: Accuracy 52.68%, Precision 54.48%  
- CART: Accuracy 57.14%, Precision 58.87% :contentReference[oaicite:12]{index=12}

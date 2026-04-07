---
title: "Random Forest Assignment" 
author: "Richard Adejumola"
date: "2026-03-23"
output:
      html_document:
        toc: true
        number_sections: true
        code_folding: show 
        keep_md: true
---

# Load relevant libraries



# Research objective  

- Using a  using a random forest model, we wish to predict diabetes diagnosis status 

# Data preparation

## Import and clean the data

There were 22 predictors chosen from the variables available from the dataset. These predictors were classified as sociodemographic characteristics, physical health indices, health behaviors, comorbidities, and nutrition. 

``` r
can_path_data <- read.csv("../data/can_path_data.csv")

randomforest_data <- can_path_data %>% 
      select(
        #sociodemographic characteristics, 6
        gender    = SDC_GENDER,
        age       = SDC_AGE_CALC, 
        marital   = SDC_MARITAL_STATUS,
        education = SDC_EDU_LEVEL, 
        income    = SDC_INCOME, 
        employment  = WRK_EMPLOYMENT, 
        
        #physical health indices, 5
        bmi = PM_BMI_SR,
        weight = PM_WEIGHT_SR_AVG,
        height = PM_STAND_HEIGHT_SR_AVG,
        hip_circum = PM_HIP_SR_AVG, 
        waist_circum = PM_WAIST_SR_AVG, 
        
        #comorbidities, 4
        hypertension = DIS_HBP_EVER,
        depression   = DIS_DEP_EVER, 
        diabetes     = DIS_DIAB_EVER,
        anxiety      = DIS_MH_ANXIETY_EVER,
        
        #health behaviors, 5
        ever_drank_alcohol = ALC_EVER, 
        ever_smoked_cigs = SMK_CIG_EVER,
        sleep_time   = SLE_TIME, 
        sendentary_time_wk     = PA_TOTAL_SIT_TIME,
        exercise     = PA_TOTAL_SHORT,
        
        #nurition, 3
        vegetables   = NUT_VEG_QTY,
        fruits       = NUT_FRUITS_QTY,
        juice        = NUT_JUICE_QTY,
        
      ) %>% 
     mutate(
      diabetes = case_when(
        diabetes == 0 ~ 0,
        diabetes == 1 ~ 2,
        diabetes == 2 ~ 1
      ),
      hypertension = case_when(
        hypertension == 0 ~ 0,
        hypertension == 1 ~ 2,
        hypertension == 2 ~ 1
      ),
      depression = case_when(
        depression == 0 ~ 0,
        depression == 1 ~ 2,
        depression == 2 ~ 1
      )) 
  show_col_types = FALSE
```

## Convert categorical variables into factors

``` r
  randomforest_data$marital <- as.numeric(randomforest_data$marital)
  randomforest_data$income <- as.numeric(randomforest_data$income)
  randomforest_data$education <- as.numeric(randomforest_data$education)
  randomforest_data$diabetes <- as.factor(randomforest_data$diabetes)
  randomforest_data$depression <- as.numeric(randomforest_data$depression)
  randomforest_data$hypertension <- as.numeric(randomforest_data$hypertension)
 
  randomforest_data$gender <- as.numeric(randomforest_data$gender)
  randomforest_data$employment <- as.numeric(randomforest_data$employment)
  randomforest_data$ever_drank_alcohol <- as.numeric(randomforest_data$ever_drank_alcohol)
  randomforest_data$ever_smoked_cigs <- as.numeric(randomforest_data$ever_smoked_cigs)
  randomforest_data$anxiety <- as.numeric(randomforest_data$anxiety)
```

## Listwise deletion of missing variables. 

There is a high level of missingness among variables in the analysis dataset. We should consider missing data techniques such as multiple imputation. However, for the sake of practice, listwise deletion was applied. 

``` r
rm_covsum(
  data = randomforest_data, 
  covs = c(
    'bmi',#'weight','height',
    'gender','age','marital','education','income','employment',
    'hypertension','depression','diabetes','ever_drank_alcohol','ever_smoked_cigs',
    'sleep_time',
    'vegetables','fruits','juice','exercise')
  )
```

<table class="table table" style="color: black; margin-left: auto; margin-right: auto; color: black; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;position: sticky; top:0; background-color: #FFFFFF;">  </th>
   <th style="text-align:right;position: sticky; top:0; background-color: #FFFFFF;"> n=41187 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">bmi</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 27.5 (6.2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 26.6 (8.9, 69.4) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 11976 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">gender</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 1.6 (0.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 2 (1, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">age</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 51.5 (10.8) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 52 (30, 74) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">marital</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 1.7 (1.3) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (1, 5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 879 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">education</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 4.5 (1.8) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 4 (0, 7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 875 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">income</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 4.9 (1.7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 5 (1, 8) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 5934 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">employment</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.7 (0.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 1927 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">hypertension</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.5 (0.9) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 1455 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">depression</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.3 (0.7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 4705 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">diabetes</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 0 </td>
   <td style="text-align:right;"> 35577 (89) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 1 </td>
   <td style="text-align:right;"> 1318 (3) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 2 </td>
   <td style="text-align:right;"> 2952 (7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 1340 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">ever drank alcohol</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.9 (0.2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 1470 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">ever smoked cigs</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.5 (0.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 1674 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">sleep time</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 435.9 (75.1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 430 (0, 1390) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 2792 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">vegetables</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2.7 (1.7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 2 (0, 35) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 2549 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">fruits</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2.1 (1.4) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 2 (0, 25) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 2426 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">juice</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.8 (1.1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 44) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 3583 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">exercise</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2574.1 (2656.2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1782 (0, 19278) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Missing </td>
   <td style="text-align:right;"> 6763 </td>
  </tr>
</tbody>
</table>

## Drop obs with missing data and view summary of complete cases

``` r
randomforest_data_no_miss <- drop_na(randomforest_data)

rm_covsum(
  data = randomforest_data_no_miss, 
  covs = c(
    'bmi',#'weight','height',
    'gender','age','marital','education','income','employment',
    'hypertension','depression','diabetes','ever_drank_alcohol','ever_smoked_cigs',
    'sleep_time',
    'vegetables','fruits','juice','exercise')
  )
```

<table class="table table" style="color: black; margin-left: auto; margin-right: auto; color: black; margin-left: auto; margin-right: auto;">
 <thead>
  <tr>
   <th style="text-align:left;position: sticky; top:0; background-color: #FFFFFF;">  </th>
   <th style="text-align:right;position: sticky; top:0; background-color: #FFFFFF;"> n=6160 </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">bmi</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 27.3 (5.9) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 26.5 (10.0, 64.0) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">gender</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 1.5 (0.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (1, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">age</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 50.7 (11.1) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 51 (30, 74) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">marital</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 1.7 (1.3) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (1, 5) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">education</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 4.7 (1.7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 5 (0, 7) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">income</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 4.9 (1.6) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 5 (1, 8) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">employment</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.7 (0.4) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">hypertension</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.5 (0.8) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">depression</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.2 (0.6) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 2) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">diabetes</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 0 </td>
   <td style="text-align:right;"> 5841 (95) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 1 </td>
   <td style="text-align:right;"> 4 (0) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 2 </td>
   <td style="text-align:right;"> 315 (5) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">ever drank alcohol</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 1.0 (0.2) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">ever smoked cigs</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.4 (0.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 0 (0, 1) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">sleep time</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 437.5 (63.7) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 435 (30, 930) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">vegetables</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2.5 (1.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 2 (0, 14) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">fruits</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2.0 (1.3) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 2 (0, 10) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">juice</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 0.9 (1.0) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1 (0, 10) </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <span style="font-weight: bold;">exercise</span> </td>
   <td style="text-align:right;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (sd) </td>
   <td style="text-align:right;"> 2433.0 (2432.5) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (Min,Max) </td>
   <td style="text-align:right;"> 1732.5 (0.0, 19278.0) </td>
  </tr>
</tbody>
</table>

### Examine categorical variables for low sample sizes

Some variables, such as anxiety, education, income, hypertension, and diabetes have levels with low sample sizes. 

``` r
table(randomforest_data_no_miss$diabetes)
```

```
## 
##    0    1    2 
## 5841    4  315
```

``` r
table(randomforest_data_no_miss$marital)
```

```
## 
##    1    2    3    4    5 
## 4607  506  133  237  677
```

``` r
table(randomforest_data_no_miss$income)
```

```
## 
##    1    2    3    4    5    6    7    8 
##   72  312  922 1186 1251 1391  612  414
```

``` r
table(randomforest_data_no_miss$education)
```

```
## 
##    0    1    2    3    4    5    6    7 
##    8   46  972  427 1560  252 1859 1036
```

``` r
table(randomforest_data_no_miss$depression)
```

```
## 
##    0    1    2 
## 5607   40  513
```

``` r
table(randomforest_data_no_miss$hypertension)
```

```
## 
##    0    1    2 
## 4696   24 1440
```

``` r
table(randomforest_data_no_miss$health_rate)
```

```
## < table of extent 0 >
```

``` r
table(randomforest_data_no_miss$gender)
```

```
## 
##    1    2 
## 3221 2939
```

``` r
table(randomforest_data_no_miss$employment)
```

```
## 
##    0    1 
## 1698 4462
```

``` r
table(randomforest_data_no_miss$ever_drank_alcohol)
```

```
## 
##    0    1 
##  271 5889
```

``` r
table(randomforest_data_no_miss$ever_smoked_cigs)
```

```
## 
##    0    1 
## 3561 2599
```

``` r
table(randomforest_data_no_miss$anxiety)
```

```
## 
##    0    1    2 
## 5545  558   57
```

### Merge levels of variables of categorical variables

Levels of the aforementioned variables were merged to improve undersampling in levels of the aforementioned predictors.


``` r
randomforest_data_no_miss <- randomforest_data_no_miss %>% 
     mutate(
      diabetes = case_when(
        diabetes == 0 ~ 0,
        diabetes == 1 ~ 1,
        diabetes == 2 ~ 1
      ),
      hypertension = case_when(
        hypertension == 0 ~ 0,
        hypertension == 1 ~ 1,
        hypertension == 2 ~ 1
      ), 
      depression = case_when(
        depression == 0 ~ 0,
        depression == 1 ~ 1,
        depression == 2 ~ 1
      ),
      anxiety = case_when(
        anxiety == 0 ~ 0,
        anxiety == 1 ~ 1,
        anxiety == 2 ~ 1
      ),
      education = case_when(
        education == 1 ~ 0,
        education == 2 ~ 1,
        education == 3 ~ 1,
        education == 4 ~ 2,
        education == 5 ~ 3,
        education == 6 ~ 4,
        education == 7 ~ 5
      ),
      gender = case_when(
        gender == 1 ~ 0,
        gender == 2 ~ 1
      ),
      income = case_when(
        income == 1 ~ 0,
        income == 2 ~ 0,
        income == 3 ~ 1,
        income == 4 ~ 2,
        income == 5 ~ 3,
        income == 6 ~ 4,
        income == 7 ~ 5,
        income == 8 ~ 6
      ),
      marital = case_when(
        marital == 1 ~ 0,
        marital == 2 ~ 1,
        marital == 3 ~ 2,
        marital == 4 ~ 3,
        marital == 5 ~ 3
      )) 
```

### Numeric to factor conversion

Converted the categorical variables to factor and labelled the levels for variables whose levels were known

``` r
randomforest_data_no_miss$diabetes <- as.factor(randomforest_data_no_miss$diabetes)

randomforest_data_no_miss$marital <- as.factor(randomforest_data_no_miss$marital)
randomforest_data_no_miss$gender <- as.factor(randomforest_data_no_miss$gender)
randomforest_data_no_miss$income <- as.factor(randomforest_data_no_miss$income)

randomforest_data_no_miss$anxiety <- as.factor(randomforest_data_no_miss$anxiety)
randomforest_data_no_miss$depression <- as.factor(randomforest_data_no_miss$depression)
randomforest_data_no_miss$hypertension <- as.factor(randomforest_data_no_miss$hypertension)
randomforest_data_no_miss$employment <- as.factor(randomforest_data_no_miss$employment)
randomforest_data_no_miss$education <- as.factor(randomforest_data_no_miss$education)

randomforest_data_no_miss$ever_drank_alcohol <- as.factor(randomforest_data_no_miss$ever_drank_alcohol)
randomforest_data_no_miss$ever_smoked_cigs <- as.factor(randomforest_data_no_miss$ever_smoked_cigs)

str(randomforest_data_no_miss)
```

```
## 'data.frame':	6160 obs. of  23 variables:
##  $ gender            : Factor w/ 2 levels "0","1": 1 1 2 2 2 2 2 2 2 1 ...
##  $ age               : int  49 50 42 42 64 48 58 71 62 58 ...
##  $ marital           : Factor w/ 4 levels "0","1","2","3": 4 1 1 1 2 1 1 1 2 1 ...
##  $ education         : Factor w/ 6 levels "0","1","2","3",..: 5 5 3 2 6 2 6 3 4 5 ...
##  $ income            : Factor w/ 7 levels "0","1","2","3",..: 3 5 7 4 2 5 4 2 2 5 ...
##  $ employment        : Factor w/ 2 levels "0","1": 2 2 2 2 2 2 2 2 2 2 ...
##  $ bmi               : num  23.2 31 26.6 21.6 40.4 ...
##  $ weight            : num  59.9 99.8 67.1 54.4 113.4 ...
##  $ height            : num  163 178 160 157 168 ...
##  $ hip_circum        : num  96.5 106.7 109.2 96 116.8 ...
##  $ waist_circum      : num  88.9 111.8 104.1 81.3 116.8 ...
##  $ hypertension      : Factor w/ 2 levels "0","1": 1 2 2 1 2 1 1 2 1 1 ...
##  $ depression        : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
##  $ diabetes          : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
##  $ anxiety           : Factor w/ 2 levels "0","1": 1 1 1 1 1 1 1 1 1 1 ...
##  $ ever_drank_alcohol: Factor w/ 2 levels "0","1": 2 2 2 2 1 2 2 2 2 2 ...
##  $ ever_smoked_cigs  : Factor w/ 2 levels "0","1": 2 1 1 2 2 2 1 1 1 1 ...
##  $ sleep_time        : int  420 480 450 450 435 390 480 420 450 450 ...
##  $ sendentary_time_wk: int  1980 4800 3720 3120 2520 1080 2345 2820 2910 2460 ...
##  $ exercise          : num  813 1359 3276 2346 462 ...
##  $ vegetables        : int  3 4 2 2 2 2 1 3 6 3 ...
##  $ fruits            : int  1 5 1 2 2 2 2 5 2 3 ...
##  $ juice             : int  2 0 0 1 2 0 0 0 0 1 ...
```



``` r
table(randomforest_data_no_miss$diabetes)
```

```
## 
##    0    1 
## 5841  319
```

``` r
table(randomforest_data_no_miss$marital)
```

```
## 
##    0    1    2    3 
## 4607  506  133  914
```

``` r
table(randomforest_data_no_miss$income)
```

```
## 
##    0    1    2    3    4    5    6 
##  384  922 1186 1251 1391  612  414
```

``` r
table(randomforest_data_no_miss$education)
```

```
## 
##    0    1    2    3    4    5 
##   46 1399 1560  252 1859 1036
```

``` r
table(randomforest_data_no_miss$depression)
```

```
## 
##    0    1 
## 5607  553
```

``` r
table(randomforest_data_no_miss$hypertension)
```

```
## 
##    0    1 
## 4696 1464
```

``` r
table(randomforest_data_no_miss$gender)
```

```
## 
##    0    1 
## 3221 2939
```

``` r
table(randomforest_data_no_miss$employment)
```

```
## 
##    0    1 
## 1698 4462
```

``` r
table(randomforest_data_no_miss$ever_drank_alcohol)
```

```
## 
##    0    1 
##  271 5889
```

``` r
table(randomforest_data_no_miss$ever_smoked_cigs)
```

```
## 
##    0    1 
## 3561 2599
```

``` r
table(randomforest_data_no_miss$anxiety)
```

```
## 
##    0    1 
## 5545  615
```



## Data Splitting for cross-validation
The final dataset was split into two for training and testing purposes. 

``` r
set.seed(112358)

randomforest_data_no_miss_split <- initial_validation_split(randomforest_data_no_miss, 
                            strata = diabetes, 
                            prop = c(0.50, 0.30))

train_data <- training(randomforest_data_no_miss_split)
table(train_data$diabetes)
```

```
## 
##    0    1 
## 2917  163
```

``` r
test_data  <- testing(randomforest_data_no_miss_split)
table(test_data$diabetes)
```

```
## 
##    0    1 
## 1168   64
```

``` r
#validation_data  <- validation(randomforest_data_no_miss_split)
#table(validation_data$diabetes)
```

# Statistical Analysis

## Core detection
We detect number of cores on computer to facilitate parallel processing

``` r
cores <- parallel::detectCores()
cores
```

```
## [1] 10
```

### Random forest

``` r
rf_model <- rand_forest(mtry = tune(), min_n = tune(), trees = 500) %>% 
              set_engine("ranger", num.threads = cores) %>% 
              set_mode("classification")
```

### Recipe

``` r
diabetesrf_recipe <- 
  recipe(diabetes ~ ., data = train_data) %>% 
  step_zv(all_predictors()) # This function (Zero variance predictor) removes columns that have a single value. 
```

#### Workflow

``` r
diabetes_workflow <- 
        workflow() %>% 
        add_model(rf_model) %>% 
        add_recipe(diabetesrf_recipe)

diabetes_workflow
```

```
## ══ Workflow ════════════════════════════════════════════════════════════════════
## Preprocessor: Recipe
## Model: rand_forest()
## 
## ── Preprocessor ────────────────────────────────────────────────────────────────
## 1 Recipe Step
## 
## • step_zv()
## 
## ── Model ───────────────────────────────────────────────────────────────────────
## Random Forest Model Specification (classification)
## 
## Main Arguments:
##   mtry = tune()
##   trees = 500
##   min_n = tune()
## 
## Engine-Specific Arguments:
##   num.threads = cores
## 
## Computational engine: ranger
```

### Fit a model on the training data

``` r
set.seed(11235)

folds <- vfold_cv(train_data, v = 10) 

rf_grid <- grid_regular(
              mtry(range = c(5, 20)),
              min_n(range = c(5, 50)),
              levels = 5  
            )

rf_grid
```

```
## # A tibble: 25 × 2
##     mtry min_n
##    <int> <int>
##  1     5     5
##  2     8     5
##  3    12     5
##  4    16     5
##  5    20     5
##  6     5    16
##  7     8    16
##  8    12    16
##  9    16    16
## 10    20    16
## # ℹ 15 more rows
```

``` r
diabetes_fit <- tune_grid(
                diabetes_workflow,
                resamples = folds,
                grid = rf_grid, 
                control = control_resamples(save_pred = TRUE, 
                                                  verbose = FALSE))

diabetes_fit
```

```
## # Tuning results
## # 10-fold cross-validation 
## # A tibble: 10 × 5
##    splits             id     .metrics          .notes           .predictions
##    <list>             <chr>  <list>            <list>           <list>      
##  1 <split [2772/308]> Fold01 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  2 <split [2772/308]> Fold02 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  3 <split [2772/308]> Fold03 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  4 <split [2772/308]> Fold04 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  5 <split [2772/308]> Fold05 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  6 <split [2772/308]> Fold06 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  7 <split [2772/308]> Fold07 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  8 <split [2772/308]> Fold08 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
##  9 <split [2772/308]> Fold09 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>    
## 10 <split [2772/308]> Fold10 <tibble [75 × 6]> <tibble [0 × 4]> <tibble>
```

#### Plots of the random forest model
Based on the plot below, we see that the best random forest model was achieved using min_n = 5 and mtry = 12. 

``` r
diabetes_fit %>%
  collect_metrics() %>%
  filter(.metric == "accuracy") %>%
  select(mean, min_n, mtry) %>%
  pivot_longer(min_n:mtry,
    values_to = "value",
    names_to = "parameter"
  ) %>%
  ggplot(aes(value, mean, color = parameter)) +
  geom_point(show.legend = FALSE) +
  facet_wrap(~parameter, scales = "free_x") +
  labs(x = NULL, y = "Accuracy")
```

![](random_forest_files/figure-html/unnamed-chunk-16-1.png)<!-- -->


``` r
#Different way to plot 
diabetes_fit %>%
  collect_metrics() %>%
  filter(.metric == "accuracy") %>%
  mutate(min_n = factor(min_n)) %>%
  ggplot(aes(mtry, mean, color = min_n)) +
  geom_line(alpha = 0.5, size = 1.5) +
  geom_point() +
  labs(y = "Accuracy")
```

```
## Warning: Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
## ℹ Please use `linewidth` instead.
## This warning is displayed once per session.
## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
## generated.
```

![](random_forest_files/figure-html/unnamed-chunk-17-1.png)<!-- -->

### Collect the results

``` r
rf_best <- 
  diabetes_fit %>% 
  select_best(metric = "accuracy")

rf_best
```

```
## # A tibble: 1 × 3
##    mtry min_n .config         
##   <int> <int> <chr>           
## 1    12     5 pre0_mod11_post0
```

``` r
rf_auc_fit <- 
  diabetes_fit %>% 
  collect_predictions(parameters = rf_best) 
```

## Model evaluation 

### Confusion Matrix
Confusion matrix for all 5 of the folds. 

``` r
conf_mat(rf_auc_fit, truth = diabetes,
         estimate = .pred_class)
```

```
##           Truth
## Prediction    0    1
##          0 2916  157
##          1    1    6
```

### Accuracy

``` r
accuracy(rf_auc_fit, truth = diabetes,
         estimate = .pred_class)
```

```
## # A tibble: 1 × 3
##   .metric  .estimator .estimate
##   <chr>    <chr>          <dbl>
## 1 accuracy binary         0.949
```

### Sensitivity

``` r
sens(rf_auc_fit, truth = diabetes,
         estimate = .pred_class)
```

```
## # A tibble: 1 × 3
##   .metric .estimator .estimate
##   <chr>   <chr>          <dbl>
## 1 sens    binary         1.000
```

### Specificity

``` r
spec(rf_auc_fit, truth = diabetes,
         estimate = .pred_class)
```

```
## # A tibble: 1 × 3
##   .metric .estimator .estimate
##   <chr>   <chr>          <dbl>
## 1 spec    binary        0.0368
```

### F1 Score

``` r
f_meas(rf_auc_fit, truth = diabetes,
         estimate = .pred_class)
```

```
## # A tibble: 1 × 3
##   .metric .estimator .estimate
##   <chr>   <chr>          <dbl>
## 1 f_meas  binary         0.974
```


## Final model

Using the `last_fit` function, we fit the model to the entire training set and evaluate it with the testing set.
Based on the result of this model, we see that: 

1. The most important classifiers of diabetes status are indices of physical health and comorbidities (including BMI, weight, and hypertension). 

2. Sedentary time (hours spent at a chair) is the least important classifier of diabetes status. 

3. The random forest model developed has a high sensitivity (95%)

``` r
final_model <- finalize_model(
                  rf_model,
                  rf_best
                )

final_model
```

```
## Random Forest Model Specification (classification)
## 
## Main Arguments:
##   mtry = 12
##   trees = 500
##   min_n = 5
## 
## Engine-Specific Arguments:
##   num.threads = cores
## 
## Computational engine: ranger
```

### Variable Importance

``` r
tree_prep <- prep(diabetesrf_recipe)

final_model %>%
  set_engine("ranger", importance = "permutation") %>%
  fit(diabetes ~ .,
    data = juice(tree_prep)) %>%
  vip(geom = "point")
```

![](random_forest_files/figure-html/unnamed-chunk-25-1.png)<!-- -->

### Final Model Fit

``` r
final_rf_workflow <- workflow() %>%
                      add_recipe(diabetesrf_recipe) %>%
                      add_model(final_model)

final_results <- final_rf_workflow %>%
                    last_fit(randomforest_data_no_miss_split)

final_results %>%
  collect_metrics()
```

```
## # A tibble: 3 × 4
##   .metric     .estimator .estimate .config        
##   <chr>       <chr>          <dbl> <chr>          
## 1 accuracy    binary        0.954  pre0_mod0_post0
## 2 roc_auc     binary        0.750  pre0_mod0_post0
## 3 brier_class binary        0.0442 pre0_mod0_post0
```

## Session Info

``` r
sessionInfo()
```

```
## R version 4.5.1 (2025-06-13)
## Platform: aarch64-apple-darwin20
## Running under: macOS Tahoe 26.4
## 
## Matrix products: default
## BLAS:   /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRblas.0.dylib 
## LAPACK: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1
## 
## locale:
## [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8
## 
## time zone: America/Regina
## tzcode source: internal
## 
## attached base packages:
## [1] parallel  stats     graphics  grDevices utils     datasets  methods  
## [8] base     
## 
## other attached packages:
##  [1] see_0.13.0           performance_0.16.0   corrr_0.4.5         
##  [4] psych_2.6.1          plotly_4.12.0        reportRmd_0.1.1     
##  [7] microbenchmark_1.5.0 themis_1.0.3         glmnet_4.1-10       
## [10] Matrix_1.7-4         rpart.plot_3.1.4     rpart_4.1.24        
## [13] vip_0.4.5            mlbench_2.1-7        finalfit_1.1.0      
## [16] ranger_0.18.0        C50_0.2.0            sjPlot_2.9.0        
## [19] yardstick_1.3.2      workflowsets_1.1.1   workflows_1.3.0     
## [22] tune_2.0.1           tailor_0.1.0         rsample_1.3.2       
## [25] recipes_1.3.1        parsnip_1.4.1        modeldata_1.5.1     
## [28] infer_1.1.0          dials_1.4.2          scales_1.4.0        
## [31] broom_1.0.12         tidymodels_1.4.1     lubridate_1.9.5     
## [34] forcats_1.0.1        stringr_1.6.0        dplyr_1.2.0         
## [37] purrr_1.2.1          readr_2.2.0          tidyr_1.3.2         
## [40] tibble_3.3.1         tidyverse_2.0.0      ggmosaic_0.4.0      
## [43] devtools_2.4.6       usethis_3.2.1        gtsummary_2.5.0     
## [46] knitr_1.51           GGally_2.4.0         ggplot2_4.0.2       
## [49] klaR_1.7-4           MASS_7.3-65          ClusterR_1.3.6      
## [52] tidyclust_0.2.4      tidytext_0.4.3      
## 
## loaded via a namespace (and not attached):
##   [1] splines_4.5.1       later_1.4.6         hardhat_1.4.2      
##   [4] sparsevctrs_0.3.6   lifecycle_1.0.5     rstatix_0.7.3      
##   [7] Rdpack_2.6.6        globals_0.19.0      lattice_0.22-9     
##  [10] insight_1.4.6       backports_1.5.0     SnowballC_0.7.1    
##  [13] magrittr_2.0.4      sass_0.4.10         rmarkdown_2.30     
##  [16] jquerylib_0.1.4     yaml_2.3.12         remotes_2.5.0      
##  [19] httpuv_1.6.16       otel_0.2.0          sessioninfo_1.2.3  
##  [22] pkgbuild_1.4.8      cowplot_1.2.0       minqa_1.2.8        
##  [25] RColorBrewer_1.1-3  abind_1.4-8         pkgload_1.5.0      
##  [28] nnet_7.3-20         ipred_0.9-15        labelled_2.16.0    
##  [31] lava_1.8.2          ggrepel_0.9.6       tokenizers_0.3.0   
##  [34] listenv_0.10.0      parallelly_1.46.1   svglite_2.2.2      
##  [37] codetools_0.2-20    xml2_1.5.2          tidyselect_1.2.1   
##  [40] shape_1.4.6.1       farver_2.1.2        lme4_1.1-38        
##  [43] gmp_0.7-5.1         jsonlite_2.0.0      mitml_0.4-5        
##  [46] ellipsis_0.3.2      Formula_1.2-5       survival_3.8-6     
##  [49] iterators_1.0.14    systemfonts_1.3.1   foreach_1.5.2      
##  [52] tools_4.5.1         cmprsk_2.2-12       Rcpp_1.1.1         
##  [55] glue_1.8.0          mnormt_2.1.2        gridExtra_2.3      
##  [58] prodlim_2025.04.28  pan_1.9             xfun_0.56          
##  [61] withr_3.0.2         ROSE_0.0-4          combinat_0.0-8     
##  [64] fastmap_1.2.0       boot_1.3-32         digest_0.6.39      
##  [67] timechange_0.4.0    R6_2.6.1            mime_0.13          
##  [70] textshaping_1.0.4   mice_3.19.0         inum_1.0-5         
##  [73] utf8_1.2.6          generics_0.1.4      data.table_1.18.2.1
##  [76] class_7.3-23        httr_1.4.8          htmlwidgets_1.6.4  
##  [79] ggstats_0.12.0      pkgconfig_2.0.3     gtable_0.3.6       
##  [82] timeDate_4052.112   GPfit_1.0-9         S7_0.2.1           
##  [85] furrr_0.3.1         janeaustenr_1.0.0   htmltools_0.5.9    
##  [88] carData_3.0-6       kableExtra_1.4.0    gower_1.0.2        
##  [91] reformulas_0.4.4    rstudioapi_0.18.0   tzdb_0.5.0         
##  [94] reshape2_1.4.5      nlme_3.1-168        nloptr_2.2.1       
##  [97] cachem_1.1.0        miniUI_0.1.2        libcoin_1.0-11     
## [100] pillar_1.11.1       grid_4.5.1          vctrs_0.7.1        
## [103] ggpubr_0.6.2        promises_1.5.0      car_3.1-5          
## [106] jomo_2.7-6          xtable_1.8-8        lhs_1.2.0          
## [109] evaluate_1.0.5      Cubist_0.6.0        mvtnorm_1.3-3      
## [112] cli_3.6.5           compiler_4.5.1      rlang_1.1.7        
## [115] ggsignif_0.6.4      future.apply_1.20.2 labeling_0.4.3     
## [118] plyr_1.8.9          fs_1.6.6            stringi_1.8.7      
## [121] modelenv_0.2.0      viridisLite_0.4.3   questionr_0.8.2    
## [124] geepack_1.3.13      lazyeval_0.2.2      productplots_0.1.2 
## [127] aod_1.3.3           hms_1.1.4           future_1.69.0      
## [130] shiny_1.13.0        highr_0.11          haven_2.5.5        
## [133] rbibutils_2.4.1     partykit_1.2-26     memoise_2.0.1      
## [136] bslib_0.10.0        DiceDesign_1.10
```


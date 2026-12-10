# Importing the data for predicting the martenal complications


library(tidyverse)
library(readxl)
library(forcats)
library(caret)
library(dplyr)
library(metrica)
library(rpart.plot)         #    for    plotting    decision    trees
library(vip)                                           #    for    feature    importance
library(pdp)
library(parallel)
library(doParallel)
library(caret)
library(e1071)
mcomp <- 
  read_excel("D:/DiskD/Master_program/Thesis2025/Data/Survey_Preeclampsia_-_all_versions_-_English_eng_-_2025-08-28-13-30-11.xlsx", 
                    sheet = "Feuil3")
View(mcomp)

df <- mcomp




df$REFFERED <- df$REFERRED %>%
  fct_recode(
    "NO" = "No",
    "YES" = "Yes",
  )



df$CESAREAN <- df$CESAREAN  %>%
  fct_recode(
    "NO" = "No",
    "YES" = "Yes",
    
  )

df$RHESUS <- df$RHESUS %>%
  fct_recode(
    "Negative" = "Minus",
    "Positive" = "Plus"
  )

















df <- df %>%
  mutate(OUTCOME = case_when(
    MCOMPLICATIONS == "YES" ,
    TRUE ~ 0
  ))
#|# IDEATH == "YES" ~ 1
# Calcul des proportions de chaque classe
class_proportions <- prop.table(table(df$OUTCOME))



## Recoding df$MPREGNANCY into df$MPREGNANCY_rec
df$MPREGNANCY <- df$MPREGNANCY %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

## Recoding df$MPREGNANCY into df$MPREGNANCY_rec
df$PARITY <- df$PARITY %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$REFFERED <- df$REFFERED %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES",
    "0" = "No",
    "1" = "Yes",
  )

df$LOXEN <- df$LOXEN %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$ALDOMET <- df$ALDOMET %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$MgSO4 <- df$MgSO4  %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$CESAREAN <- df$CESAREAN  %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES",
    "0" = "No",
    "1" = "Yes",
    
  )

df$RHESUS <- df$RHESUS %>%
  fct_recode(
    "0" = "Minus",
    "1" = "Plus",
    "0" = "Negative",
    "1" = "Positive",
    
  )







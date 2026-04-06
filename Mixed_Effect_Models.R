# Getting data and transform from long to wide ----
library(haven)
library(dplyr)
library(nlme)
library(tidyr)
library(stringr)

SANS_SAPS_long <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/SANS_SAPS_long_ERS.sav") %>%
  filter(population==1 & ineligible==0) %>%
  select(ID,Age_BL_actual,Age_6M_actual,
         Age_24M_actual,Age_48M_actual,Age_10Y_actual,Age_20Y_actual,Age_25Y_actual,Age_27Y_actual,Age_6M_imp,Age_24M_imp,Age_48M_imp,Age_10Y_imp,Age_20Y_imp,Age_25Y_imp,Age_27Y_imp,
         Time_BL_onset, Time_6M_onset, Time_24M_onset,Time_48M_onset,
         Time_10Y_onset,Time_20Y_onset,Time_25Y_onset,Time_27Y_onset,
         Time_BL_admit,Time_6M_admit,Time_24M_admit,Time_48M_admit,
         Time_10Y_admit,Time_20Y_admit,Time_25Y_admit,Time_27Y_admit,
         SANSE_BL_fascoring,SANSA_BL_fascoring,SAPSP_BL_fascoring,SAPSD_BL_fascoring,
         SANSE_6M_fascoring,SANSA_6M_fascoring,SAPSP_6M_fascoring,SAPSD_6M_fascoring,
         SANSE_24M_fascoring,SANSA_24M_fascoring,SAPSP_24M_fascoring,SAPSD_24M_fascoring,
         SANSE_48M_fascoring,SANSA_48M_fascoring,SAPSP_48M_fascoring,SAPSD_48M_fascoring,
         SANSE_10Y_fascoring,SANSA_10Y_fascoring,SAPSP_10Y_fascoring,SAPSD_10Y_fascoring,
         SANSE_20Y_fascoring,SANSA_20Y_fascoring,SAPSP_20Y_fascoring,SAPSD_20Y_fascoring,
         SANSE_25Y_fascoring,SANSA_25Y_fascoring,SAPSP_25Y_fascoring,SAPSD_25Y_fascoring,
         Time_GAF_Child_onset,Time_GAF_Child_BL,GAF_Child,
         Time_GAF_EA_BL,Time_GAF_EA_onset,GAF_EA,Time_GAF_LA_BL,
         Time_GAF_LA_onset,GAF_LA,GAF_BL,
         GAF_24M,GAF_48M,GAF_10Y,GAF_20Y,GAF_25Y,
         Age_Child,Age_EA,Age_LA,Age_AAIQ_premorbid,Time_AAIQ_premorbid_onset, Time_AAIQ_premorbid_admit, AAIQ_premorbid,
         FIQ_BL,FIQ_6M,FIQ_24M,FIQ_20Y,FIQ_25Y,Total_ERS,include, include_nocann 
  ) %>%
  rename(FIQ_premorbid=AAIQ_premorbid, Time_premorbid_onset = Time_AAIQ_premorbid_onset,
         Time_premorbid_admit=Time_AAIQ_premorbid_admit
  )





Times<- SANS_SAPS_long %>%
  select(ID,Age_BL_actual,Age_6M_actual,Age_24M_actual,Age_48M_actual,Age_10Y_actual,
         Age_20Y_actual,Age_25Y_actual,Age_27Y_actual,Age_6M_imp,Age_24M_imp,
         Age_48M_imp,Age_10Y_imp,Age_20Y_imp,Age_25Y_imp,Age_27Y_imp,
         Age_Child,Age_EA,Age_LA,
         Time_BL_onset,Time_6M_onset,Time_24M_onset,Time_48M_onset,Time_10Y_onset,
         Time_20Y_onset,Time_25Y_onset,Time_27Y_onset,
         Time_BL_admit,Time_6M_admit,Time_24M_admit,Time_48M_admit,Time_10Y_admit,Time_20Y_admit,
         Time_25Y_admit,Time_27Y_admit,Time_GAF_Child_onset,Time_GAF_EA_onset,Time_GAF_LA_onset,
         Time_premorbid_onset,Time_premorbid_admit
  ) %>%
  rename(Time_Child_onset=Time_GAF_Child_onset,Time_EA_onset=Time_GAF_EA_onset,
         Time_LA_onset=Time_GAF_LA_onset) 


Scores<- SANS_SAPS_long %>%
  select(ID,SANSE_BL_fascoring,SANSA_BL_fascoring,SAPSP_BL_fascoring,SAPSD_BL_fascoring,
         SANSE_6M_fascoring,SANSA_6M_fascoring,SAPSP_6M_fascoring,SAPSD_6M_fascoring,
         SANSE_24M_fascoring,SANSA_24M_fascoring,SAPSP_24M_fascoring,SAPSD_24M_fascoring,
         SANSE_48M_fascoring,SANSA_48M_fascoring,SAPSP_48M_fascoring,SAPSD_48M_fascoring,
         SANSE_10Y_fascoring,SANSA_10Y_fascoring,SAPSP_10Y_fascoring,SAPSD_10Y_fascoring,
         SANSE_20Y_fascoring,SANSA_20Y_fascoring,SAPSP_20Y_fascoring, SAPSD_20Y_fascoring,
         SANSE_25Y_fascoring,SANSA_25Y_fascoring,SAPSP_25Y_fascoring,SAPSD_25Y_fascoring,
         GAF_Child,GAF_EA,GAF_LA,GAF_BL,GAF_24M,GAF_48M,GAF_10Y,GAF_20Y,GAF_25Y,
         FIQ_premorbid,FIQ_BL, FIQ_6M, FIQ_24M,FIQ_20Y,FIQ_25Y)%>%
  rename_with(
    ~ str_remove(., "_fascoring$"),      
    .cols = ends_with("_fascoring")       
  )





time_points <- c("BL","6M","24M","48M","10Y","20Y","25Y","27Y",
                 "Child","EA","LA","premorbid")

long_Times <- Times %>%
  pivot_longer(
    cols = -ID,
    names_to    = c("measure","time","phase"),
    names_pattern = paste0(
      "^(.*?)_(", paste(time_points, collapse="|"), ")(?:_(.*))?$"
    ),
    values_to   = "value"
  ) %>%
  unite("var", measure, phase, sep = "_", na.rm = TRUE) %>%
  pivot_wider(names_from = var, values_from = value)


time_points <- c(
  "BL","6M","24M","48M","10Y","20Y","25Y",
  "Child","EA","LA","premorbid"
)

long_Scores <- Scores %>%
  pivot_longer(
    cols      = -ID,
    names_to  = c("measure","time"),
    names_sep = "_",
    values_to = "score"
  ) %>%
  pivot_wider(
    names_from  = measure,
    values_from = score
  )

merged_long <- long_Times %>%
  left_join(long_Scores, by = c("ID","time")) %>%
  filter(time != "BL" & time!="Child"& time!="premorbid")

ERS <- SANS_SAPS_long %>%
  select(ID, Total_ERS, include, include_nocann)

merged_long_ERS <- merged_long %>% 
  left_join(ERS, by="ID")%>%
  filter(include == 1)




# Models ----
## SAPS D ----
merged_long_SAPSD_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(SAPSD)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### admit time ----
model_SAPSD_main_admit <-  gls(SAPSD ~ Time_admit, data = merged_long_SAPSD_ERS, na.action = na.omit, method = "ML")
summary(model_SAPSD_main_admit)  

model_SAPSD_randint_admit <- lme(SAPSD ~ Time_admit, random = ~ 1 | ID, data=merged_long_SAPSD_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSD_randint_admit)

model_SAPSD_randslope_indep_admit <- lme(SAPSD ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_indep_admit)

model_SAPSD_randslope_car1_admit <- lme(SAPSD ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_car1_admit)
model_SAPSD_randslope_comsymm_admit <- lme(SAPSD ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_comsymm_admit)

#indep is better

model_SAPSD_ERS_main_admit <- lme(
  SAPSD       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSD_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_main_admit)

model_SAPSD_ERS_interaction_admit <- lme(
  SAPSD       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSD_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_interaction_admit)

AIC(model_SAPSD_main_admit, model_SAPSD_randint_admit, model_SAPSD_randslope_indep_admit, model_SAPSD_randslope_comsymm_admit,model_SAPSD_ERS_main_admit,model_SAPSD_ERS_interaction_admit)
anova(model_SAPSD_main_admit, model_SAPSD_randint_admit, model_SAPSD_randslope_indep_admit, model_SAPSD_randslope_comsymm_admit, model_SAPSD_ERS_main_admit,model_SAPSD_ERS_interaction_admit)

### onset time ----
model_SAPSD_main_onset <-  gls(SAPSD ~ Time_onset, data = merged_long_SAPSD_ERS, na.action = na.omit, method = "ML")
summary(model_SAPSD_main_onset)  

model_SAPSD_randint_onset <- lme(SAPSD ~ Time_onset, random = ~ 1 | ID, data=merged_long_SAPSD_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSD_randint_onset)

model_SAPSD_randslope_indep_onset <- lme(SAPSD ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_indep_onset)

model_SAPSD_randslope_car1_onset <- lme(SAPSD ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_car1_onset)
model_SAPSD_randslope_comsymm_onset <- lme(SAPSD ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_comsymm_onset)


model_SAPSD_ERS_main_onset <- lme(
  SAPSD       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSD_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_main_onset)

model_SAPSD_ERS_interaction_onset <- lme(
  SAPSD       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSD_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_interaction_onset)

AIC(model_SAPSD_main_onset, model_SAPSD_randint_onset, model_SAPSD_randslope_indep_onset, model_SAPSD_randslope_comsymm_onset,model_SAPSD_ERS_main_onset,model_SAPSD_ERS_interaction_onset)
anova(model_SAPSD_main_onset, model_SAPSD_randint_onset, model_SAPSD_randslope_indep_onset, model_SAPSD_randslope_comsymm_onset, model_SAPSD_ERS_main_onset,model_SAPSD_ERS_interaction_onset)

AIC(model_SAPSD_main_admit, model_SAPSD_randint_admit, model_SAPSD_randslope_indep_admit, model_SAPSD_randslope_comsymm_admit,model_SAPSD_ERS_main_admit,model_SAPSD_ERS_interaction_admit,
    model_SAPSD_main_onset, model_SAPSD_randint_onset, model_SAPSD_randslope_indep_onset, model_SAPSD_randslope_comsymm_onset,model_SAPSD_ERS_main_onset,model_SAPSD_ERS_interaction_onset)
anova(model_SAPSD_main_admit, model_SAPSD_randint_admit, model_SAPSD_randslope_indep_admit, model_SAPSD_randslope_comsymm_admit,model_SAPSD_ERS_main_admit,model_SAPSD_ERS_interaction_admit,
      model_SAPSD_main_onset, model_SAPSD_randint_onset, model_SAPSD_randslope_indep_onset, model_SAPSD_randslope_comsymm_onset,model_SAPSD_ERS_main_onset,model_SAPSD_ERS_interaction_onset)


## SAPS P ----

merged_long_SAPSP_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(SAPSP)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### admit time ----
model_SAPSP_main_admit <-  gls(SAPSP ~ Time_admit, data = merged_long_SAPSP_ERS, na.action = na.omit, method = "ML")
summary(model_SAPSP_main_admit)  

model_SAPSP_randint_admit <- lme(SAPSP ~ Time_admit, random = ~ 1 | ID, data=merged_long_SAPSP_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSP_randint_admit)

model_SAPSP_randslope_indep_admit <- lme(SAPSP ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_indep_admit)

model_SAPSP_randslope_car1_admit <- lme(SAPSP ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_car1_admit)
model_SAPSP_randslope_comsymm_admit <- lme(SAPSP ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_comsymm_admit)

#indep is better

model_SAPSP_ERS_main_admit <- lme(
  SAPSP       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,
  data        = merged_long_SAPSP_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_main_admit)

model_SAPSP_ERS_interaction_admit <- lme(
  SAPSP       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID, 
  data        = merged_long_SAPSP_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_interaction_admit)

AIC(model_SAPSP_main_admit, model_SAPSP_randint_admit, model_SAPSP_randslope_indep_admit, model_SAPSP_randslope_comsymm_admit,model_SAPSP_ERS_main_admit,model_SAPSP_ERS_interaction_admit)
anova(model_SAPSP_main_admit, model_SAPSP_randint_admit, model_SAPSP_randslope_indep_admit, model_SAPSP_randslope_comsymm_admit, model_SAPSP_ERS_main_admit,model_SAPSP_ERS_interaction_admit)

### onset time ----
model_SAPSP_main_onset <-  gls(SAPSP ~ Time_onset, data = merged_long_SAPSP_ERS, na.action = na.omit, method = "ML")
summary(model_SAPSP_main_onset)  

model_SAPSP_randint_onset <- lme(SAPSP ~ Time_onset, random = ~ 1 | ID, data=merged_long_SAPSP_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSP_randint_onset)

model_SAPSP_randslope_indep_onset <- lme(SAPSP ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS, na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_indep_onset)

model_SAPSP_randslope_car1_onset <- lme(SAPSP ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_car1_onset)
model_SAPSP_randslope_comsymm_onset <- lme(SAPSP ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_comsymm_onset)


model_SAPSP_ERS_main_onset <- lme(
  SAPSP       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SAPSP_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_main_onset)

model_SAPSP_ERS_interaction_onset <- lme(
  SAPSP       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SAPSP_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_interaction_onset)

AIC(model_SAPSP_main_onset, model_SAPSP_randint_onset, model_SAPSP_randslope_indep_onset, model_SAPSP_randslope_comsymm_onset,model_SAPSP_ERS_main_onset,model_SAPSP_ERS_interaction_onset)
anova(model_SAPSP_main_onset, model_SAPSP_randint_onset, model_SAPSP_randslope_indep_onset, model_SAPSP_randslope_comsymm_onset, model_SAPSP_ERS_main_onset,model_SAPSP_ERS_interaction_onset)

AIC(model_SAPSP_main_admit, model_SAPSP_randint_admit, model_SAPSP_randslope_indep_admit, model_SAPSP_randslope_car1_admit ,model_SAPSP_randslope_comsymm_admit,model_SAPSP_ERS_main_admit,model_SAPSP_ERS_interaction_admit,
    model_SAPSP_main_onset, model_SAPSP_randint_onset, model_SAPSP_randslope_indep_onset, model_SAPSP_randslope_car1_onset, model_SAPSP_randslope_comsymm_onset,model_SAPSP_ERS_main_onset,model_SAPSP_ERS_interaction_onset)
anova(model_SAPSP_main_admit, model_SAPSP_randint_admit, model_SAPSP_randslope_indep_admit, model_SAPSP_randslope_car1_admit ,model_SAPSP_randslope_comsymm_admit,model_SAPSP_ERS_main_admit,model_SAPSP_ERS_interaction_admit,
      model_SAPSP_main_onset, model_SAPSP_randint_onset, model_SAPSP_randslope_indep_onset, model_SAPSP_randslope_car1_onset, model_SAPSP_randslope_comsymm_onset,model_SAPSP_ERS_main_onset,model_SAPSP_ERS_interaction_onset)


## SANSE ----

merged_long_SANSE_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(SANSE)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### admit time ----
model_SANSE_main_admit <-  gls(SANSE ~ Time_admit, data = merged_long_SANSE_ERS, na.action = na.omit, method = "ML")
summary(model_SANSE_main_admit)  

model_SANSE_randint_admit <- lme(SANSE ~ Time_admit, random = ~ 1 | ID, data=merged_long_SANSE_ERS, na.action=na.omit, method = "ML")
summary(model_SANSE_randint_admit)

model_SANSE_randslope_indep_admit <- lme(SANSE ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS, na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_indep_admit)

model_SANSE_randslope_car1_admit <- lme(SANSE ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_car1_admit)
model_SANSE_randslope_comsymm_admit <- lme(SANSE ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_comsymm_admit)

#indep is better

model_SANSE_ERS_main_admit <- lme(
  SANSE       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,
  data        = merged_long_SANSE_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_main_admit)

model_SANSE_ERS_interaction_admit <- lme(
  SANSE       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID, 
  data        = merged_long_SANSE_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_interaction_admit)

AIC(model_SANSE_main_admit, model_SANSE_randint_admit, model_SANSE_randslope_indep_admit, model_SANSE_randslope_comsymm_admit,model_SANSE_ERS_main_admit,model_SANSE_ERS_interaction_admit)
anova(model_SANSE_main_admit, model_SANSE_randint_admit, model_SANSE_randslope_indep_admit, model_SANSE_randslope_comsymm_admit, model_SANSE_ERS_main_admit,model_SANSE_ERS_interaction_admit)

### onset time ----
model_SANSE_main_onset <-  gls(SANSE ~ Time_onset, data = merged_long_SANSE_ERS, na.action = na.omit, method = "ML")
summary(model_SANSE_main_onset)  

model_SANSE_randint_onset <- lme(SANSE ~ Time_onset, random = ~ 1 | ID, data=merged_long_SANSE_ERS, na.action=na.omit, method = "ML")
summary(model_SANSE_randint_onset)

model_SANSE_randslope_indep_onset <- lme(SANSE ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS, na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_indep_onset)

model_SANSE_randslope_car1_onset <- lme(SANSE ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_car1_onset)
model_SANSE_randslope_comsymm_onset <- lme(SANSE ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_comsymm_onset)


model_SANSE_ERS_main_onset <- lme(
  SANSE       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SANSE_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_main_onset)

model_SANSE_ERS_interaction_onset <- lme(
  SANSE       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SANSE_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_interaction_onset)

AIC(model_SANSE_main_onset, model_SANSE_randint_onset, model_SANSE_randslope_indep_onset, model_SANSE_randslope_comsymm_onset,model_SANSE_ERS_main_onset,model_SANSE_ERS_interaction_onset)
anova(model_SANSE_main_onset, model_SANSE_randint_onset, model_SANSE_randslope_indep_onset, model_SANSE_randslope_comsymm_onset, model_SANSE_ERS_main_onset,model_SANSE_ERS_interaction_onset)

AIC(model_SANSE_main_admit, model_SANSE_randint_admit, model_SANSE_randslope_indep_admit, model_SANSE_randslope_car1_admit ,model_SANSE_randslope_comsymm_admit,model_SANSE_ERS_main_admit,model_SANSE_ERS_interaction_admit,
    model_SANSE_main_onset, model_SANSE_randint_onset, model_SANSE_randslope_indep_onset, model_SANSE_randslope_car1_onset, model_SANSE_randslope_comsymm_onset,model_SANSE_ERS_main_onset,model_SANSE_ERS_interaction_onset)
anova(model_SANSE_main_admit, model_SANSE_randint_admit, model_SANSE_randslope_indep_admit, model_SANSE_randslope_car1_admit ,model_SANSE_randslope_comsymm_admit,model_SANSE_ERS_main_admit,model_SANSE_ERS_interaction_admit,
      model_SANSE_main_onset, model_SANSE_randint_onset, model_SANSE_randslope_indep_onset, model_SANSE_randslope_car1_onset, model_SANSE_randslope_comsymm_onset,model_SANSE_ERS_main_onset,model_SANSE_ERS_interaction_onset)



## SANSA ----

merged_long_SANSA_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(SANSA)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### Admit time ----
model_SANSA_main_admit <-  gls(SANSA ~ Time_admit, data = merged_long_SANSA_ERS, na.action = na.omit, method = "ML")
summary(model_SANSA_main_admit)  

model_SANSA_randint_admit <- lme(SANSA ~ Time_admit, random = ~ 1 | ID, data=merged_long_SANSA_ERS, na.action=na.omit, method = "ML")
summary(model_SANSA_randint_admit)

model_SANSA_randslope_indep_admit <- lme(SANSA ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSA_ERS, na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_indep_admit)

model_SANSA_randslope_car1_admit <- lme(SANSA ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSA_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_car1_admit)
model_SANSA_randslope_comsymm_admit <- lme(SANSA ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSA_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_comsymm_admit)

#indep is better

model_SANSA_ERS_main_admit <- lme(
  SANSA       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,
  data        = merged_long_SANSA_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_main_admit)


model_SANSA_ERS_interaction_admit <- lme(
  SANSA       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID, 
  data        = merged_long_SANSA_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_interaction_admit)

AIC(model_SANSA_main_admit, model_SANSA_randint_admit, model_SANSA_randslope_indep_admit, model_SANSA_randslope_comsymm_admit,model_SANSA_ERS_main_admit,model_SANSA_ERS_interaction_admit)
anova(model_SANSA_main_admit, model_SANSA_randint_admit, model_SANSA_randslope_indep_admit, model_SANSA_randslope_comsymm_admit, model_SANSA_ERS_main_admit,model_SANSA_ERS_interaction_admit)

### onset time ----
model_SANSA_main_onset <-  gls(SANSA ~ Time_onset, data = merged_long_SANSA_ERS, na.action = na.omit, method = "ML")
summary(model_SANSA_main_onset)  

model_SANSA_randint_onset <- lme(SANSA ~ Time_onset, random = ~ 1 | ID, data=merged_long_SANSA_ERS, na.action=na.omit, method = "ML")
summary(model_SANSA_randint_onset)

model_SANSA_randslope_indep_onset <- lme(SANSA ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS, na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_indep_onset)

model_SANSA_randslope_car1_onset <- lme(SANSA ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_car1_onset)
model_SANSA_randslope_comsymm_onset <- lme(SANSA ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_comsymm_onset)


model_SANSA_ERS_main_onset <- lme(
  SANSA       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SANSA_ERS,
  method      = "ML",
  na.action   = na.omit
)

summary(model_SANSA_ERS_main_onset)

model_SANSA_ERS_interaction_onset <- lme(
  SANSA       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_SANSA_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_interaction_onset)

AIC(model_SANSA_main_onset, model_SANSA_randint_onset, model_SANSA_randslope_indep_onset, model_SANSA_randslope_comsymm_onset,model_SANSA_ERS_main_onset,model_SANSA_ERS_interaction_onset)
anova(model_SANSA_main_onset, model_SANSA_randint_onset, model_SANSA_randslope_indep_onset, model_SANSA_randslope_comsymm_onset, model_SANSA_ERS_main_onset,model_SANSA_ERS_interaction_onset)

AIC(model_SANSA_main_admit, model_SANSA_randint_admit, model_SANSA_randslope_indep_admit, model_SANSA_randslope_car1_admit ,model_SANSA_randslope_comsymm_admit,model_SANSA_ERS_main_admit,model_SANSA_ERS_interaction_admit,
    model_SANSA_main_onset, model_SANSA_randint_onset, model_SANSA_randslope_indep_onset, model_SANSA_randslope_car1_onset, model_SANSA_randslope_comsymm_onset,model_SANSA_ERS_main_onset,model_SANSA_ERS_interaction_onset)
anova(model_SANSA_main_admit, model_SANSA_randint_admit, model_SANSA_randslope_indep_admit, model_SANSA_randslope_car1_admit ,model_SANSA_randslope_comsymm_admit,model_SANSA_ERS_main_admit,model_SANSA_ERS_interaction_admit,
      model_SANSA_main_onset, model_SANSA_randint_onset, model_SANSA_randslope_indep_onset, model_SANSA_randslope_car1_onset, model_SANSA_randslope_comsymm_onset,model_SANSA_ERS_main_onset,model_SANSA_ERS_interaction_onset)


## GAF ----

merged_long_GAF_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(GAF)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### Admit time ----
model_GAF_main_admit <-  gls(GAF ~ Time_admit, data = merged_long_GAF_ERS, na.action = na.omit, method = "ML")
summary(model_GAF_main_admit)  

model_GAF_randint_admit <- lme(GAF ~ Time_admit, random = ~ 1 | ID, data=merged_long_GAF_ERS, na.action=na.omit, method = "ML")
summary(model_GAF_randint_admit)

model_GAF_randslope_indep_admit <- lme(GAF ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS, na.action=na.omit, method = "ML")
summary(model_GAF_randslope_indep_admit)

model_GAF_randslope_car1_admit <- lme(GAF ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_car1_admit)
model_GAF_randslope_comsymm_admit <- lme(GAF ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_comsymm_admit)

#indep is better

model_GAF_ERS_main_admit <- lme(
  GAF       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,
  data        = merged_long_GAF_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_main_admit)

model_GAF_ERS_interaction_admit <- lme(
  GAF       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID, 
  data        = merged_long_GAF_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_interaction_admit)

AIC(model_GAF_main_admit, model_GAF_randint_admit, model_GAF_randslope_indep_admit, model_GAF_randslope_comsymm_admit,model_GAF_ERS_main_admit,model_GAF_ERS_interaction_admit)
anova(model_GAF_main_admit, model_GAF_randint_admit, model_GAF_randslope_indep_admit, model_GAF_randslope_comsymm_admit, model_GAF_ERS_main_admit,model_GAF_ERS_interaction_admit)

### onset time ----
model_GAF_main_onset <-  gls(GAF ~ Time_onset, data = merged_long_GAF_ERS, na.action = na.omit, method = "ML")
summary(model_GAF_main_onset)  

model_GAF_randint_onset <- lme(GAF ~ Time_onset, random = ~ 1 | ID, data=merged_long_GAF_ERS, na.action=na.omit, method = "ML")
summary(model_GAF_randint_onset)

model_GAF_randslope_indep_onset <- lme(GAF ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS, na.action=na.omit, method = "ML")
summary(model_GAF_randslope_indep_onset)

model_GAF_randslope_car1_onset <- lme(GAF ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_car1_onset)
model_GAF_randslope_comsymm_onset <- lme(GAF ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_comsymm_onset)


model_GAF_ERS_main_onset <- lme(
  GAF       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_GAF_ERS,
  method      = "ML",
  na.action   = na.omit
)

summary(model_GAF_ERS_main_onset)

model_GAF_ERS_interaction_onset <- lme(
  GAF       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_GAF_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_interaction_onset)

AIC(model_GAF_main_onset, model_GAF_randint_onset, model_GAF_randslope_indep_onset, model_GAF_randslope_comsymm_onset,model_GAF_ERS_main_onset,model_GAF_ERS_interaction_onset)
anova(model_GAF_main_onset, model_GAF_randint_onset, model_GAF_randslope_indep_onset, model_GAF_randslope_comsymm_onset, model_GAF_ERS_main_onset,model_GAF_ERS_interaction_onset)

AIC(model_GAF_main_admit, model_GAF_randint_admit, model_GAF_randslope_indep_admit, model_GAF_randslope_car1_admit ,model_GAF_randslope_comsymm_admit,model_GAF_ERS_main_admit,model_GAF_ERS_interaction_admit,
    model_GAF_main_onset, model_GAF_randint_onset, model_GAF_randslope_indep_onset, model_GAF_randslope_car1_onset, model_GAF_randslope_comsymm_onset,model_GAF_ERS_main_onset,model_GAF_ERS_interaction_onset)
anova(model_GAF_main_admit, model_GAF_randint_admit, model_GAF_randslope_indep_admit, model_GAF_randslope_car1_admit ,model_GAF_randslope_comsymm_admit,model_GAF_ERS_main_admit,model_GAF_ERS_interaction_admit,
      model_GAF_main_onset, model_GAF_randint_onset, model_GAF_randslope_indep_onset, model_GAF_randslope_car1_onset, model_GAF_randslope_comsymm_onset,model_GAF_ERS_main_onset,model_GAF_ERS_interaction_onset)


## FIQ ----

merged_long_FIQ_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(FIQ)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))

### Admit time ----
model_FIQ_main_admit <-  gls(FIQ ~ Time_admit, data = merged_long_FIQ_ERS, na.action = na.omit, method = "ML")
summary(model_FIQ_main_admit)  

model_FIQ_randint_admit <- lme(FIQ ~ Time_admit, random = ~ 1 | ID, data=merged_long_FIQ_ERS, na.action=na.omit, method = "ML")
summary(model_FIQ_randint_admit)

model_FIQ_randslope_indep_admit <- lme(FIQ ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS, na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_indep_admit)

model_FIQ_randslope_car1_admit <- lme(FIQ ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_car1_admit)
model_FIQ_randslope_comsymm_admit <- lme(FIQ ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_comsymm_admit)

#indep is better

model_FIQ_ERS_main_admit <- lme(
  FIQ       ~ Time_admit + Total_ERS,           
  random      = ~ Time_admit | ID,
  data        = merged_long_FIQ_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_main_admit)

model_FIQ_ERS_interaction_admit <- lme(
  FIQ       ~ Time_admit * Total_ERS,           
  random      = ~ Time_admit | ID, 
  data        = merged_long_FIQ_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_interaction_admit)

AIC(model_FIQ_main_admit, model_FIQ_randint_admit, model_FIQ_randslope_indep_admit, model_FIQ_randslope_comsymm_admit,model_FIQ_ERS_main_admit,model_FIQ_ERS_interaction_admit)
anova(model_FIQ_main_admit, model_FIQ_randint_admit, model_FIQ_randslope_indep_admit, model_FIQ_randslope_comsymm_admit, model_FIQ_ERS_main_admit,model_FIQ_ERS_interaction_admit)

### onset time ----
model_FIQ_main_onset <-  gls(FIQ ~ Time_onset, data = merged_long_FIQ_ERS, na.action = na.omit, method = "ML")
summary(model_FIQ_main_onset)  

model_FIQ_randint_onset <- lme(FIQ ~ Time_onset, random = ~ 1 | ID, data=merged_long_FIQ_ERS, na.action=na.omit, method = "ML")
summary(model_FIQ_randint_onset)

model_FIQ_randslope_indep_onset <- lme(FIQ ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS, na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_indep_onset)

model_FIQ_randslope_car1_onset <- lme(FIQ ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_car1_onset)
model_FIQ_randslope_comsymm_onset <- lme(FIQ ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_comsymm_onset)


model_FIQ_ERS_main_onset <- lme(
  FIQ       ~ Time_onset + Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_FIQ_ERS,
  method      = "ML",
  na.action   = na.omit
)

summary(model_FIQ_ERS_main_onset)

model_FIQ_ERS_interaction_onset <- lme(
  FIQ       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_FIQ_ERS,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_interaction_onset)

AIC(model_FIQ_main_onset, model_FIQ_randint_onset, model_FIQ_randslope_indep_onset, model_FIQ_randslope_comsymm_onset,model_FIQ_ERS_main_onset,model_FIQ_ERS_interaction_onset)
anova(model_FIQ_main_onset, model_FIQ_randint_onset, model_FIQ_randslope_indep_onset, model_FIQ_randslope_comsymm_onset, model_FIQ_ERS_main_onset,model_FIQ_ERS_interaction_onset)

AIC(model_FIQ_main_admit, model_FIQ_randint_admit, model_FIQ_randslope_indep_admit, model_FIQ_randslope_car1_admit ,model_FIQ_randslope_comsymm_admit,model_FIQ_ERS_main_admit,model_FIQ_ERS_interaction_admit,
    model_FIQ_main_onset, model_FIQ_randint_onset, model_FIQ_randslope_indep_onset, model_FIQ_randslope_car1_onset, model_FIQ_randslope_comsymm_onset,model_FIQ_ERS_main_onset,model_FIQ_ERS_interaction_onset)
anova(model_FIQ_main_admit, model_FIQ_randint_admit, model_FIQ_randslope_indep_admit, model_FIQ_randslope_car1_admit ,model_FIQ_randslope_comsymm_admit,model_FIQ_ERS_main_admit,model_FIQ_ERS_interaction_admit,
      model_FIQ_main_onset, model_FIQ_randint_onset, model_FIQ_randslope_indep_onset, model_FIQ_randslope_car1_onset, model_FIQ_randslope_comsymm_onset,model_FIQ_ERS_main_onset,model_FIQ_ERS_interaction_onset)



# standardized models----

# SAPS D
merged_long_SAPSD_ERS_scaled <- merged_long_SAPSD_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    SAPSD_s = as.numeric(scale(SAPSD))
  )


model_SAPSD_main_admit_standard <-  gls(SAPSD_s ~ Time_admit, data = merged_long_SAPSD_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SAPSD_main_admit_standard)  

model_SAPSD_randint_admit_standard <- lme(SAPSD_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_SAPSD_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSD_randint_admit_standard)

model_SAPSD_randslope_indep_admit_standard <- lme(SAPSD_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_indep_admit_standard)

model_SAPSD_randslope_car1_admit_standard <- lme(SAPSD_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_car1_admit_standard)
model_SAPSD_randslope_comsymm_admit_standard <- lme(SAPSD_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSD_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_comsymm_admit_standard)

#indep is better

model_SAPSD_ERS_main_admit_standard <- lme(
  SAPSD_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSD_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_main_admit_standard)

model_SAPSD_ERS_interaction_admit_standard <- lme(
  SAPSD_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSD_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_interaction_admit_standard)

AIC(model_SAPSD_main_admit_standard, model_SAPSD_randint_admit_standard, model_SAPSD_randslope_indep_admit_standard, model_SAPSD_randslope_comsymm_admit_standard, model_SAPSD_ERS_main_admit_standard, model_SAPSD_ERS_interaction_admit_standard)
anova(model_SAPSD_main_admit_standard, model_SAPSD_randint_admit_standard, model_SAPSD_randslope_indep_admit_standard, model_SAPSD_randslope_comsymm_admit_standard, model_SAPSD_ERS_main_admit_standard, model_SAPSD_ERS_interaction_admit_standard)

##onset time
model_SAPSD_main_onset_standard <-  gls(SAPSD_s ~ Time_onset, data = merged_long_SAPSD_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SAPSD_main_onset_standard)  

model_SAPSD_randint_onset_standard <- lme(SAPSD_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_SAPSD_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSD_randint_onset_standard)

model_SAPSD_randslope_indep_onset_standard <- lme(SAPSD_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_indep_onset_standard)

model_SAPSD_randslope_car1_onset_standard <- lme(SAPSD_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_car1_onset_standard)
model_SAPSD_randslope_comsymm_onset_standard <- lme(SAPSD_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSD_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSD_randslope_comsymm_onset_standard)

#indep is better

model_SAPSD_ERS_main_onset_standard <- lme(
  SAPSD_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSD_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_main_onset_standard)

model_SAPSD_ERS_interaction_onset_standard <- lme(
  SAPSD_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSD_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSD_ERS_interaction_onset_standard)

AIC(model_SAPSD_main_onset_standard, model_SAPSD_randint_onset_standard, model_SAPSD_randslope_indep_onset_standard, model_SAPSD_randslope_comsymm_onset_standard, model_SAPSD_ERS_main_onset_standard, model_SAPSD_ERS_interaction_onset_standard)
anova(model_SAPSD_main_onset_standard, model_SAPSD_randint_onset_standard, model_SAPSD_randslope_indep_onset_standard, model_SAPSD_randslope_comsymm_onset_standard, model_SAPSD_ERS_main_onset_standard, model_SAPSD_ERS_interaction_onset_standard)



# SAPS P
merged_long_SAPSP_ERS_scaled <- merged_long_SAPSP_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    SAPSP_s = as.numeric(scale(SAPSP))
  )


model_SAPSP_main_admit_standard <-  gls(SAPSP_s ~ Time_admit, data = merged_long_SAPSP_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SAPSP_main_admit_standard)  

model_SAPSP_randint_admit_standard <- lme(SAPSP_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_SAPSP_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSP_randint_admit_standard)

model_SAPSP_randslope_indep_admit_standard <- lme(SAPSP_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_indep_admit_standard)

model_SAPSP_randslope_car1_admit_standard <- lme(SAPSP_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_car1_admit_standard)
model_SAPSP_randslope_comsymm_admit_standard <- lme(SAPSP_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SAPSP_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_comsymm_admit_standard)

#indep is better

model_SAPSP_ERS_main_admit_standard <- lme(
  SAPSP_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSP_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_main_admit_standard)

model_SAPSP_ERS_interaction_admit_standard <- lme(
  SAPSP_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SAPSP_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_interaction_admit_standard)

AIC(model_SAPSP_main_admit_standard, model_SAPSP_randint_admit_standard, model_SAPSP_randslope_indep_admit_standard, model_SAPSP_randslope_comsymm_admit_standard, model_SAPSP_ERS_main_admit_standard, model_SAPSP_ERS_interaction_admit_standard)
anova(model_SAPSP_main_admit_standard, model_SAPSP_randint_admit_standard, model_SAPSP_randslope_indep_admit_standard, model_SAPSP_randslope_comsymm_admit_standard, model_SAPSP_ERS_main_admit_standard, model_SAPSP_ERS_interaction_admit_standard)

##onset time
model_SAPSP_main_onset_standard <-  gls(SAPSP_s ~ Time_onset, data = merged_long_SAPSP_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SAPSP_main_onset_standard)  

model_SAPSP_randint_onset_standard <- lme(SAPSP_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_SAPSP_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSP_randint_onset_standard)

model_SAPSP_randslope_indep_onset_standard <- lme(SAPSP_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_indep_onset_standard)

model_SAPSP_randslope_car1_onset_standard <- lme(SAPSP_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_car1_onset_standard)
model_SAPSP_randslope_comsymm_onset_standard <- lme(SAPSP_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SAPSP_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SAPSP_randslope_comsymm_onset_standard)

#indep is better

model_SAPSP_ERS_main_onset_standard <- lme(
  SAPSP_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSP_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_main_onset_standard)

model_SAPSP_ERS_interaction_onset_standard <- lme(
  SAPSP_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SAPSP_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SAPSP_ERS_interaction_onset_standard)

AIC(model_SAPSP_main_onset_standard, model_SAPSP_randint_onset_standard, model_SAPSP_randslope_indep_onset_standard, model_SAPSP_randslope_comsymm_onset_standard, model_SAPSP_ERS_main_onset_standard, model_SAPSP_ERS_interaction_onset_standard)
anova(model_SAPSP_main_onset_standard, model_SAPSP_randint_onset_standard, model_SAPSP_randslope_indep_onset_standard, model_SAPSP_randslope_comsymm_onset_standard, model_SAPSP_ERS_main_onset_standard, model_SAPSP_ERS_interaction_onset_standard)




# SANS E
merged_long_SANSE_ERS_scaled <- merged_long_SANSE_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    SANSE_s = as.numeric(scale(SANSE))
  )


model_SANSE_main_admit_standard <-  gls(SANSE_s ~ Time_admit, data = merged_long_SANSE_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SANSE_main_admit_standard)  

model_SANSE_randint_admit_standard <- lme(SANSE_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_SANSE_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSE_randint_admit_standard)

model_SANSE_randslope_indep_admit_standard <- lme(SANSE_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_indep_admit_standard)

model_SANSE_randslope_car1_admit_standard <- lme(SANSE_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_car1_admit_standard)
model_SANSE_randslope_comsymm_admit_standard <- lme(SANSE_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSE_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_comsymm_admit_standard)

#indep is better

model_SANSE_ERS_main_admit_standard <- lme(
  SANSE_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SANSE_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_main_admit_standard)

model_SANSE_ERS_interaction_admit_standard <- lme(
  SANSE_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SANSE_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_interaction_admit_standard)

AIC(model_SANSE_main_admit_standard, model_SANSE_randint_admit_standard, model_SANSE_randslope_indep_admit_standard, model_SANSE_randslope_comsymm_admit_standard, model_SANSE_ERS_main_admit_standard, model_SANSE_ERS_interaction_admit_standard)
anova(model_SANSE_main_admit_standard, model_SANSE_randint_admit_standard, model_SANSE_randslope_indep_admit_standard, model_SANSE_randslope_comsymm_admit_standard, model_SANSE_ERS_main_admit_standard, model_SANSE_ERS_interaction_admit_standard)

##onset time
model_SANSE_main_onset_standard <-  gls(SANSE_s ~ Time_onset, data = merged_long_SANSE_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SANSE_main_onset_standard)  

model_SANSE_randint_onset_standard <- lme(SANSE_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_SANSE_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSE_randint_onset_standard)

model_SANSE_randslope_indep_onset_standard <- lme(SANSE_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_indep_onset_standard)

model_SANSE_randslope_car1_onset_standard <- lme(SANSE_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_car1_onset_standard)
model_SANSE_randslope_comsymm_onset_standard <- lme(SANSE_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSE_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSE_randslope_comsymm_onset_standard)

#indep is better

model_SANSE_ERS_main_onset_standard <- lme(
  SANSE_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SANSE_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_main_onset_standard)

model_SANSE_ERS_interaction_onset_standard <- lme(
  SANSE_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SANSE_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSE_ERS_interaction_onset_standard)

AIC(model_SANSE_main_onset_standard, model_SANSE_randint_onset_standard, model_SANSE_randslope_indep_onset_standard, model_SANSE_randslope_comsymm_onset_standard, model_SANSE_ERS_main_onset_standard, model_SANSE_ERS_interaction_onset_standard)
anova(model_SANSE_main_onset_standard, model_SANSE_randint_onset_standard, model_SANSE_randslope_indep_onset_standard, model_SANSE_randslope_comsymm_onset_standard, model_SANSE_ERS_main_onset_standard, model_SANSE_ERS_interaction_onset_standard)


# SANS A
merged_long_SANSA_ERS_scaled <- merged_long_SANSA_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    SANSA_s = as.numeric(scale(SANSA))
  )


model_SANSA_main_admit_standard <-  gls(SANSA_s ~ Time_admit, data = merged_long_SANSA_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SANSA_main_admit_standard)  

model_SANSA_randint_admit_standard <- lme(SANSA_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_SANSA_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSA_randint_admit_standard)

model_SANSA_randslope_indep_admit_standard <- lme(SANSA_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSA_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_indep_admit_standard)

model_SANSA_randslope_car1_admit_standard <- lme(SANSA_s ~ Time_admit, random = ~ Time_admit| ID, data=merged_long_SANSA_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_car1_admit_standard)
model_SANSA_randslope_comsymm_admit_standard <- lme(SANSA_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_SANSA_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_comsymm_admit_standard)

#indep is better

model_SANSA_ERS_main_admit_standard <- lme(
  SANSA_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SANSA_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_main_admit_standard)

model_SANSA_ERS_interaction_admit_standard <- lme(
  SANSA_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_SANSA_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_interaction_admit_standard)

AIC(model_SANSA_main_admit_standard, model_SANSA_randint_admit_standard, model_SANSA_randslope_indep_admit_standard, model_SANSA_randslope_comsymm_admit_standard, model_SANSA_ERS_main_admit_standard, model_SANSA_ERS_interaction_admit_standard)
anova(model_SANSA_main_admit_standard, model_SANSA_randint_admit_standard, model_SANSA_randslope_indep_admit_standard, model_SANSA_randslope_comsymm_admit_standard, model_SANSA_ERS_main_admit_standard, model_SANSA_ERS_interaction_admit_standard)

##onset time
model_SANSA_main_onset_standard <-  gls(SANSA_s ~ Time_onset, data = merged_long_SANSA_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_SANSA_main_onset_standard)  

model_SANSA_randint_onset_standard <- lme(SANSA_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_SANSA_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSA_randint_onset_standard)

model_SANSA_randslope_indep_onset_standard <- lme(SANSA_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_indep_onset_standard)

model_SANSA_randslope_car1_onset_standard <- lme(SANSA_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_car1_onset_standard)
model_SANSA_randslope_comsymm_onset_standard <- lme(SANSA_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_SANSA_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_SANSA_randslope_comsymm_onset_standard)

#indep is better

model_SANSA_ERS_main_onset_standard <- lme(
  SANSA_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SANSA_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_main_onset_standard)

model_SANSA_ERS_interaction_onset_standard <- lme(
  SANSA_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_SANSA_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_SANSA_ERS_interaction_onset_standard)

AIC(model_SANSA_main_onset_standard, model_SANSA_randint_onset_standard, model_SANSA_randslope_indep_onset_standard, model_SANSA_randslope_comsymm_onset_standard, model_SANSA_ERS_main_onset_standard, model_SANSA_ERS_interaction_onset_standard)
anova(model_SANSA_main_onset_standard, model_SANSA_randint_onset_standard, model_SANSA_randslope_indep_onset_standard, model_SANSA_randslope_comsymm_onset_standard, model_SANSA_ERS_main_onset_standard, model_SANSA_ERS_interaction_onset_standard)


# GAF
merged_long_GAF_ERS_scaled <- merged_long_GAF_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    GAF_s = as.numeric(scale(GAF))
  )


model_GAF_main_admit_standard <-  gls(GAF_s ~ Time_admit, data = merged_long_GAF_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_GAF_main_admit_standard)  

model_GAF_randint_admit_standard <- lme(GAF_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_GAF_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_GAF_randint_admit_standard)

model_GAF_randslope_indep_admit_standard <- lme(GAF_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_GAF_randslope_indep_admit_standard)

model_GAF_randslope_car1_admit_standard <- lme(GAF_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_car1_admit_standard)
model_GAF_randslope_comsymm_admit_standard <- lme(GAF_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_GAF_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_comsymm_admit_standard)

#indep is better

model_GAF_ERS_main_admit_standard <- lme(
  GAF_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_GAF_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_main_admit_standard)

model_GAF_ERS_interaction_admit_standard <- lme(
  GAF_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_GAF_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_interaction_admit_standard)

AIC(model_GAF_main_admit_standard, model_GAF_randint_admit_standard, model_GAF_randslope_indep_admit_standard, model_GAF_randslope_comsymm_admit_standard, model_GAF_ERS_main_admit_standard, model_GAF_ERS_interaction_admit_standard)
anova(model_GAF_main_admit_standard, model_GAF_randint_admit_standard, model_GAF_randslope_indep_admit_standard, model_GAF_randslope_comsymm_admit_standard, model_GAF_ERS_main_admit_standard, model_GAF_ERS_interaction_admit_standard)

##onset time
model_GAF_main_onset_standard <-  gls(GAF_s ~ Time_onset, data = merged_long_GAF_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_GAF_main_onset_standard)  

model_GAF_randint_onset_standard <- lme(GAF_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_GAF_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_GAF_randint_onset_standard)

model_GAF_randslope_indep_onset_standard <- lme(GAF_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_GAF_randslope_indep_onset_standard)

model_GAF_randslope_car1_onset_standard <- lme(GAF_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_car1_onset_standard)
model_GAF_randslope_comsymm_onset_standard <- lme(GAF_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_GAF_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_GAF_randslope_comsymm_onset_standard)

#indep is better

model_GAF_ERS_main_onset_standard <- lme(
  GAF_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_GAF_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_main_onset_standard)

model_GAF_ERS_interaction_onset_standard <- lme(
  GAF_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_GAF_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_GAF_ERS_interaction_onset_standard)

AIC(model_GAF_main_onset_standard, model_GAF_randint_onset_standard, model_GAF_randslope_indep_onset_standard, model_GAF_randslope_comsymm_onset_standard, model_GAF_ERS_main_onset_standard, model_GAF_ERS_interaction_onset_standard)
anova(model_GAF_main_onset_standard, model_GAF_randint_onset_standard, model_GAF_randslope_indep_onset_standard, model_GAF_randslope_comsymm_onset_standard, model_GAF_ERS_main_onset_standard, model_GAF_ERS_interaction_onset_standard)



# FIQ
merged_long_FIQ_ERS_scaled <- merged_long_FIQ_ERS %>%
  mutate(
    Time_onset_s = as.numeric(scale(Time_onset)),
    Time_admit_s = as.numeric(scale(Time_admit)),
    Total_ERS_s = as.numeric(scale(Total_ERS)),
    FIQ_s = as.numeric(scale(FIQ))
  )


model_FIQ_main_admit_standard <-  gls(FIQ_s ~ Time_admit, data = merged_long_FIQ_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_FIQ_main_admit_standard)  

model_FIQ_randint_admit_standard <- lme(FIQ_s ~ Time_admit, random = ~ 1 | ID, data=merged_long_FIQ_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_FIQ_randint_admit_standard)

model_FIQ_randslope_indep_admit_standard <- lme(FIQ_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_indep_admit_standard)

model_FIQ_randslope_car1_admit_standard <- lme(FIQ_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS_scaled,correlation = corCAR1(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_car1_admit_standard)
model_FIQ_randslope_comsymm_admit_standard <- lme(FIQ_s ~ Time_admit, random = ~ Time_admit | ID, data=merged_long_FIQ_ERS_scaled,correlation = corCompSymm(form = ~ Time_admit | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_comsymm_admit_standard)

#indep is better

model_FIQ_ERS_main_admit_standard <- lme(
  FIQ_s       ~ Time_admit + Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_FIQ_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_main_admit_standard)

model_FIQ_ERS_interaction_admit_standard <- lme(
  FIQ_s       ~ Time_admit * Total_ERS_s,           
  random      = ~ Time_admit | ID,                 
  data        = merged_long_FIQ_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_interaction_admit_standard)

AIC(model_FIQ_main_admit_standard, model_FIQ_randint_admit_standard, model_FIQ_randslope_indep_admit_standard, model_FIQ_randslope_comsymm_admit_standard, model_FIQ_ERS_main_admit_standard, model_FIQ_ERS_interaction_admit_standard)
anova(model_FIQ_main_admit_standard, model_FIQ_randint_admit_standard, model_FIQ_randslope_indep_admit_standard, model_FIQ_randslope_comsymm_admit_standard, model_FIQ_ERS_main_admit_standard, model_FIQ_ERS_interaction_admit_standard)

##onset time
model_FIQ_main_onset_standard <-  gls(FIQ_s ~ Time_onset, data = merged_long_FIQ_ERS_scaled, na.action = na.omit, method = "ML")
summary(model_FIQ_main_onset_standard)  

model_FIQ_randint_onset_standard <- lme(FIQ_s ~ Time_onset, random = ~ 1 | ID, data=merged_long_FIQ_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_FIQ_randint_onset_standard)

model_FIQ_randslope_indep_onset_standard <- lme(FIQ_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS_scaled, na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_indep_onset_standard)

model_FIQ_randslope_car1_onset_standard <- lme(FIQ_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS_scaled,correlation = corCAR1(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_car1_onset_standard)
model_FIQ_randslope_comsymm_onset_standard <- lme(FIQ_s ~ Time_onset, random = ~ Time_onset | ID, data=merged_long_FIQ_ERS_scaled,correlation = corCompSymm(form = ~ Time_onset | ID),na.action=na.omit, method = "ML")
summary(model_FIQ_randslope_comsymm_onset_standard)

#indep is better

model_FIQ_ERS_main_onset_standard <- lme(
  FIQ_s       ~ Time_onset + Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_FIQ_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_main_onset_standard)

model_FIQ_ERS_interaction_onset_standard <- lme(
  FIQ_s       ~ Time_onset * Total_ERS_s,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_FIQ_ERS_scaled,
  method      = "ML",
  na.action   = na.omit
)
summary(model_FIQ_ERS_interaction_onset_standard)

AIC(model_FIQ_main_onset_standard, model_FIQ_randint_onset_standard, model_FIQ_randslope_indep_onset_standard, model_FIQ_randslope_comsymm_onset_standard, model_FIQ_ERS_main_onset_standard, model_FIQ_ERS_interaction_onset_standard)
anova(model_FIQ_main_onset_standard, model_FIQ_randint_onset_standard, model_FIQ_randslope_indep_onset_standard, model_FIQ_randslope_comsymm_onset_standard, model_FIQ_ERS_main_onset_standard, model_FIQ_ERS_interaction_onset_standard)




# Demographics ----
# in-study and out of study
fitted_data <- getData(model_GAF_ERS_interaction_onset)
ids_used <- unique(fitted_data$ID)


library(readxl)
library(ggplot2)

stable <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/stable.sav")
Combined_ERS <- read_excel("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/Combined_ERS.xlsx", sheet = "Raw_ERS")
Raw_ERS <- read_excel("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/Combined_ERS.xlsx", sheet = "Raw_ERS")
Raw_ERS <- Raw_ERS[,1:9]
Raw_ERS[Raw_ERS=="Nil"] <- NA
table(rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Cannabis_Use", "Childhood_Adversity", "Ethnic_Minority", "Obstetric_comp", "Urbanicity")])))
apply(Raw_ERS[,c("Paternal_Age", "Cannabis_Use", "Childhood_Adversity", "Ethnic_Minority", "Obstetric_comp", "Urbanicity")], 2, table, useNA="always") # remove OC because of large (65.0%) % missing
table(rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Cannabis_Use", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))) # remove IDs with only 1 or 2  risks
Raw_ERS$include <- 1
Raw_ERS$include[rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Cannabis_Use", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))<3] <- 0
table(Raw_ERS$include)

table(rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))) # remove IDs with only 1 or 2  risks
Raw_ERS$include_nocann <- 1
Raw_ERS$include_nocann[rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))<3] <- 0
table(Raw_ERS$include_nocann)
Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")] <- apply(Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")], 2, as.numeric)
Raw_ERS$ERS_nocann <- NA
Raw_ERS$ERS_nocann[Raw_ERS$include_nocann==1] <- rowSums(Raw_ERS[Raw_ERS$include_nocann==1, c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")], na.rm=TRUE)

ERS_dat <- merge(Combined_ERS, Raw_ERS[,c("ID", "include", "include_nocann", "ERS_nocann")], by="ID", all.x=TRUE)
table(ERS_dat$include, ERS_dat$include_nocann)

kun_dat <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/Collaborations/Yang Relapse 2024/Data/kun_dat.sav")
kun_vars <- c("ID", names(kun_dat)[c(grep("slope_", names(kun_dat)), grep("inter_", names(kun_dat)))])
ERS_dat <- merge(ERS_dat, kun_dat[,kun_vars], by="ID", all.x=TRUE)
dx_longitudinal <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/dx longitudinal.sav")
ERS_dat <- merge(ERS_dat, dx_longitudinal[,c("id", "dx_01_all","dx01_5", "dxlv20_5", "dx01_7")], by.x="ID", by.y="id", all.x=TRUE)
ERS_dat <- merge(ERS_dat, stable, by="ID", all.x=TRUE)
sx_dat <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/SANS_SAPS_long_ERS.sav") %>%
  select(ID,Age_BL_actual,Age_6M_actual,
         Age_24M_actual,Age_48M_actual,Age_10Y_actual,Age_20Y_actual,Age_25Y_actual,Age_27Y_actual,Age_6M_imp,Age_24M_imp,Age_48M_imp,Age_10Y_imp,Age_20Y_imp,Age_25Y_imp,Age_27Y_imp,
         Time_BL_onset, Time_6M_onset, Time_24M_onset,Time_48M_onset,
         Time_10Y_onset,Time_20Y_onset,Time_25Y_onset,Time_27Y_onset,
         Time_BL_admit,Time_6M_admit,Time_24M_admit,Time_48M_admit,
         Time_10Y_admit,Time_20Y_admit,Time_25Y_admit,Time_27Y_admit,
         SANSE_BL_fascoring,SANSA_BL_fascoring,SAPSP_BL_fascoring,SAPSD_BL_fascoring,
         SANSE_6M_fascoring,SANSA_6M_fascoring,SAPSP_6M_fascoring,SAPSD_6M_fascoring,
         SANSE_24M_fascoring,SANSA_24M_fascoring,SAPSP_24M_fascoring,SAPSD_24M_fascoring,
         SANSE_48M_fascoring,SANSA_48M_fascoring,SAPSP_48M_fascoring,SAPSD_48M_fascoring,
         SANSE_10Y_fascoring,SANSA_10Y_fascoring,SAPSP_10Y_fascoring,SAPSD_10Y_fascoring,
         SANSE_20Y_fascoring,SANSA_20Y_fascoring,SAPSP_20Y_fascoring,SAPSD_20Y_fascoring,
         SANSE_25Y_fascoring,SANSA_25Y_fascoring,SAPSP_25Y_fascoring,SAPSD_25Y_fascoring,
         Time_GAF_Child_onset,Time_GAF_Child_BL,GAF_Child,
         Time_GAF_EA_BL,Time_GAF_EA_onset,GAF_EA,Time_GAF_LA_BL,
         Time_GAF_LA_onset,GAF_LA,GAF_BL,
         GAF_24M,GAF_48M,GAF_10Y,GAF_20Y,GAF_25Y,
         Age_Child,Age_EA,Age_LA,Age_AAIQ_premorbid,Time_AAIQ_premorbid_onset, Time_AAIQ_premorbid_admit, AAIQ_premorbid,
         FIQ_BL,FIQ_6M,FIQ_24M,FIQ_20Y,FIQ_25Y, rk_depr01, rk_depr06, rk_depr24, rk_depr48, rk_deprx10, SCID_D_XXV, Total_ERS
  ) 



ERS_dat <- merge(ERS_dat, sx_dat, by="ID", all.x=TRUE)
alljun09 <- read_sav("W:/Psych/EPI-SCMHP-Data/Raw_Data/BL to 48m data/alljun09.sav")
ERS_dat <- merge(ERS_dat, alljun09[,c("ID", "SO1011")], by="ID")

x <- ERS_dat$Total_ERS[ERS_dat$include == 1]
h <- hist(x, include.lowest = TRUE)


ggplot(data.frame(x), aes(x)) +
  geom_histogram(breaks = h$breaks,binwidth=1, fill="#990000", color="#e9ecef", alpha=0.9) +
  labs(title = "Distribution of environmental risk",
       x = "ERS", y = "Count") +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

ggplot(ERS_dat[ERS_dat$include==1,], 
       aes(x = factor(Total_ERS, levels = sort(unique(Total_ERS))))) +
  geom_bar(fill = "#990000", color = "#e9ecef", alpha = 0.9) +
  ggtitle("Distribution of environmental risk") +
  xlab("ERS") + ylab("Count")


h2 <- hist(ERS_dat[ERS_dat$include_nocann==1, "ERS_nocann"])
ggplot(ERS_dat[ERS_dat$include_nocann==1,], aes(x=ERS_nocann)) +
  geom_histogram(breaks = h$breaks, binwidth=1, fill="#990000", color="#e9ecef", alpha=0.9) +
  ggtitle("Distribution of environmental risk") + xlab("ERS (without cannabis)") + ylab("Count")

ggplot(ERS_dat[ERS_dat$include_nocann==1,], 
       aes(x = factor(Total_ERS, levels = sort(unique(Total_ERS))))) +
  geom_bar(fill = "#990000", color = "#e9ecef", alpha = 0.9) +
  ggtitle("Distribution of environmental risk") +
  xlab("ERS (without cannabis)") + ylab("Count")


table(ERS_dat[ERS_dat$include==1 & ERS_dat$population==1 & ERS_dat$ineligible==0, "d_sex"])
round(100*table(ERS_dat[ERS_dat$include==1 & ERS_dat$population==1 & ERS_dat$ineligible==0, "d_sex"])/sum(table(ERS_dat[ERS_dat$include==1 & ERS_dat$population==1 & ERS_dat$ineligible==0, "d_sex"])), 2)
mean(ERS_dat[ERS_dat$include==1 & ERS_dat$population==1 & ERS_dat$ineligible==0, "Age_BL_actual.x"], na.rm=TRUE)
sd(ERS_dat[ERS_dat$include==1, "Age_BL_actual.x"], na.rm=TRUE)
var.test(ERS_dat[ERS_dat$include==1, "Age_BL_actual.x"], ERS_dat[ERS_dat$include==0, "Age_BL_actual.x"], na.rm=TRUE)
t.test(ERS_dat[ERS_dat$include==1, "Age_BL_actual.x"], ERS_dat[ERS_dat$include==0, "Age_BL_actual.x"], var.equal = TRUE ,na.rm=TRUE)
table(ERS_dat[ERS_dat$include==1, "d_race_complete"])
round(100*table(ERS_dat[ERS_dat$include==1, "d_race_complete"])/sum(table(ERS_dat[ERS_dat$include==1, "d_race_complete"])), 2)
table(ERS_dat[ERS_dat$include==1, "dxlv20_5"])
round(100*table(ERS_dat[ERS_dat$include==1, "dxlv20_5"])/sum(table(ERS_dat[ERS_dat$include==1, "dxlv20_5"])), 2)

aggregate(ERS_dat[ERS_dat$include==1, "Total_ERS"], by=list(ERS_dat[ERS_dat$include==1, "dxlv20_5"]), mean, na.rm=TRUE)
aggregate(ERS_dat[ERS_dat$include==1, "Total_ERS"], by=list(ERS_dat[ERS_dat$include==1, "dxlv20_5"]), sd, na.rm=TRUE)

chisq.test(ERS_dat[ERS_dat$include==1, "Total_ERS"], ERS_dat[ERS_dat$include==1, "dxlv20_5"])
cohen.d(ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,2), "Total_ERS"]~ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,2), "dxlv20_5"])
cohen.d(ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,3), "Total_ERS"]~ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,3), "dxlv20_5"])
cohen.d(ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,4), "Total_ERS"]~ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,4), "dxlv20_5"])
cohen.d(ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,5), "Total_ERS"]~ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% c(1,5), "dxlv20_5"])
cohen.d(ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 == 1, "Total_ERS"], ERS_dat[ERS_dat$include==1 & ERS_dat$dxlv20_5 %in% 2:4, "Total_ERS"], na.rm = T)






# Contrasts ----
library(readxl)
Death_clean <- read.csv("W:/Psych/EPI-SCMHP-Data/Raw_Data/Death/Death_Clean.csv")


ERS_dat_in <- ERS_dat %>% 
  filter(ID %in% ids_used) %>% 
  filter(population==1 & ineligible==0)


ERS_dat_out <- ERS_dat %>% 
  filter(! ID %in% ids_used) %>% 
  left_join( Death_clean[,c("ID","Death_by_participation_date")], by = "ID") %>%
  filter(Death_by_participation_date>2 | is.na(Death_by_participation_date>2))

ERS_dat_out_include <- ERS_dat_out %>% 
  filter(include == 1) 

ERS_dat_out_exclude <- ERS_dat_out %>% 
  filter(include == 0)  


#ERS summary
mean(ERS_dat_in$Total_ERS, na.rm = TRUE)
sd(ERS_dat_in$Total_ERS, na.rm = TRUE)
cor(ERS_dat_in$Total_ERS, ERS_dat_in$d_ses, use = "pairwise.complete.obs")

sort(table(ERS_dat_in$Total_ERS), decreasing = TRUE)

#t-test comparing ERS between who are not in the analysis due to death and those who are in the analysis
out_due_to_death <- ERS_dat %>% 
  filter(! ID %in% ids_used) %>% 
  left_join( Death_clean[,c("ID","Death_by_participation_date")], by = "ID") %>%
  filter(! (Death_by_participation_date>2 | is.na(Death_by_participation_date>2)))

mean(out_due_to_death$Total_ERS, na.rm = TRUE)
sd(out_due_to_death$Total_ERS, na.rm = TRUE)
var.test(ERS_dat_in$Total_ERS, out_due_to_death$Total_ERS, na.rm = TRUE)
t.test(ERS_dat_in$Total_ERS, out_due_to_death$Total_ERS, var.equal = ,na.rm = TRUE)


#sex
in_study_sex <- table(ERS_dat_in$d_sex)
round(100*table(ERS_dat_in$d_sex)/sum(table(ERS_dat_in$d_sex)), 2)
out_study_sex <- table(ERS_dat_out$d_sex)
round(100*table(ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "d_sex"])/sum(table(ERS_dat_out[ ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "d_sex"])), 2)
chisq.test(rbind(in_study_sex,out_study_sex))

out_study_sex_include <- table(ERS_dat_out_include$d_sex)
round(100*table(ERS_dat_out_include$d_sex)/sum(table(ERS_dat_out_include$d_sex)), 2)

out_study_sex_exclude <- table(ERS_dat_out_exclude$d_sex)
round(100*table(ERS_dat_out_exclude$d_sex)/sum(table(ERS_dat_out_exclude$d_sex)), 2)


chisq.test(rbind(c(294,222), c(40, 30)))
chisq.test(rbind(c(294,222), c(23, 10)))

#race
in_study_race <- table(ERS_dat_in$d_race_complete)
round(100*table(ERS_dat_in$d_race_complete)/sum(table(ERS_dat_in$d_race_complete)), 2)
out_study_race <- table(ERS_dat_out$d_race_complete)
round(100*table(ERS_dat_out$d_race_complete)/sum(table(ERS_dat_out$d_race_complete)), 2)
chisq.test(rbind(c(1,11,78, 414,4,8),c(1,5,17,78,0,2)))

out_study_race_include <- table(ERS_dat_out_include$d_race_complete)
round(100*table(ERS_dat_out_include$d_race_complete)/sum(table(ERS_dat_out_include$d_race_complete)), 2)
chisq.test(rbind(c(1,11,78, 414,4,8),c(0,1,0,12,56,0,1)))

out_study_race_exclude <- table(ERS_dat_out_exclude$d_race_complete)
round(100*table(ERS_dat_out_exclude$d_race_complete)/sum(table(ERS_dat_out_exclude$d_race_complete)), 2)
chisq.test(rbind(c(1,11,78, 414,4,8),c(1,4,0,5,22)))



#dxlv20_5
diagnosis_in_study <- table(ERS_dat_in$dxlv20_5)
round(100*table(ERS_dat_in$dxlv20_5)/sum(table(ERS_dat_in$dxlv20_5)), 2)
diagnosis_out_study <- table(ERS_dat_out$dxlv20_5)
round(100*table(ERS_dat_out$dxlv20_5)/sum(table(ERS_dat_out$dxlv20_5)), 2)
chisq.test(rbind(diagnosis_in_study,diagnosis_out_study))

diagnosis_out_study_include <- table(ERS_dat_out_include$dxlv20_5)
round(100*diagnosis_out_study_include/sum(diagnosis_out_study_include),2)
chisq.test(rbind( c(253,131,51,	47,32,2), c(22,8,16,17,7)))

diagnosis_out_study_exclude <- table(ERS_dat_out_exclude$dxlv20_5)
round(100*diagnosis_out_study_exclude/sum(diagnosis_out_study_exclude),2)
chisq.test(rbind( c(253,131,51,	47,32,2), c(21,1,6,4,1)))

#dx01_5
ERS_dat_in$dx01_5[ERS_dat_in$dx01_7 %in% 1:3 ] <- 1 
ERS_dat_out$dx01_5[ERS_dat_out$dx01_7 %in% 1:3 ] <- 1 
ERS_dat_out_include$dx01_5[ERS_dat_out_include$dx01_7 %in% 1:3 ] <- 1 
ERS_dat_out_exclude$dx01_5[ERS_dat_out_exclude$dx01_7 %in% 1:3 ] <- 1 


diagnosis_in_study <- table(ERS_dat_in$dx01_5)
round(100*diagnosis_in_study/sum(diagnosis_in_study), 2)
diagnosis_out_study <- table(ERS_dat_out$dx01_5)
round(100*diagnosis_out_study/sum(diagnosis_out_study), 2)
chisq.test(rbind(diagnosis_in_study,diagnosis_out_study))

diagnosis_out_study_include <- table(ERS_dat_out_include$dx01_5)
round(100*diagnosis_out_study_include/sum(diagnosis_out_study_include), 2)
chisq.test(rbind( c(152,119,83,142,20), c(17,10,16,22,5) ))

diagnosis_out_study_exclude <- table(ERS_dat_out_exclude$dx01_5)
round(100*diagnosis_out_study_exclude/sum(diagnosis_out_study_exclude), 2)
chisq.test(rbind( c(152,119,83,142,20), c(12,2,8,10,1) ))


# checking a couple of things here 
neither <- ERS_dat$ID[ ! ERS_dat$ID %in% c(ERS_dat_in$ID, ERS_dat_out$ID) ] # people who are in neither in-study nor out-study
unclassified_id <- sort(c(neither, ERS_dat_in$ID[is.na(ERS_dat_in$dx01_5)] , ERS_dat_out$ID[is.na(ERS_dat_out$dx01_5)])) # people who are not in the dx01_5 table
View(ERS_dat[ERS_dat$ID %in% unclassified_id, c("ID", "dx_01_all")])


#ethnicity
race_in_study <- table(ERS_dat_in$SO1011)
round(100*race_in_study /sum(race_in_study), 2)
race_out_study <- table(ERS_dat_out$SO1011)
round(100*race_out_study/sum(race_out_study), 2)
chisq.test(rbind(race_in_study,race_out_study))

race_out_study_include <- table(ERS_dat_out_include$SO1011)
round(100*race_out_study_include/sum(race_out_study_include), 2)
chisq.test(rbind(c(78,	37,	390,	1,	10),c(12,3,54,0,	1)))

race_out_study_exclude <- table(ERS_dat_out_exclude$SO1011)
round(100*race_out_study_exclude/sum(race_out_study_exclude), 2)
chisq.test(rbind(c(78,	37,	390,	1,	10),c(5,4,19,1,5)))



#Socioeconomic
ERS_dat_in$ses_reverse <- 8-ERS_dat_in$d_ses_complete
ERS_dat_out$ses_reverse <- 8-ERS_dat_out$d_ses_complete
ERS_dat_out_include$ses_reverse <- 8-ERS_dat_out_include$d_ses_complete
ERS_dat_out_exclude$ses_reverse <- 8-ERS_dat_out_exclude$d_ses_complete

mean(ERS_dat_in$ses_reverse, na.rm=TRUE)
sd(ERS_dat_in$ses_reverse, na.rm=TRUE)
mean(ERS_dat_out$ses_reverse, na.rm=TRUE)
sd(ERS_dat_out$ses_reverse, na.rm=TRUE)
mean(ERS_dat_out_include$ses_reverse, na.rm=TRUE)
sd(ERS_dat_out_include$ses_reverse, na.rm=TRUE)
mean(ERS_dat_out_exclude$ses_reverse, na.rm=TRUE)
sd(ERS_dat_out_exclude$ses_reverse, na.rm=TRUE)

var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "ses_reverse"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "ses_reverse"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "ses_reverse"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "ses_reverse"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$ses_reverse, ERS_dat_out_include$ses_reverse, na.rm = TRUE)
t.test(ERS_dat_in$ses_reverse, ERS_dat_out_include$ses_reverse,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$ses_reverse, ERS_dat_out_exclude$ses_reverse, na.rm = TRUE)
t.test(ERS_dat_in$ses_reverse, ERS_dat_out_exclude$ses_reverse,var.equal = TRUE, na.rm = TRUE)


#age_bl
mean(ERS_dat_in$Age_BL_actual.x, na.rm=TRUE)
sd(ERS_dat_in$Age_BL_actual.x, na.rm=TRUE)
mean(ERS_dat_out$Age_BL_actual.x, na.rm=TRUE)
sd(ERS_dat_out$Age_BL_actual.x, na.rm=TRUE)
mean(ERS_dat_out_include$Age_BL_actual.x, na.rm=TRUE)
sd(ERS_dat_out_include$Age_BL_actual.x, na.rm=TRUE)
mean(ERS_dat_out_exclude$Age_BL_actual.x, na.rm=TRUE)
sd(ERS_dat_out_exclude$Age_BL_actual.x, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "Age_BL_actual.x"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "Age_BL_actual.x"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "Age_BL_actual.x"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "Age_BL_actual.x"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$Age_BL_actual.x, ERS_dat_out_include$Age_BL_actual.x, na.rm = TRUE)
t.test(ERS_dat_in$Age_BL_actual.x, ERS_dat_out_include$Age_BL_actual.x,var.equal = FALSE, na.rm = TRUE)

var.test(ERS_dat_in$Age_BL_actual.x, ERS_dat_out_exclude$Age_BL_actual.x, na.rm = TRUE)
t.test(ERS_dat_in$Age_BL_actual.x, ERS_dat_out_exclude$Age_BL_actual.x,var.equal = TRUE, na.rm = TRUE)


#SAPS P
mean(ERS_dat_in$SAPSP_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_in$SAPSP_BL_fascoreing, na.rm=TRUE)
mean(ERS_dat_out$SAPSP_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out$SAPSP_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_include$SAPSP_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_include$SAPSP_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_exclude$SAPSP_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_exclude$SAPSP_BL_fascoring, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SAPSP_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SAPSP_BL_fascoring"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SAPSP_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SAPSP_BL_fascoring"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$SAPSP_BL_fascoring, ERS_dat_out_include$SAPSP_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SAPSP_BL_fascoring, ERS_dat_out_include$SAPSP_BL_fascoring,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$SAPSP_BL_fascoring, ERS_dat_out_exclude$SAPSP_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SAPSP_BL_fascoring, ERS_dat_out_exclude$SAPSP_BL_fascoring,var.equal = TRUE, na.rm = TRUE)



#SAPS D
mean(ERS_dat_in$SAPSD_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_in$SAPSD_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out$SAPSD_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out$SAPSD_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_include$SAPSD_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_include$SAPSD_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_exclude$SAPSD_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_exclude$SAPSD_BL_fascoring, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SAPSD_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SAPSD_BL_fascoring"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SAPSD_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SAPSD_BL_fascoring"], var.equal = TRUE,na.rm=TRUE)


var.test(ERS_dat_in$SAPSD_BL_fascoring, ERS_dat_out_include$SAPSD_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SAPSD_BL_fascoring, ERS_dat_out_include$SAPSD_BL_fascoring,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$SAPSD_BL_fascoring, ERS_dat_out_exclude$SAPSD_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SAPSD_BL_fascoring, ERS_dat_out_exclude$SAPSD_BL_fascoring,var.equal = TRUE, na.rm = TRUE)





#SANS E
mean(ERS_dat_in$SANSE_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_in$SANSE_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out$SANSE_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out$SANSE_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_include$SANSE_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_include$SANSE_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_exclude$SANSE_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_exclude$SANSE_BL_fascoring, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SANSE_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SANSE_BL_fascoring"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SANSE_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SANSE_BL_fascoring"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$SANSE_BL_fascoring, ERS_dat_out_include$SANSE_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SANSE_BL_fascoring, ERS_dat_out_include$SANSE_BL_fascoring,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$SANSE_BL_fascoring, ERS_dat_out_exclude$SANSE_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SANSE_BL_fascoring, ERS_dat_out_exclude$SANSE_BL_fascoring,var.equal = TRUE, na.rm = TRUE)



#SANS A
mean(ERS_dat_in$SANSA_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_in$SANSA_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out$SANSA_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out$SANSA_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_include$SANSA_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_include$SANSA_BL_fascoring, na.rm=TRUE)
mean(ERS_dat_out_exclude$SANSA_BL_fascoring, na.rm=TRUE)
sd(ERS_dat_out_exclude$SANSA_BL_fascoring, na.rm=TRUE)

var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SANSA_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SANSA_BL_fascoring"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "SANSA_BL_fascoring"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "SANSA_BL_fascoring"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$SANSA_BL_fascoring, ERS_dat_out_include$SANSA_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SANSA_BL_fascoring, ERS_dat_out_include$SANSA_BL_fascoring,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$SANSA_BL_fascoring, ERS_dat_out_exclude$SANSA_BL_fascoring, na.rm = TRUE)
t.test(ERS_dat_in$SANSA_BL_fascoring, ERS_dat_out_exclude$SANSA_BL_fascoring,var.equal = TRUE, na.rm = TRUE)



#GAF
mean(ERS_dat_in$GAF_BL, na.rm=TRUE)
sd(ERS_dat_in$GAF_BL, na.rm=TRUE)
mean(ERS_dat_out$GAF_BL, na.rm=TRUE)
sd(ERS_dat_out$GAF_BL, na.rm=TRUE)
mean(ERS_dat_out$GAF_BL, na.rm=TRUE)
sd(ERS_dat_out$GAF_BL, na.rm=TRUE)
mean(ERS_dat_out_include$GAF_BL, na.rm=TRUE)
sd(ERS_dat_out_include$GAF_BL, na.rm=TRUE)
mean(ERS_dat_out_exclude$GAF_BL, na.rm=TRUE)
sd(ERS_dat_out_exclude$GAF_BL, na.rm=TRUE)


var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "GAF_BL"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "GAF_BL"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "GAF_BL"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "GAF_BL"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$GAF_BL, ERS_dat_out_include$GAF_BL, na.rm = TRUE)
t.test(ERS_dat_in$GAF_BL, ERS_dat_out_include$GAF_BL,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$GAF_BL, ERS_dat_out_exclude$GAF_BL, na.rm = TRUE)
t.test(ERS_dat_in$GAF_BL, ERS_dat_out_exclude$GAF_BL,var.equal = TRUE, na.rm = TRUE)



#FIQ_baseline
mean(ERS_dat_in$FIQ_BL, na.rm=TRUE)
sd(ERS_dat_in$FIQ_BL, na.rm=TRUE)
mean(ERS_dat_out$FIQ_BL, na.rm=TRUE)
sd(ERS_dat_out$FIQ_BL, na.rm=TRUE)
mean(ERS_dat_out_include$FIQ_BL, na.rm=TRUE)
sd(ERS_dat_out_include$FIQ_BL, na.rm=TRUE)
mean(ERS_dat_out_exclude$FIQ_BL, na.rm=TRUE)
sd(ERS_dat_out_exclude$FIQ_BL, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "FIQ_BL"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "FIQ_BL"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "FIQ_BL"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "FIQ_BL"], var.equal = TRUE,na.rm=TRUE)


var.test(ERS_dat_in$FIQ_BL, ERS_dat_out_include$FIQ_BL, na.rm = TRUE)
t.test(ERS_dat_in$FIQ_BL, ERS_dat_out_include$FIQ_BL,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$FIQ_BL, ERS_dat_out_exclude$FIQ_BL, na.rm = TRUE)
t.test(ERS_dat_in$FIQ_BL, ERS_dat_out_exclude$FIQ_BL,var.equal = TRUE, na.rm = TRUE)




#FIQ_6M
mean(ERS_dat_in$FIQ_6M, na.rm=TRUE)
sd(ERS_dat_in$FIQ_6M, na.rm=TRUE)
mean(ERS_dat_out$FIQ_6M, na.rm=TRUE)
sd(ERS_dat_out$FIQ_6M, na.rm=TRUE)
mean(ERS_dat_out_include$FIQ_6M, na.rm=TRUE)
sd(ERS_dat_out_include$FIQ_6M, na.rm=TRUE)
mean(ERS_dat_out_exclude$FIQ_6M, na.rm=TRUE)
sd(ERS_dat_out_exclude$FIQ_6M, na.rm=TRUE)
var.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "FIQ_6M"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "FIQ_6M"], na.rm=TRUE)
t.test(ERS_dat_in[ERS_dat_in$population==1 & ERS_dat_in$ineligible==0, "FIQ_6M"], ERS_dat_out[ERS_dat_out$population==1 & ERS_dat_out$ineligible==0, "FIQ_6M"], var.equal = TRUE,na.rm=TRUE)

var.test(ERS_dat_in$FIQ_6M, ERS_dat_out_include$FIQ_6M, na.rm = TRUE)
t.test(ERS_dat_in$FIQ_6M, ERS_dat_out_include$FIQ_6M,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$FIQ_6M, ERS_dat_out_exclude$FIQ_6M, na.rm = TRUE)
t.test(ERS_dat_in$FIQ_6M, ERS_dat_out_exclude$FIQ_6M,var.equal = TRUE, na.rm = TRUE)




#CO5125
mean(ERS_dat_in$CO5125, na.rm = TRUE)
sd(ERS_dat_in$CO5125, na.rm = TRUE)
mean(ERS_dat_out$CO5125, na.rm = TRUE)
sd(ERS_dat_out$CO5125, na.rm = TRUE)
mean(ERS_dat_out_include$CO5125, na.rm = TRUE)
sd(ERS_dat_out_include$CO5125, na.rm = TRUE)
mean(ERS_dat_out_exclude$CO5125, na.rm = TRUE)
sd(ERS_dat_out_exclude$CO5125, na.rm = TRUE)
var.test(ERS_dat_in$CO5125,ERS_dat_out$CO5125, na.rm=TRUE)
t.test(ERS_dat_in$CO5125, ERS_dat_out$CO5125, var.equal = TRUE, na.rm=TRUE)

var.test(ERS_dat_in$CO5125, ERS_dat_out_include$CO5125, na.rm = TRUE)
t.test(ERS_dat_in$CO5125, ERS_dat_out_include$CO5125,var.equal = TRUE, na.rm = TRUE)

var.test(ERS_dat_in$CO5125, ERS_dat_out_exclude$CO5125, na.rm = TRUE)
t.test(ERS_dat_in$CO5125, ERS_dat_out_exclude$CO5125,var.equal = TRUE, na.rm = TRUE)


aggregate(ERS_dat_in[ERS_dat_in$include==1, "Total_ERS"], by=list(ERS_dat_in[ERS_dat_in$include==1, "dxlv20_5"]), mean, na.rm=TRUE)
aggregate(ERS_dat_in[ERS_dat_in$include==1, "Total_ERS"], by=list(ERS_dat_in[ERS_dat_in$include==1, "dxlv20_5"]), sd, na.rm=TRUE)

chisq.test(ERS_dat_in[ERS_dat_in$include==1, "Total_ERS"], ERS_dat_in[ERS_dat_in$include==1, "dxlv20_5"])
cohen.d(ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,2), "Total_ERS"]~ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,2), "dxlv20_5"])
cohen.d(ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,3), "Total_ERS"]~ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,3), "dxlv20_5"])
cohen.d(ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,4), "Total_ERS"]~ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,4), "dxlv20_5"])
cohen.d(ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,5), "Total_ERS"]~ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% c(1,5), "dxlv20_5"])
cohen.d(ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 == 1, "Total_ERS"], ERS_dat_in[ERS_dat_in$include==1 & ERS_dat_in$dxlv20_5 %in% 2:4, "Total_ERS"], na.rm = T)

chisq.test(ERS_dat_out[ERS_dat_out$include==1, "Total_ERS"], ERS_dat_out[ERS_dat_out$include==1, "dxlv20_5"])
cohen.d(ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,2), "Total_ERS"]~ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,2), "dxlv20_5"])
cohen.d(ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,3), "Total_ERS"]~ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,3), "dxlv20_5"])
cohen.d(ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,4), "Total_ERS"]~ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,4), "dxlv20_5"])
cohen.d(ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,5), "Total_ERS"]~ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% c(1,5), "dxlv20_5"])
cohen.d(ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 == 1, "Total_ERS"], ERS_dat_out[ERS_dat_out$include==1 & ERS_dat_out$dxlv20_5 %in% 2:4, "Total_ERS"], na.rm = T)




# plot model implied trajactories ----

#SAPSP

#SAPSP
coefs_SAPSP <- fixef(model_SAPSP_ERS_interaction_onset)
beta0_SAPSP <- coefs_SAPSP["(Intercept)"]
beta1_SAPSP <- coefs_SAPSP["Time_onset"]
beta2_SAPSP <- coefs_SAPSP["Total_ERS"]
beta3_SAPSP <- coefs_SAPSP["Time_onset:Total_ERS"]
high_ERS_SAPSP <- summary(merged_long_SAPSP_ERS$Total_ERS)[5]
low_ERS_SAPSP <- summary(merged_long_SAPSP_ERS$Total_ERS)[2]
f_low_SAPSP <- function(Time_onset) {beta0_SAPSP + beta1_SAPSP*Time_onset + beta2_SAPSP*low_ERS_SAPSP + beta3_SAPSP*low_ERS_SAPSP*Time_onset}
f_high_SAPSP <- function(Time_onset) {beta0_SAPSP + beta1_SAPSP*Time_onset + beta2_SAPSP*high_ERS_SAPSP + beta3_SAPSP*high_ERS_SAPSP*Time_onset}
Vb <- vcov(model_SAPSP_ERS_interaction_onset)
X <- model.matrix(
  ~ Time_onset * Total_ERS,
  data = pred_df
)
se_pred <- sqrt( rowSums((X %*% Vb) * X) )
fit_pred <- X %*% fixef(model_SAPSP_ERS_interaction_onset)
fit_pred <- X %*% fixef(model_SAPSP_ERS_interaction_onset)
pred_df <- pred_df %>%
  mutate(
    fit   = as.numeric(fit_pred),  # convert from 1-column matrix
    se    = se_pred,
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )
library(ggplot2)
ggplot(merged_long_SAPSP_ERS, aes(x = Time_onset, y = SAPSP)) +
  stat_function(aes(colour = "High ERS"), fun = f_high_SAPSP, size = 1.5) +
  stat_function(aes(colour = "Low ERS"),  fun = f_low_SAPSP,  size = 1.5) +
  scale_colour_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown", "Low ERS" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(
    title = "SAPS P over time",
    y     = "SAPSP"
  ) +
  theme_bw()
ggplot() +
  geom_ribbon(
    data = pred_df,
    aes(
      x    = Time_onset,
      ymin = lower,
      ymax = upper,
      fill = ERS_group
    ),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  stat_function(
    aes(colour = "High ERS"),
    fun  = f_high_SAPSP,
    size = 1.5
  ) +
  stat_function(
    aes(colour = "Low ERS"),
    fun  = f_low_SAPSP,
    size = 1.5
  ) +
  scale_colour_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_fill_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(
    title = "SAPS P over time",
    y     = "SAPSP"
  ) +
  theme_bw()
Time_seq <- seq(
  min(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  max(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  length.out = 200
)
pred_df <- expand.grid(
  Time_onset = Time_seq,
  Total_ERS   = c(low_ERS_SAPSP, high_ERS_SAPSP)
) %>%
  mutate(
    ERS_group = ifelse(
      Total_ERS == low_ERS_SAPSP, "Low ERS", "High ERS"
    )
  )
Vb <- vcov(model_SAPSP_ERS_interaction_onset)
X  <- model.matrix(
  ~ Time_onset * Total_ERS,
  data = pred_df
)
se_pred <- sqrt( rowSums((X %*% Vb) * X) )
fit_pred <- as.numeric(X %*% fixef(model_SAPSP_ERS_interaction_onset))
pred_df <- pred_df %>%
  mutate(
    fit   = fit_pred,
    se    = se_pred,
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )
ggplot() +
  geom_ribbon(
    data        = pred_df,
    aes(
      x    = Time_onset,
      ymin = lower,
      ymax = upper,
      fill = ERS_group
    ),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(
      x      = Time_onset,
      y      = fit,
      colour = ERS_group
    ),
    size = 1.2
  ) +
  scale_colour_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_fill_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom", limits = c(NA, 30) ) +
  labs(
    title = "SAPS P over time",
    y     = "SAPSP"
  ) +
  theme_bw()
Time_seq <- seq(
  min(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  max(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  length.out = 200
)
Time_seq <- seq(
  min(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  max(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  length.out = 200
)
pred_df <- expand.grid(
  Time_onset = Time_seq,
  Total_ERS   = c(low_ERS_SAPSP, high_ERS_SAPSP)
) %>%
  mutate(
    ERS_group = ifelse(
      Total_ERS == low_ERS_SAPSP, "Low ERS", "High ERS"
    )
  )
Vb <- vcov(model_SAPSP_ERS_interaction_onset)
X  <- model.matrix(
  ~ Time_onset * Total_ERS,
  data = pred_df
)
se_pred <- sqrt( rowSums((X %*% Vb) * X) )
fit_pred <- as.numeric(X %*% fixef(model_SAPSP_ERS_interaction_onset))
pred_df <- pred_df %>%
  mutate(
    fit   = fit_pred,
    se    = se_pred,
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )
ggplot() +
  geom_ribbon(
    data        = pred_df,
    aes(
      x    = Time_onset,
      ymin = lower,
      ymax = upper,
      fill = ERS_group
    ),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(
      x      = Time_onset,
      y      = fit,
      colour = ERS_group
    ),
    size = 1.2
  ) +
  scale_colour_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_fill_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom", limits = c(NA, 30) ) +
  labs(
    title = "SAPS P over time",
    y     = "SAPSP"
  ) +
  theme_bw()
p <- ggplot() +
  geom_ribbon(
    data = pred_df,
    aes(x = Time_onset, ymin = lower, ymax = upper, fill = ERS_group),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(x = Time_onset, y = fit, colour = ERS_group),
    size = 1.2
  ) +
  scale_colour_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_fill_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(title = "SAPS P over time", y = "SAPSP") +
  theme_bw()
p
ggplot() +
  geom_ribbon(
    data = pred_df,
    aes(x = Time_onset, ymin = lower, ymax = upper, fill = ERS_group),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(x = Time_onset, y = fit, colour = ERS_group),
    size = 1.2
  ) +
  ## SCATTER PLOT OF RAW DATA
  geom_point(
    data = merged_long_SAPSP_ERS,
    aes(x = Time_onset, y = SAPSP),
    alpha = 0.5,
    size  = 1.5,
    position = position_jitter(width = 0.1, height = 0)  # optional: reduce overplotting
  ) +
  scale_colour_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_fill_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(title = "SAPS P over time", y = "SAPSP") +
  theme_bw()

library(ggplot2)


Time_seq <- seq(
  min(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  max(merged_long_SAPSP_ERS$Time_onset, na.rm = TRUE),
  length.out = 200
)
pred_df <- expand.grid(
  Time_onset = Time_seq,
  Total_ERS   = c(low_ERS_SAPSP, high_ERS_SAPSP)
) %>%
  mutate(
    ERS_group = ifelse(
      Total_ERS == low_ERS_SAPSP, "Low ERS", "High ERS"
    )
  )

Vb <- vcov(model_SAPSP_ERS_interaction_onset)

X  <- model.matrix(
  ~ Time_onset * Total_ERS,
  data = pred_df
)

se_pred <- sqrt( rowSums((X %*% Vb) * X) )
fit_pred <- as.numeric(X %*% fixef(model_SAPSP_ERS_interaction_onset))

pred_df <- pred_df %>%
  mutate(
    fit   = fit_pred,
    se    = se_pred,
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

ggplot() +

  geom_ribbon(
    data        = pred_df,
    aes(
      x    = Time_onset,
      ymin = lower,
      ymax = upper,
      fill = ERS_group
    ),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  
  geom_line(
    data = pred_df,
    aes(
      x      = Time_onset,
      y      = fit,
      colour = ERS_group
    ),
    size = 1.2
  ) +
  
  scale_colour_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_fill_manual(
    name   = "Total ERS",
    values = c("High ERS" = "brown",   "Low ERS" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom", limits = c(NA, 30) ) +
  labs(
    title = "SAPS P over time",
    y     = "SAPSP"
  ) +
  theme_bw()




p <- ggplot() +
  geom_ribbon(
    data = pred_df,
    aes(x = Time_onset, ymin = lower, ymax = upper, fill = ERS_group),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(x = Time_onset, y = fit, colour = ERS_group),
    size = 1.2
  ) +
  scale_colour_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_fill_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(title = "SAPS P over time", y = "SAPSP") +
  theme_bw()


cur <- try(grDevices::dev.size("in"), silent = TRUE)
if (inherits(cur, "try-error") || any(is.na(cur))) {
  width <- 6 * 0.75
  height <- 4 * 0.75
} else {
  width <- cur[1] * 0.75
  height <- cur[2] * 0.75
}

ggsave(
  filename = "C:/Users/jliu12/Downloads/sapsp_over_time.jpg",
  plot = p,
  device = "jpeg",
  width = width,
  height = height,
  units = "in",
  dpi = 300,
  quality = 95
)



ggplot() +
  geom_ribbon(
    data = pred_df,
    aes(x = Time_onset, ymin = lower, ymax = upper, fill = ERS_group),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  geom_line(
    data = pred_df,
    aes(x = Time_onset, y = fit, colour = ERS_group),
    size = 1.2
  ) +
  ## SCATTER PLOT OF RAW DATA
  geom_point(
    data = merged_long_SAPSP_ERS,  
    aes(x = Time_onset, y = SAPSP),
    alpha = 0.5,
    size  = 1.5,
    position = position_jitter(width = 0.1, height = 0)  # optional: reduce overplotting
  ) +
  scale_colour_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_fill_manual(
    name = "Total ERS",
    values = c("High ERS" = "#7BCCC4", "Low ERS" = "#2C7FB8")
  ) +
  scale_x_continuous(name = "Time relative to first symptom") +
  labs(title = "SAPS P over time", y = "SAPSP") +
  theme_bw()


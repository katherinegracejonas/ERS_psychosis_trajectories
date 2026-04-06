library(haven)
library(readxl)
library(ggplot2)
Total_ERS <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/SANS_SAPS_long_ERS.sav")

library(dplyr)

SANS_SAPS_long <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/SANS_SAPS_long_ERS.sav") %>%
  filter(population==1, ineligible==0) %>%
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




library(tidyr)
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

library(stringr)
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




library(tidyr)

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

ERS_final <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/ERS_final.sav") %>%
  select(ID, Paternal_Age, Cannabis_Use, Childhood_Adversity,Ethnic_Minority, Urbanicity)
SANS_SAPS_long <- merge(SANS_SAPS_long, ERS_final, all.x = TRUE )

Paternal_Age <- SANS_SAPS_long %>%
  select(ID, Paternal_Age)



Cannabis_Use <- SANS_SAPS_long %>%
  select(ID, Cannabis_Use)


Childhood_Adversity <- SANS_SAPS_long %>%
  select(ID, Childhood_Adversity)



Ethnic_Minority <- SANS_SAPS_long %>%
  select(ID, Ethnic_Minority)

Ethnic_Minority$Ethnic_Minority_dich <- 0
Ethnic_Minority$Ethnic_Minority_dich[Ethnic_Minority$Ethnic_Minority > 0] <- 1



Urbanicity <- SANS_SAPS_long %>%
  select(ID, Urbanicity)

Urbanicity_raw <- read_excel("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/Urbanicity ERS_COB.xlsx") %>%
  transmute(ID,
            urban_raw = as.numeric(Density_Minipums))

library(lubridate)
stable <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/stable.sav") %>% 
  transmute(ID = ID,
            YOB = year(`date_birth`))

paternal_raw <- read_sav("W:/Psych/EPI-SCMHP-Data/Raw_Data/BL to 48m data/alljun09.sav") %>%
  left_join(stable) %>% 
  mutate(D1003 = na_if(D1003, 9997)) %>% 
  transmute( ID = ID,
             Paternal_Age_raw = YOB - D1003)

merged_long <- merged_long %>%
  left_join(Paternal_Age) %>%
  left_join(Cannabis_Use) %>%
  left_join(Childhood_Adversity) %>%
  left_join(Ethnic_Minority) %>%
  left_join(Urbanicity) %>%
  left_join(Urbanicity_raw) %>%
  left_join(paternal_raw)



library(nlme)

####### SAPSD and Ethnic_Minority

merged_long_FIQ <- merged_long %>%
  group_by(ID) %>%  
  filter(sum(!is.na(FIQ)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit)) %>%
  mutate(
    Urban_raw_s = as.numeric(scale(urban_raw)),
    Paternal_raw_s = as.numeric(scale(Paternal_Age_raw)),
    Paternal_Age_s = as.numeric(scale(Paternal_Age)),
    Cannabis_Use_s = as.numeric(scale(Cannabis_Use)),
    Childhood_Adversity_s = as.numeric(scale(Childhood_Adversity)),
    Ethnic_Minority_s = as.numeric(scale(Ethnic_Minority)),
    Urbanicity_s = as.numeric(scale(Urbanicity)),
    FIQ_s = as.numeric(scale(FIQ)),
    Urban_dich = case_when(urban_raw < 3987.928 ~ 0,
                           urban_raw > 3987.928 ~ 1,
                           TRUE ~ NA_real_)
  )


model_FIQ_Urban_dich_interaction_onset <- lme(
  FIQ       ~ Time_onset * Urban_dich,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_FIQ,
  method      = "ML",
  na.action   = na.omit
)


Time_seq <- seq(
  min(merged_long_FIQ$Time_onset, na.rm = TRUE),
  max(merged_long_FIQ$Time_onset, na.rm = TRUE)
)



pred_df <- expand.grid(
  Time_onset = Time_seq,
  Total_Urbanicity  = c(0,1)
) %>%
  mutate(
    Urbanicity_group = ifelse(
      Total_Urbanicity == 0 , "Low Urbanicity", "High Urbanicity"
    )
  )

Vb <- vcov(model_FIQ_Urban_dich_interaction_onset)

X  <- model.matrix(
  ~ Time_onset * Total_Urbanicity,
  data = pred_df
)

se_pred <- sqrt( rowSums((X %*% Vb) * X) )
fit_pred <- as.numeric(X %*% fixef(model_FIQ_Urban_dich_interaction_onset))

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
      fill = Urbanicity_group
    ),
    alpha = 0.2,
    inherit.aes = FALSE
  ) +
  
  geom_line(
    data = pred_df,
    aes(
      x      = Time_onset,
      y      = fit,
      colour = Urbanicity_group
    ),
    size = 1.2
  ) +
  
  scale_colour_manual(
    name   = "Urbanicity raw score",
    values = c("High Urbanicity" = "brown",   "Low Urbanicity" = "darkgreen")
  ) +
  scale_fill_manual(
    name   = "Urbanicity raw score",
    values = c("High Urbanicity" = "brown",   "Low Urbanicity" = "darkgreen")
  ) +
  scale_x_continuous(name = "Time relative to first symptom", limits = c(NA, 30) ) +
  labs(
    title = "FIQ over time",
    y     = "FIQ"
  ) +
  theme_bw()



# Demograpics
merged_long_GAF <- merged_long %>%
  group_by(ID) %>%  
  filter(sum(!is.na(GAF)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit)) %>%
  mutate(
    Urban_raw_s = as.numeric(scale(urban_raw)),
    Paternal_raw_s = as.numeric(scale(Paternal_Age_raw)),
    Paternal_Age_s = as.numeric(scale(Paternal_Age)),
    Cannabis_Use_s = as.numeric(scale(Cannabis_Use)),
    Childhood_Adversity_s = as.numeric(scale(Childhood_Adversity)),
    Ethnic_Minority_s = as.numeric(scale(Ethnic_Minority)),
    Urbanicity_s = as.numeric(scale(Urbanicity)),
    GAF_s = as.numeric(scale(GAF))
  )


model_GAF_Ethnic_Minority_dich_interaction_onset <- lme(
  GAF       ~ Time_onset * Ethnic_Minority_dich,           
  random      = ~ Time_onset | ID,                 
  data        = merged_long_GAF,
  method      = "ML",
  na.action   = na.omit
)

fitted_data <- getData(model_GAF_Ethnic_Minority_dich_interaction_onset)
ids_used <- unique(fitted_data$ID)

dx <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/dx longitudinal.sav") %>% 
  transmute(ID = id,
            dxlv20_5,
            dx01_5)

stable <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/stable.sav") %>% 
  filter(ID %in% ids_used) %>% 
  left_join(dx) %>% 
  left_join(ERS_final) %>% 
  mutate(Ethnic_Minority_dich = case_when(Ethnic_Minority > 0 ~ 1,
                                          Ethnic_Minority <= 0 ~ 0,
                                          TRUE ~ NA_integer_
                                          ))


#sex
table(stable$d_sex)
round(100*table(stable$d_sex)/sum(table(stable$d_sex)),2)

#age
mean(stable$Age_BL_actual)
sd(stable$Age_BL_actual)

#race 
table(stable$d_race_complete)
round(100*table(stable$d_race_complete)/sum(table(stable$d_race_complete)),2)


#race 
table(stable$dxlv20_5)
round(100*table(stable$dxlv20_5)/sum(table(stable$dxlv20_5)),2)

#dx01_5
table(stable$dx01_5)
round(100*table(stable$dx01_5)/sum(table(stable$dx01_5)),2)

#ses
stable$ses_reverse <- 8-stable$d_ses_complete

mean(stable$ses_reverse)
sd(stable$ses_reverse)


# DUP_nora
wilcox.test(stable$DUP_Nora[stable$Ethnic_Minority_dich ==1], stable$DUP_Nora[stable$Ethnic_Minority_dich ==0])





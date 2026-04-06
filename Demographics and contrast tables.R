# Getting data and transform from long to wide ----
library(haven)
library(dplyr)
library(nlme)
library(tidyr)
library(stringr)
library(readxl)
library(ggplot2)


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

### Regress GAF on Time_onset and ERS, IDs in this model are in-study
merged_long_GAF_ERS <- merged_long_ERS %>%
  group_by(ID) %>%  
  filter(sum(!is.na(GAF)) >= 2) %>%  
  ungroup() %>%
  filter(!is.na(Time_onset) & !is.na(Time_admit))


model_GAF_ERS_interaction_onset <- lme(
  GAF       ~ Time_onset * Total_ERS,           
  random      = ~ Time_onset | ID,
  data        = merged_long_GAF_ERS,
  method      = "ML",
  na.action   = na.omit
)


# Demographics ----
# in-study and out of study
fitted_data <- getData(model_GAF_ERS_interaction_onset)
ids_used <- unique(fitted_data$ID)


# Prepare ERS data
stable <- read_sav("W:/Psych/EPI-SCMHP-Data/Merged Data/stable.sav")
Combined_ERS <- read_excel("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/Combined_ERS.xlsx", sheet = "Raw_ERS")
Raw_ERS <- read_excel("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/Combined_ERS.xlsx", sheet = "Raw_ERS")
Raw_ERS <- Raw_ERS[,1:9]
Raw_ERS[Raw_ERS=="Nil"] <- NA
Raw_ERS$include <- 1
Raw_ERS$include[rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Cannabis_Use", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))<3] <- 0
Raw_ERS$include_nocann <- 1
Raw_ERS$include_nocann[rowSums(!is.na(Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")]))<3] <- 0
Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")] <- apply(Raw_ERS[,c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")], 2, as.numeric)
Raw_ERS$ERS_nocann <- NA
Raw_ERS$ERS_nocann[Raw_ERS$include_nocann==1] <- rowSums(Raw_ERS[Raw_ERS$include_nocann==1, c("Paternal_Age", "Childhood_Adversity", "Ethnic_Minority", "Urbanicity")], na.rm=TRUE)

ERS_dat <- merge(Combined_ERS, Raw_ERS[,c("ID", "include", "include_nocann", "ERS_nocann")], by="ID", all.x=TRUE)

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

# Missingness Analysis
ERS_dat <- ERS_dat %>%
  mutate(
    num_missing = rowSums(is.na(across(c(
      SAPSP_BL_fascoring, SAPSD_BL_fascoring, SANSE_BL_fascoring, 
      SANSA_BL_fascoring, GAF_Child, FIQ_BL, d_sex, d_race_complete,
      dxlv20_5, dx01_5, SO1011, d_ses_complete, Age_BL_actual.x, CO5125
    )))),
    ses_reverse = 8 - d_ses_complete
  )

var.test(num_missing ~ d_sex, data = ERS_dat)
t.test(num_missing ~ d_sex, data = ERS_dat, var.equal = TRUE)
aov(num_missing ~ d_race_complete, data = ERS_dat) |> summary()
aov(num_missing ~ dxlv20_5, data = ERS_dat) |> summary()
aov(num_missing ~ dx01_5, data = ERS_dat) |> summary()
aov(num_missing ~ SO1011, data = ERS_dat) |> summary()
cor.test(ERS_dat$num_missing, ERS_dat$ses_reverse)
cor.test(ERS_dat$num_missing, ERS_dat$Age_BL_actual.x)
cor.test(ERS_dat$num_missing, ERS_dat$SAPSP_BL_fascoring)
cor.test(ERS_dat$num_missing, ERS_dat$SAPSD_BL_fascoring) 
cor.test(ERS_dat$num_missing, ERS_dat$SANSE_BL_fascoring)
cor.test(ERS_dat$num_missing, ERS_dat$SANSA_BL_fascoring) 
cor.test(ERS_dat$num_missing, ERS_dat$GAF_Child) 
cor.test(ERS_dat$num_missing, ERS_dat$FIQ_BL)
cor.test(ERS_dat$num_missing, ERS_dat$CO5125)

# ERS without minority status vs old ERS
ERS_final <- read_sav("W:/Psych/EPI-SCMHP-Data/Analyses/ERS/ERS_final.sav") %>% 
  mutate(
    ERS_no_minority = rowSums(
      across(c(Paternal_Age, Cannabis_Use, Childhood_Adversity, Urbanicity)),
      na.rm = TRUE
    )
  )

cor.test(ERS_final$Total_ERS, ERS_final$ERS_no_minority)


# Contrast tables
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





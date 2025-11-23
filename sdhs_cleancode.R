if(!is.null(dev.list())) dev.off
rm(list = ls())
cat("\014")

library(haven)
library(tidyverse)
library(survey)
library(writexl)
library(naniar)
library(labelled)
library(sjlabelled)
library(expss)
library(DHS.rates)
library(stringr)
library(here)   

#SENEGAL
#importing dataset of women with completed interviews
sdhs_ir <- read_dta("Data/SN_2023_CONTINUOUSDHS_11052024_420_222077/SNIR8RDT/SNIR8RFL.DTA")
sdhs_ir <- sdhs_ir %>% 
  select(caseid, v000, v001, v002, v003, v004, v012, v024, v040, v106, v107, 
         v130, v131, v136, v151, v201, 5633:5648, mth22, mth23, mth24, v034) %>%
  mutate(hhid = paste0(v001, "-", v002),
         husband_identifier = paste0(v001, "-", v002, "-", v034),
         mother_uniqid = paste0(v001, "-", v002, "-", v003)
  ) %>%
  group_by(hhid) %>%
  rename(
    fage = v012,
    fprovince = v024, 
    clusteraltitude_m = v040, #cluster altitude in meters 
    fh_educationlevel = v106, #highest education level
    fh_educationyear = v107, #highest education year
    freligion = v130,
    fethnicity = v131, 
    fhh_members = v136, #number of household members 
    fgender_hh = v151, #gender of household head 
    totalchildrenborn = v201,
    fnervous = mth1, #feeling nervous, anxious, on edge
    fnotstopworry = mth2, #not able to stop worrying
    fworry = mth3, #worrying about things 
    ftroublerelax = mth4, #trouble relaxing
    frestless = mth5, #restless and hard to sit still 
    fannoyed = mth6, #become easily annoyed/irritable
    fafraid = mth7, #feeling afraid as something awful might happen
    flittleinterest = mth8, #little interest/pleasure in doing things
    fdepressed = mth9, #feeling down, depressed or hopeless
    ftroublesleep = mth10, #trouble falling asleep or sleeping too much
    ftired = mth11, #feeling tired or having little energy
    fappetite = mth12, #poor appetite or overeating
    ffailure = mth13, #feeling bad about yourself, as a failure 
    ftroubleconc = mth14, #trouble concentrating
    fmovingaround = mth15, #moving/speaking slowly or too fast 
    fselfharm = mth16, #thoughts of better off dead or hurting yourself 
    fphq = mth22, 
    freferral_phq = mth23, #referral based on phq score
    fgad = mth24
  )


#importing birth record (BR) dataset for mortality rate calculation
sdhs_br <- read_dta("Data/SN_2023_CONTINUOUSDHS_11052024_420_222077/SNBR8RDT/SNBR8RFL.DTA")
sdhs_br <- sdhs_br %>% 
  select(caseid, bidx, v000, v001, v002, v003, b3, b6, b7, b4, bord, b0, b11, v011, 
         v025, m18, v008, v005, v021, v023, v106, v190, v201, v022, v024, h22, h31, h11) %>%
  mutate(child_sex = b4) %>%
  mutate(child_sex = set_label(child_sex, label = "Sex of child"))  %>%
  mutate(months_age = b3 - v011) %>%
  mutate(mo_age_at_birth =
           case_when(
             months_age < 20*12   ~ 1,
             months_age >= 20*12 & months_age < 30*12 ~ 2,
             months_age >= 30*12 & months_age < 40*12 ~ 3,
             months_age >= 40*12 & months_age < 50*12 ~ 4)) %>%
  mutate(mo_age_at_birth = factor(mo_age_at_birth, levels = c(1,2,3,4), labels = c("Mother's age at birth < 20", "Mother's age at birth 20-29", "Mother's age at birth 30-39","Mother's age at birth 40-49"))) %>%
  mutate(mo_age_at_birth = set_label(mo_age_at_birth, label = "Mother's age at birth")) %>%
  mutate(birth_order =
           case_when(
             bord == 1  ~ 1,
             bord >= 2 & bord <= 3 ~ 2,
             bord >= 4 & bord <= 6 ~ 3,
             bord >= 7  ~ 4,
             bord == NA ~ 99)) %>%
  replace_with_na(replace = list(birth_order = c(99))) %>%
  mutate(birth_order = factor(birth_order, levels = c(1,2,3,4), labels = c("Birth order:1", "Birth order:2-3", "Birth order:4-6","Birth order:7+"))) %>%
  mutate(birth_order = set_label(birth_order, label = "Birth order"))  %>%
  mutate(prev_bint =
           case_when(
             b11 <= 23 ~ 1,
             b11 >= 24 & b11 <= 35 ~ 2,
             b11 >= 36 & b11 <= 47 ~ 3,
             b11 >= 48 ~ 4)) %>%
  mutate(prev_bint = set_label(prev_bint, label = "Preceding birth interval"))  %>%
  mutate(birth_size =
           case_when(
             m18 >= 4 & m18 <= 5 ~ 1,
             m18 <= 3 ~ 2,
             m18 > 5 ~ 99)) %>%
  mutate(birth_size = set_label(birth_size, label = "Birth size")) 

sdhs_br[["prev_bint"]] <- ifelse(is.na(sdhs_br[["prev_bint"]]), 999, sdhs_br[["prev_bint"]])
sdhs_br[["birth_size"]] <- ifelse(is.na(sdhs_br[["birth_size"]]), 999, sdhs_br[["birth_size"]])

sdhs_br <- sdhs_br %>%
  mutate(prev_bint = factor(prev_bint, levels = c(1,2,3,4,999), labels = c("Previous birth interval <2 years", "Previous birth interval 2 years", "Previous birth interval 3 years","Previous birth interval 4+ years", "missing"))) %>%
  mutate(birth_size = factor(birth_size, levels = c(1,2,99,999), labels = c("Birth size: Small/very small","Birth size: Average or larger", "Birth size: Don't know/missing", "missing")))

#MORTALITY RATES
sdhs_br_CMORT <- (sdhs_br[, c("v021", "v022","v024", "v025", "v005", "v008","v011", 
                              "b3", "b7", "v106", "v190", "child_sex", "mo_age_at_birth", "birth_order", "prev_bint","birth_size")])

# NNMR, PNNMR, IMR, CMR & U5MR
# TABLES 8.1, 8.2 and 8.3

# Different datasets for period ends: 5-9 and 10-14
sdhs_br_CMORT1 <- sdhs_br_CMORT
sdhs_br_CMORT2 <- sdhs_br_CMORT
sdhs_br_CMORT1$v008 <- sdhs_br_CMORT$v008 - 12 * (5)
sdhs_br_CMORT2$v008 <- sdhs_br_CMORT$v008 - 12 * (10)

resn1 <- as.data.frame(chmort(sdhs_br_CMORT))
resn1$period <- "0-4"

resn2 <- as.data.frame(chmort(sdhs_br_CMORT1))
resn2$period <- "5-9"
resn3 <- as.data.frame(chmort(sdhs_br_CMORT2))
resn3$period <- "10-14"

resc <- as.data.frame(rbind(chmort(sdhs_br_CMORT, Class="v024", Period = 120),
                            chmort(sdhs_br_CMORT, Class="v025", Period = 120),
                            chmort(sdhs_br_CMORT, Class="v106", Period = 120),
                            chmort(sdhs_br_CMORT, Class="v190", Period = 120),
                            chmort(sdhs_br_CMORT, Class="child_sex", Period = 120),
                            chmort(sdhs_br_CMORT, Class="mo_age_at_birth", Period = 120),
                            chmort(sdhs_br_CMORT, Class="birth_order", Period = 120),
                            chmort(sdhs_br_CMORT, Class="prev_bint", Period = 120),
                            chmort(sdhs_br_CMORT, Class="birth_size", Period = 120)))

write_xlsx(resn1, path = "SNMRates(0-4).xlsx")
write_xlsx(resn1, path = "SNMRates(5-9).xlsx")
write_xlsx(resn1, path = "SNMRates(10-14).xlsx")

sdhs_br <- sdhs_br %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx))

#importing household dataset
sdhs_hr <- read_dta("Data/SN_2023_CONTINUOUSDHS_11052024_420_222077/SNHR8RDT/SNHR8RFL.DTA")
sdhs_hr <- sdhs_hr %>% 
  select(1:4, hv009, hv024, hv025, hv040, hv201, hv201b, hv204, 60:71, 
         hv219, hv220, hv221, hv222, hv223, hv226, hv227, hv230a, hv230b, hv232, 
         hv262) %>%
  mutate(hhid = paste0(hv001, "-", hv002)) %>%
  rename(
    hh_members = hv009,
    province = hv024, 
    residence_type = hv025,
    cluster_altitude = hv040,
    drinking_water = hv201, 
    drinkingwater_notsufficient = hv201b, 
    time_watersource = hv204, 
    toilet_type = hv205,
    electricity = hv206,
    radio = hv207,
    television = hv208, 
    bicycle = hv210,
    refrigerator = hv209, 
    two_wheeler = hv211, 
    four_wheeler = hv212, 
    floor_material = hv213, 
    wall_material = hv214,
    roof_material = hv215, 
    hh_sleepingroom = hv216, 
    hh_gender = hv219, 
    hh_age = hv220, 
    landline = hv221, 
    cook_stove = hv222, 
    cooking_fuel = hv223, 
    bed_net = hv227, 
    handwash_place = hv230a, 
    handwash_water = hv230b, 
    handwash_soap = hv232,
    light_type = hv262
  )


#importing dataset of children <5 of interviewed women
sdhs_kr <- read_dta("Data/SN_2023_CONTINUOUSDHS_11052024_420_222077/SNKR8RDT/SNKR8RFL.DTA")
sdhs_kr <- sdhs_kr %>%
  select(caseid, bidx,  v001, v002, v003, v005, hw70, hw72, hw71, hw56, hw1) %>%
  mutate(wt = v005/1e6)

#severely stunted
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_sev_stunt =
           case_when(
             hw70< -300  ~ 1 ,
             hw70>= -300 & hw70<9996 ~ 0 ,
             hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_stunt = c(99))) %>%
  set_value_labels(nt_ch_sev_stunt = c("Yes" = 1, "No"=0  )) %>%
  set_variable_labels(nt_ch_sev_stunt = "Severely stunted child under 5 years")

# //Stunted
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_stunt =
           case_when(
             hw70< -200  ~ 1 ,
             hw70>= -200 & hw70<9996 ~ 0 ,
             hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_stunt = c(99))) %>%
  set_value_labels(nt_ch_stunt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_stunt = "Stunted child under 5 years")

# //Mean haz
sdhs_kr <- sdhs_kr %>%
  mutate(haz = case_when(hw70<996 ~ hw70/100)) 
sdhs_kr$nt_ch_mean_haz <- matrixStats::weightedMean(sdhs_kr$haz, sdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# //Severely wasted 
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_sev_wast =
           case_when(
             hw72< -300  ~ 1 ,
             hw72>= -300 & hw72<9996 ~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_wast = c(99))) %>%
  set_value_labels(nt_ch_sev_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_wast = "Severely wasted child under 5 years")

# //Wasted
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_wast =
           case_when(
             hw72< -200  ~ 1 ,
             hw72>= -200 & hw72<9996~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_wast = c(99))) %>%
  set_value_labels(nt_ch_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_wast = "Wasted child under 5 years")

# //Overweight for height
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_ovwt_ht =
           case_when(
             hw72> 200 & hw72<9996 ~ 1 ,
             hw72<= 200 & hw72<9996 ~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_ht = c(99))) %>%
  set_value_labels(nt_ch_ovwt_ht = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_ht = "Overweight for height child under 5 years")

# //Mean whz
sdhs_kr <- sdhs_kr %>%
  mutate(whz = case_when(hw72<996 ~ hw72/100)) 
sdhs_kr$nt_ch_mean_whz <- matrixStats::weightedMean(sdhs_kr$whz, sdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# //Severely underweight
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_sev_underwt =
           case_when(
             hw71< -300  ~ 1 ,
             hw71>= -300 & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_underwt = c(99))) %>%
  set_value_labels(nt_ch_sev_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_underwt = "Severely underweight child under 5 years")

# //Underweight
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_underwt =
           case_when(
             hw71< -200  ~ 1 ,
             hw71>= -200  & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_underwt = c(99))) %>%
  set_value_labels(nt_ch_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_underwt = "Underweight child under 5 years")

# //Overweight for age
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_ovwt_age =
           case_when(
             hw71> 200 & hw71<9996 ~ 1 ,
             hw71<= 200  & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_age = c(99))) %>%
  set_value_labels(nt_ch_ovwt_age = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_age = "Overweight for age child under 5 years")

# //Mean waz
sdhs_kr <- sdhs_kr %>%
  mutate(waz = case_when(hw71<996 ~ hw71/100)) 
sdhs_kr$nt_ch_mean_waz <- matrixStats::weightedMean(sdhs_kr$waz, sdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# *** Anemia indicators ***

# //Any anemia
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_any_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<110 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_any_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_any_anem = "Any anemia - child 6-59 months")

# //Mild anemia
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_mild_anem =
           case_when(
             hw1>5 & hw1<60 & hw56>99 & hw56<110 ~ 1 ,
             hw1>5 & hw1<60 & hw56<=99 | hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_mild_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mild_anem = "Mild anemia - child 6-59 months")

# //Moderate anemia
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_mod_anem =
           case_when(
             hw1>5 & hw1<60 & hw56>69 & hw56<100 ~ 1 ,
             hw1>5 & hw1<60 & hw56<=69 | hw56>=100 ~ 0)) %>%
  set_value_labels(nt_ch_mod_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mod_anem = "Moderate anemia - child 6-59 months")

# //Severe anemia
sdhs_kr <- sdhs_kr %>%
  mutate(nt_ch_sev_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<70 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=70 ~ 0)) %>%
  set_value_labels(nt_ch_sev_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_anem = "Severe anemia - child 6-59 months")

#creating childID 
sdhs_kr <- sdhs_kr %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx),
         mother_uniqid = paste0(v001, "-", v002, "-", v003))


sdhs_children <- merge.data.frame(sdhs_br, sdhs_kr,
                                  by.x = "children_identifier",
                                  by.y = "children_identifier", 
                                  all = FALSE)

sdhs_children <- sdhs_children %>% 
  select(-caseid.y, -bidx.y, -v001.y, -v002.y, -v003.y, -v005.y, -b6, -v025, 
         -v008, -v005.x, -v021, -v023, -v106, -v190, -v201, -v022, -v024, -b4) %>%
  rename(
    dob_cmc = v011, 
    age_at_death = b7, #months, imputed
    size_birth = m18, 
    fever = h22, 
    cough = h31, 
    diarrhea = h11, 
    countrycode = v000, 
    cluster_number = v001.x, 
    hh_number = v002.x, 
    line_number = v003.x
  ) 

senegal_final <- merge.data.frame(sdhs_ir, sdhs_children,
                                     by.x = "mother_uniqid",
                                     by.y = "mother_uniqid",
                                     all = FALSE)
senegal_final <- merge.data.frame(senegal_final, sdhs_hr,
                                     by.x = "hhid", 
                                     by.y = "hhid", 
                                     all = FALSE)

senegal_final <- senegal_final %>%
  select(-hv000, -hv001, -hv002, -caseid.x, -bidx.x, -v000, -v001, -v002, -v003, 
         -v004, -v034, -husband_identifier)

write_dta(senegal_final, "senegal_final.dta")





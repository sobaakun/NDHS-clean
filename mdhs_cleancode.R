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

#NEPAL
#importing dataset of women with completed interviews
mdhs_ir <- read_dta("Data/MZ_2022-23_DHS_11052024_418_222077/MZIR81DT/MZIR81FL.DTA")
mdhs_ir <- mdhs_ir %>% 
  select(caseid, v000, v001, v002, v003, v004, v012, v024, v040, v106, v107, 
         v130, v131, v136, v151, v201, 5803:5818, mth22, mth23, mth24, v034) %>%
  mutate(hhid = paste0(v001, "-", v002),
         husband_identifier = paste0(v001, "-", v002, "-", v034),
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
#importing dataset of men with completed interviews
mdhs_mr <- read_dta("Data/MZ_2022-23_DHS_11052024_418_222077/MZMR81DT/MZMR81FL.DTA")
mdhs_mr <- mdhs_mr %>%
  select(mcaseid, mv000, mv001, mv002, mv003, mv004, mv012, mv024, mv106, 
         mv107, mv130, mv131, mv136, mv151, mv201, 547:562, mmth19, mmth20,
         mmth22, mmth23, mmth24) %>%
  mutate(hhid = paste0(mv001, "-", mv002),
         uniq_id = paste0(mv001, "-", mv002, "-", mv003)) %>%
  group_by(hhid) %>% 
  rename(
    mage = mv012, 
    mh_educationlevel = mv107, 
    mreligion = mv130,
    methnicity = mv131, 
    mhh_members = mv136,
    mgender_hh = mv151,
    mtotalchildrenborn = mv201, 
    mnervous = mmth1, #feeling nervous, anxious, on edge
    mnotstopworry = mmth2, #not able to stop worrying
    mworry = mmth3, #worrying about things 
    mtroublerelax = mmth4, #trouble relaxing
    mrestless = mmth5, #restless and hard to sit still 
    mannoyed = mmth6, #become easily annoyed/irritable
    mafraid = mmth7, #feeling afraid as something awful might happen
    mlittleinterest = mmth8, #little interest/pleasure in doing things
    mdepressed = mmth9, #feeling down, depressed or hopeless
    mtroublesleep = mmth10, #trouble falling asleep or sleeping too much
    mtired = mmth11, #feeling tired or having little energy
    mappetite = mmth12, #poor appetite or overeating
    mfailure = mmth13, #feeling bad about yourself, as a failure 
    mtroubleconc = mmth14, #trouble concentrating
    mmovingaround = mmth15, #moving/speaking slowly or too fast 
    mselfharm = mmth16, #thoughts of better off dead or hurting yourself 
    mphq = mmth22, 
    mreferral_phq = mmth23, #referral based on phq score
    mgad = mmth24
  )

#importing birth record (BR) dataset for mortality rate calculationmdhs_br <- read_dta("Data/MZ_2022-23_DHS_11052024_418_222077/MZBR81DT/MZBR81FL.DTA")
mdhs_br <- mdhs_br %>% 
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

mdhs_br[["prev_bint"]] <- ifelse(is.na(mdhs_br[["prev_bint"]]), 999, mdhs_br[["prev_bint"]])
mdhs_br[["birth_size"]] <- ifelse(is.na(mdhs_br[["birth_size"]]), 999, mdhs_br[["birth_size"]])

mdhs_br <- mdhs_br %>%
  mutate(prev_bint = factor(prev_bint, levels = c(1,2,3,4,999), labels = c("Previous birth interval <2 years", "Previous birth interval 2 years", "Previous birth interval 3 years","Previous birth interval 4+ years", "missing"))) %>%
  mutate(birth_size = factor(birth_size, levels = c(1,2,99,999), labels = c("Birth size: Small/very small","Birth size: Average or larger", "Birth size: Don't know/missing", "missing")))

#MORTALITY RATES
mdhs_br_CMORT <- (mdhs_br[, c("v021", "v022","v024", "v025", "v005", "v008","v011", 
                              "b3", "b7", "v106", "v190", "child_sex", "mo_age_at_birth", "birth_order", "prev_bint","birth_size")])

# NNMR, PNNMR, IMR, CMR & U5MR
# TABLES 8.1, 8.2 and 8.3

# Different datasets for period ends: 5-9 and 10-14
mdhs_br_CMORT1 <- mdhs_br_CMORT
mdhs_br_CMORT2 <- mdhs_br_CMORT
mdhs_br_CMORT1$v008 <- mdhs_br_CMORT$v008 - 12 * (5)
mdhs_br_CMORT2$v008 <- mdhs_br_CMORT$v008 - 12 * (10)

resn1 <- as.data.frame(chmort(mdhs_br_CMORT))
resn1$period <- "0-4"

resn2 <- as.data.frame(chmort(mdhs_br_CMORT1))
resn2$period <- "5-9"
resn3 <- as.data.frame(chmort(mdhs_br_CMORT2))
resn3$period <- "10-14"

resc <- as.data.frame(rbind(chmort(mdhs_br_CMORT, Class="v024", Period = 120),
                            chmort(mdhs_br_CMORT, Class="v025", Period = 120),
                            chmort(mdhs_br_CMORT, Class="v106", Period = 120),
                            chmort(mdhs_br_CMORT, Class="v190", Period = 120),
                            chmort(mdhs_br_CMORT, Class="child_sex", Period = 120),
                            chmort(mdhs_br_CMORT, Class="mo_age_at_birth", Period = 120),
                            chmort(mdhs_br_CMORT, Class="birth_order", Period = 120),
                            chmort(mdhs_br_CMORT, Class="prev_bint", Period = 120),
                            chmort(mdhs_br_CMORT, Class="birth_size", Period = 120)))

write_xlsx(resn1, path = "MZMRates(0-4).xlsx")
write_xlsx(resn1, path = "MZMRates(5-9).xlsx")
write_xlsx(resn1, path = "MZMRates(10-14).xlsx")

mdhs_br <- mdhs_br %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx))

#importing household dataset
mdhs_hr <- read_dta("Data/MZ_2022-23_DHS_11052024_418_222077/MZHR81DT/MZHR81FL.DTA")
mdhs_hr <- mdhs_hr %>% 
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
mdhs_kr <- read_dta("Data/MZ_2022-23_DHS_11052024_418_222077/MZKR81DT/MZKR81FL.DTA")
mdhs_kr <- mdhs_kr %>%
  select(caseid, bidx,  v001, v002, v003, v005, hw70, hw72, hw71, hw56, hw1) %>%
  mutate(wt = v005/1e6)

#severely stunted
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_sev_stunt =
           case_when(
             hw70< -300  ~ 1 ,
             hw70>= -300 & hw70<9996 ~ 0 ,
             hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_stunt = c(99))) %>%
  set_value_labels(nt_ch_sev_stunt = c("Yes" = 1, "No"=0  )) %>%
  set_variable_labels(nt_ch_sev_stunt = "Severely stunted child under 5 years")

# //Stunted
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_stunt =
           case_when(
             hw70< -200  ~ 1 ,
             hw70>= -200 & hw70<9996 ~ 0 ,
             hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_stunt = c(99))) %>%
  set_value_labels(nt_ch_stunt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_stunt = "Stunted child under 5 years")

# //Mean haz
mdhs_kr <- mdhs_kr %>%
  mutate(haz = case_when(hw70<996 ~ hw70/100)) 
mdhs_kr$nt_ch_mean_haz <- matrixStats::weightedMean(mdhs_kr$haz, mdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# //Severely wasted 
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_sev_wast =
           case_when(
             hw72< -300  ~ 1 ,
             hw72>= -300 & hw72<9996 ~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_wast = c(99))) %>%
  set_value_labels(nt_ch_sev_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_wast = "Severely wasted child under 5 years")

# //Wasted
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_wast =
           case_when(
             hw72< -200  ~ 1 ,
             hw72>= -200 & hw72<9996~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_wast = c(99))) %>%
  set_value_labels(nt_ch_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_wast = "Wasted child under 5 years")

# //Overweight for height
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_ovwt_ht =
           case_when(
             hw72> 200 & hw72<9996 ~ 1 ,
             hw72<= 200 & hw72<9996 ~ 0 ,
             hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_ht = c(99))) %>%
  set_value_labels(nt_ch_ovwt_ht = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_ht = "Overweight for height child under 5 years")

# //Mean whz
mdhs_kr <- mdhs_kr %>%
  mutate(whz = case_when(hw72<996 ~ hw72/100)) 
mdhs_kr$nt_ch_mean_whz <- matrixStats::weightedMean(mdhs_kr$whz, mdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# //Severely underweight
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_sev_underwt =
           case_when(
             hw71< -300  ~ 1 ,
             hw71>= -300 & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_underwt = c(99))) %>%
  set_value_labels(nt_ch_sev_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_underwt = "Severely underweight child under 5 years")

# //Underweight
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_underwt =
           case_when(
             hw71< -200  ~ 1 ,
             hw71>= -200  & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_underwt = c(99))) %>%
  set_value_labels(nt_ch_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_underwt = "Underweight child under 5 years")

# //Overweight for age
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_ovwt_age =
           case_when(
             hw71> 200 & hw71<9996 ~ 1 ,
             hw71<= 200  & hw71<9996 ~ 0 ,
             hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_age = c(99))) %>%
  set_value_labels(nt_ch_ovwt_age = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_age = "Overweight for age child under 5 years")

# //Mean waz
mdhs_kr <- mdhs_kr %>%
  mutate(waz = case_when(hw71<996 ~ hw71/100)) 
mdhs_kr$nt_ch_mean_waz <- matrixStats::weightedMean(mdhs_kr$waz, mdhs_kr$wt, idxs = NULL, na.rm = TRUE)

# *** Anemia indicators ***

# //Any anemia
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_any_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<110 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_any_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_any_anem = "Any anemia - child 6-59 months")

# //Mild anemia
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_mild_anem =
           case_when(
             hw1>5 & hw1<60 & hw56>99 & hw56<110 ~ 1 ,
             hw1>5 & hw1<60 & hw56<=99 | hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_mild_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mild_anem = "Mild anemia - child 6-59 months")

# //Moderate anemia
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_mod_anem =
           case_when(
             hw1>5 & hw1<60 & hw56>69 & hw56<100 ~ 1 ,
             hw1>5 & hw1<60 & hw56<=69 | hw56>=100 ~ 0)) %>%
  set_value_labels(nt_ch_mod_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mod_anem = "Moderate anemia - child 6-59 months")

# //Severe anemia
mdhs_kr <- mdhs_kr %>%
  mutate(nt_ch_sev_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<70 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=70 ~ 0)) %>%
  set_value_labels(nt_ch_sev_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_anem = "Severe anemia - child 6-59 months")

#creating childID 
mdhs_kr <- mdhs_kr %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx),
         mother_uniqid = paste0(v001, "-", v002, "-", v003))

#creating the final dataset for Nepal 
mdhs_couple <- merge.data.frame(mdhs_ir, mdhs_mr,
                                by.x = "husband_identifier",
                                by.y = "uniq_id", 
                                all = FALSE)
mdhs_couple <- mdhs_couple %>% 
  mutate(mother_uniq_id = paste0(v001, "-", v002, "-", v003)) %>%
  rename(father_uniq_id = husband_identifier)


mdhs_couple <- mdhs_couple %>% 
  select(-caseid, -mcaseid, -mv000, -mv001, -mv002, -mv003, -hhid.y, -mv000, -mv001,
         -mv002, -mv003, -v004, -mv004, -v034, -v004, -mv004, -mv106, -mv024) %>%
  rename(
    countrycode = v000, 
    cluster_number = v001, 
    hh_number = v002, 
    line_number = v003,
    hhid = hhid.x
  )


mdhs_children <- merge.data.frame(mdhs_br, mdhs_kr,
                                  by.x = "children_identifier",
                                  by.y = "children_identifier", 
                                  all = FALSE)

mdhs_children <- mdhs_children %>% 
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

mozam_final <- merge.data.frame(mdhs_couple, mdhs_children, 
                                by.x = "mother_uniq_id",
                                by.y = "mother_uniqid", 
                                all = FALSE)

mozam_final <- mozam_final %>% 
  select(-countrycode.x, -countrycode.y, -caseid.x, -bidx.x, -cluster_number.y,
         -hh_number.y, -line_number.y, -hh_number.x, -cluster_number.x, -line_number.x)

mozam_final <- merge.data.frame(mdhs_hr, mozam_final, 
                                by.x = "hhid",
                                by.y = "hhid", 
                                all = FALSE)

write_dta(mozam_final, "mozam_final.dta")





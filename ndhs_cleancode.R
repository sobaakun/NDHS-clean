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
ndhs_ir <- read_dta("Data/NP_2022_DHS_11052024_419_222077/NPIR82DT/NPIR82FL.DTA")
ndhs_ir <- ndhs_ir %>% 
  select(caseid, v000, v001, v002, v003, v004, v012, v024, v040, v106, v107, 
         v130, v131, v136, v151, v201, 5355:5370, mth22, mth23, mth24, 
         sdist, v007, v006) %>%
  mutate(hhid = paste0(v001, "-", v002),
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
    fgad = mth24,
    district = sdist,
    nyear = v007,
    month = v006
  )

#importing birth record (BR) dataset for mortality rate calculation
ndhs_br <- read_dta("Data/NP_2022_DHS_11052024_419_222077/NPBR82DT/NPBR82FL.DTA")
ndhs_br <- ndhs_br %>% 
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

ndhs_br[["prev_bint"]] <- ifelse(is.na(ndhs_br[["prev_bint"]]), 999, ndhs_br[["prev_bint"]])
ndhs_br[["birth_size"]] <- ifelse(is.na(ndhs_br[["birth_size"]]), 999, ndhs_br[["birth_size"]])

ndhs_br <- ndhs_br %>%
  mutate(prev_bint = factor(prev_bint, levels = c(1,2,3,4,999), labels = c("Previous birth interval <2 years", "Previous birth interval 2 years", "Previous birth interval 3 years","Previous birth interval 4+ years", "missing"))) %>%
  mutate(birth_size = factor(birth_size, levels = c(1,2,99,999), labels = c("Birth size: Small/very small","Birth size: Average or larger", "Birth size: Don't know/missing", "missing")))

#MORTALITY RATES
ndhs_br_CMORT <- (ndhs_br[, c("v021", "v022","v024", "v025", "v005", "v008","v011", 
                              "b3", "b7", "v106", "v190", "child_sex", "mo_age_at_birth", "birth_order", "prev_bint","birth_size")])

# NNMR, PNNMR, IMR, CMR & U5MR
# TABLES 8.1, 8.2 and 8.3

# Different datasets for period ends: 5-9 and 10-14
ndhs_br_CMORT1 <- ndhs_br_CMORT
ndhs_br_CMORT2 <- ndhs_br_CMORT
ndhs_br_CMORT1$v008 <- ndhs_br_CMORT$v008 - 12 * (5)
ndhs_br_CMORT2$v008 <- ndhs_br_CMORT$v008 - 12 * (10)

resn1 <- as.data.frame(chmort(ndhs_br_CMORT))
resn1$period <- "0-4"

resn2 <- as.data.frame(chmort(ndhs_br_CMORT1))
resn2$period <- "5-9"
resn3 <- as.data.frame(chmort(ndhs_br_CMORT2))
resn3$period <- "10-14"

resc <- as.data.frame(rbind(chmort(ndhs_br_CMORT, Class="v024", Period = 120),
                            chmort(ndhs_br_CMORT, Class="v025", Period = 120),
                            chmort(ndhs_br_CMORT, Class="v106", Period = 120),
                            chmort(ndhs_br_CMORT, Class="v190", Period = 120),
                            chmort(ndhs_br_CMORT, Class="child_sex", Period = 120),
                            chmort(ndhs_br_CMORT, Class="mo_age_at_birth", Period = 120),
                            chmort(ndhs_br_CMORT, Class="birth_order", Period = 120),
                            chmort(ndhs_br_CMORT, Class="prev_bint", Period = 120),
                            chmort(ndhs_br_CMORT, Class="birth_size", Period = 120)))

write_xlsx(resn1, path = "MRates(0-4).xlsx")
write_xlsx(resn1, path = "MRates(5-9).xlsx")
write_xlsx(resn1, path = "MRates(10-14).xlsx")

ndhs_br <- ndhs_br %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx))

#importing household dataset
ndhs_hr <- read_dta("Data/NP_2022_DHS_11052024_419_222077/NPHR82DT/NPHR82FL.DTA")
ndhs_hr <- ndhs_hr %>% 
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
ndhs_kr <- read_dta("Data/NP_2022_DHS_11052024_419_222077/NPKR82DT/NPKR82FL.DTA")
ndhs_kr <- ndhs_kr %>%
  select(caseid, bidx,  v001, v002, v003, v005, hw70, hw72, hw71, hw56, hw1) %>%
  mutate(wt = v005/1e6)

#severely stunted
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_sev_stunt =
           case_when(
              hw70< -300  ~ 1 ,
              hw70>= -300 & hw70<9996 ~ 0 ,
              hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_stunt = c(99))) %>%
  set_value_labels(nt_ch_sev_stunt = c("Yes" = 1, "No"=0  )) %>%
  set_variable_labels(nt_ch_sev_stunt = "Severely stunted child under 5 years")

#Stunted
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_stunt =
           case_when(
            hw70< -200  ~ 1 ,
            hw70>= -200 & hw70<9996 ~ 0 ,
            hw70>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_stunt = c(99))) %>%
  set_value_labels(nt_ch_stunt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_stunt = "Stunted child under 5 years")

#Mean haz
ndhs_kr <- ndhs_kr %>%
  mutate(haz = case_when(hw70<996 ~ hw70/100)) 
ndhs_kr$nt_ch_mean_haz <- matrixStats::weightedMean(ndhs_kr$haz, ndhs_kr$wt, idxs = NULL, na.rm = TRUE)

#Severely wasted 
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_sev_wast =
           case_when(
              hw72< -300  ~ 1 ,
              hw72>= -300 & hw72<9996 ~ 0 ,
              hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_wast = c(99))) %>%
  set_value_labels(nt_ch_sev_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_wast = "Severely wasted child under 5 years")

#Wasted
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_wast =
           case_when(
              hw72< -200  ~ 1 ,
              hw72>= -200 & hw72<9996~ 0 ,
              hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_wast = c(99))) %>%
  set_value_labels(nt_ch_wast = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_wast = "Wasted child under 5 years")

#Overweight for height
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_ovwt_ht =
           case_when(
              hw72> 200 & hw72<9996 ~ 1 ,
              hw72<= 200 & hw72<9996 ~ 0 ,
              hw72>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_ht = c(99))) %>%
  set_value_labels(nt_ch_ovwt_ht = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_ht = "Overweight for height child under 5 years")

#Mean whz
ndhs_kr <- ndhs_kr %>%
  mutate(whz = case_when(hw72<996 ~ hw72/100)) 
ndhs_kr$nt_ch_mean_whz <- matrixStats::weightedMean(ndhs_kr$whz, ndhs_kr$wt, idxs = NULL, na.rm = TRUE)

#Severely underweight
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_sev_underwt =
           case_when(
              hw71< -300  ~ 1 ,
              hw71>= -300 & hw71<9996 ~ 0 ,
              hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_sev_underwt = c(99))) %>%
  set_value_labels(nt_ch_sev_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_underwt = "Severely underweight child under 5 years")

#Underweight
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_underwt =
           case_when(
              hw71< -200  ~ 1 ,
              hw71>= -200  & hw71<9996 ~ 0 ,
              hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_underwt = c(99))) %>%
  set_value_labels(nt_ch_underwt = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_underwt = "Underweight child under 5 years")

# //Overweight for age
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_ovwt_age =
           case_when(
              hw71> 200 & hw71<9996 ~ 1 ,
              hw71<= 200  & hw71<9996 ~ 0 ,
              hw71>=9996 ~ 99)) %>%
  replace_with_na(replace = list(nt_ch_ovwt_age = c(99))) %>%
  set_value_labels(nt_ch_ovwt_age = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_ovwt_age = "Overweight for age child under 5 years")

# //Mean waz
ndhs_kr <- ndhs_kr %>%
  mutate(waz = case_when(hw71<996 ~ hw71/100)) 
ndhs_kr$nt_ch_mean_waz <- matrixStats::weightedMean(ndhs_kr$waz, ndhs_kr$wt, idxs = NULL, na.rm = TRUE)

# *** Anemia indicators ***

#Any anemia
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_any_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<110 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_any_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_any_anem = "Any anemia - child 6-59 months")

#Mild anemia
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_mild_anem =
           case_when(
            hw1>5 & hw1<60 & hw56>99 & hw56<110 ~ 1 ,
            hw1>5 & hw1<60 & hw56<=99 | hw56>=110 ~ 0)) %>%
  set_value_labels(nt_ch_mild_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mild_anem = "Mild anemia - child 6-59 months")

#Moderate anemia
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_mod_anem =
           case_when(
             hw1>5 & hw1<60 & hw56>69 & hw56<100 ~ 1 ,
             hw1>5 & hw1<60 & hw56<=69 | hw56>=100 ~ 0)) %>%
  set_value_labels(nt_ch_mod_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_mod_anem = "Moderate anemia - child 6-59 months")

#Severe anemia
ndhs_kr <- ndhs_kr %>%
  mutate(nt_ch_sev_anem =
           case_when(
             hw1>5 & hw1<60 & hw56<70 ~ 1 ,
             hw1>5 & hw1<60 & hw56>=70 ~ 0)) %>%
  set_value_labels(nt_ch_sev_anem = c("Yes" = 1, "No"=0)) %>%
  set_variable_labels(nt_ch_sev_anem = "Severe anemia - child 6-59 months")

#creating childID 
ndhs_kr <- ndhs_kr %>%
  mutate(children_identifier = paste0(v001, "-", v002, "-", v003, "-", bidx),
         mother_uniqid = paste0(v001, "-", v002, "-", v003))

ndhs_children <- merge.data.frame(ndhs_br, ndhs_kr,
                                  by.x = "children_identifier",
                                  by.y = "children_identifier", 
                                  all = FALSE)

ndhs_children <- ndhs_children %>% 
  select(-caseid.y, -bidx.y, -v001.y, -v002.y, -v003.y, -v005.y, -b6, -v025, 
         -v008, -v005.x, -v021, -v023, -v106, -v190, -v201, -v022, -v024, -b4) %>%
  rename(
    dob_cmc = v011, 
    age_at_death = b7, 
    size_birth = m18, 
    fever = h22, 
    cough = h31, 
    diarrhea = h11, 
    countrycode = v000, 
    cluster_number = v001.x, 
    hh_number = v002.x, 
    line_number = v003.x
  ) 

nepal_final <- merge.data.frame(ndhs_ir, ndhs_children, 
                                by.x = "mother_uniqid",
                                by.y = "mother_uniqid", 
                                all = FALSE)

nepal_final <- nepal_final %>% 
  select(-v000, -v001, -v002, -v003, -v004, -caseid.x, -bidx.x)

nepal_final <- merge.data.frame(ndhs_hr, nepal_final, 
                                by.x = "hhid",
                                by.y = "hhid", 
                                all = FALSE)

nepal_final <- nepal_final %>%
  select(-hv000, -hv001, -hv002)

#Weather data merging
NASAweather <- read_dta("C:/Users/dchir/Desktop/HDSN/ACE Study/Data/NASAweater.dta")

NASAweather$year <- format(as.Date(NASAweather$date), "%Y")
NASAweather <- NASAweather %>%
  select(year, district, T2M, T2M_MAX, T2M_MIN) %>% 
  group_by(year, district)

NASAweather_summary <- NASAweather %>%
  summarise(
    avg_T2M = mean(T2M, na.rm = TRUE),
    max_T2M = max(T2M, na.rm = TRUE),
    min_T2M = min(T2M, na.rm = TRUE), 
    avg_T2M_MAX = mean(T2M_MAX, na.rm = TRUE), 
    max_T2M_MAX = max(T2M_MAX, na.rm = TRUE),
    min_T2M_MAX = min(T2M_MAX, na.rm = TRUE), 
    avg_T2M_MIN = mean(T2M_MIN, na.rm = TRUE), 
    max_T2M_MIN = max(T2M_MIN, na.rm = TRUE), 
    min_T2M_MIN = min(T2M_MIN, na.rm = TRUE)
  )

district_map <- c(
  "101" = "TAPLEJUNG", "102" = "SANKHUWASABHA", "103" = "SOLUKHUMBU",
  "104" = "OKHALDHUNGA", "105" = "KHOTANG", "106" = "BHOJPUR",
  "107" = "DHANKUTA", "108" = "TERHATHUM", "109" = "PANCHTHAR",
  "110" = "ILAM", "111" = "JHAPA", "112" = "MORANG", "113" = "SUNSARI",
  "114" = "UDAYAPUR", "201" = "SAPTARI", "202" = "SIRAHA", "203" = "DHANUSHA",
  "204" = "MAHOTTARI", "205" = "SARLAHI", "206" = "RAUTAHAT", "207" = "BARA",
  "208" = "PARSA", "301" = "DOLAKHA", "302" = "SINDHUPALCHOK", "303" = "RASUWA",
  "304" = "DHADING", "305" = "NUWAKOT", "306" = "KATHMANDU", "307" = "BHAKTAPUR",
  "308" = "LALITPUR", "309" = "KABHREPALANCHOK", "310" = "RAMECHHAP",
  "311" = "SINDHULI", "312" = "MAKWANPUR", "313" = "CHITAWAN", "401" = "GORKHA",
  "402" = "MANANG", "403" = "MUSTANG", "404" = "MYAGDI", "405" = "KASKI",
  "406" = "LAMJUNG", "407" = "TANAHU", "408" = "NAWALPARASI_E", 
  "409" = "SYANGJA", "410" = "PARBAT", "411" = "BAGLUNG", "501" = "RUKUM_E",
  "502" = "ROLPA", "503" = "PYUTHAN", "504" = "GULMI", "505" = "ARGHAKHANCHI",
  "506" = "PALPA", "507" = "NAWALPARASI_W", "508" = "RUPANDEHI",
  "509" = "KAPILBASTU", "510" = "DANG", "511" = "BANKE", "512" = "BARDIYA",
  "601" = "DOLPA", "602" = "MUGU", "603" = "HUMLA", "604" = "JUMLA",
  "605" = "KALIKOT", "606" = "DAILEKH", "607" = "JAJARKOT", "608" = "RUKUM_W",
  "609" = "SALYAN", "610" = "SURKHET", "701" = "BAJURA", "702" = "BAJHANG",
  "703" = "DARCHULA", "704" = "BAITADI", "705" = "DADELDHURA", "706" = "DOTI",
  "707" = "ACHHAM", "708" = "KAILALI", "709" = "KANCHANPUR"
)

nepal_final$district <- district_map[as.character(nepal_final$district)]

nepal_final <- nepal_final %>%
  mutate(
    approx_year = ifelse(month >= 10, nyear + 1, nyear),
    year = approx_year - 57
  )

nepal_final <- nepal_final %>%
  mutate(year = as.integer(year)) %>%
  select(-approx_year) %>%
  left_join(
    NASAweather_summary %>% mutate(year = as.integer(year)),
    by = c("district", "year")
  )

write_dta(nepal_final, "nepal_final.dta")

library(sf)
library(mapview)
library(httr)
library(jsonlite)
library(data.table)

districts <- st_read("C:/Users/dchir/Downloads/hermes_NPL_wgs_2.shp", , quiet = TRUE)

dist.centroid <- as.data.frame(districts[, c("PROVINCE", "DISTRICT")])
dist.centroid$geometry <- NULL

for (i in 1:nrow(dist.centroid)) {
  x <- districts[[3]][[i]][[1]] |> summary()
  dist.centroid[i, "lon"] <- as.numeric(sub(".*:(\\d+\\.?\\d*).*", "\\1", x[4, 1]))
  dist.centroid[i, "lat"] <- as.numeric(sub(".*:(\\d+\\.?\\d*).*", "\\1", x[4, 2]))
}

gps.points <- st_as_sf(dist.centroid, coords = c("lon", "lat"), crs = "EPSG:4326")


mapview(districts, 
        alpha.regions = 0, 
        color = "red", 
        crs = "EPSG:4326", 
        legend = FALSE) + 
  mapview(gps.points,
          alpha = 0.7, 
          grid = FALSE)


get_nasa_power_data <- function(lat, lon, start_date, end_date, parameters = "T2M", temporal = "daily") {
  base_url <- "https://power.larc.nasa.gov/api/temporal"
  url <- paste0(base_url, "/", temporal, "/point?",
                "parameters=", parameters,
                "&start=", start_date,
                "&end=", end_date,
                "&latitude=", lat,
                "&longitude=", lon,
                "&community=AG",
                "&format=JSON")
  
  res <- GET(url)
  if (status_code(res) == 200) {
    json <- content(res, "text")
    data <- fromJSON(json, flatten = TRUE)
    dates <- names(data$properties$parameter[[1]])
    df <- data.frame(date = dates)
    param_names <- names(data$properties$parameter)
    for (param in param_names) {
      df[[param]] <- unlist(data$properties$parameter[[param]])
    }
    
    return(df)
  } else {
    warning(paste("Failed for:", lat, lon))
    return(NULL)
  }
}

start_date <- "20230101"
end_date <- "20231231"
parameter <- "PRECTOT,PS,QV2M,RH2M,T2M,T2MWET,T2M_MAX,T2M_MIN,T2M_RANGE,TS,WS10M,WS10M_MAX,WS10M_MIN,WS10M_RANGE,WS50M,WS50M_MAX,WS50M_MIN,WS50M_RANGE"  

results_list <- list()

for (i in 1:nrow(dist.centroid)) {
  district_name <- dist.centroid$DISTRICT[i]
  lat <- dist.centroid$lat[i]
  lon <- dist.centroid$lon[i]
  
  cat("Fetching data for:", district_name, "\n")
  
  df <- get_nasa_power_data(lat, lon, start_date, end_date, parameters = parameter)
  if (!is.null(df)) {
    df$district <- district_name
    results_list[[district_name]] <- df
  }
}


final_data <- rbindlist(results_list, use.names = TRUE, fill = TRUE)

final_data[, date := as.Date(date, format = "%Y%m%d")]


write_dta(final_data, "2023data.dta")
  

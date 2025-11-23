if(!is.null(dev.list())) dev.off
rm(list = ls())
cat("\014")

library(haven)
library(tidyverse)

nepal_final_1 <- read_dta("C:\\Users\\dchir\\Desktop\\HDSN\\DHS Research\\codefile\\nepal_final_1.dta")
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

nepal_final_1$district <- district_map[as.character(nepal_final_1$district)]

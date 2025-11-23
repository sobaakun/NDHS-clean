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

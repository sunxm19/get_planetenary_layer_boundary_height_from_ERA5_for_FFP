### planetenary bounday layer height
##install.packages("ecmwfr")
library("ecmwfr")
library("ncdf4")
wf_set_key(user = "18c92666-9495-4638-8f2d-648cfec860e3", 
           key = "fec77c5e-3e7d-40d9-a253-8e388cb88757")
wf_get_key()

Sys.setenv(CDSKEY = "fec77c5e-3e7d-40d9-a253-8e388cb88757")
Sys.setenv(CDSUID = "18c92666-9495-4638-8f2d-648cfec860e3")
# Coordinates for UNL Eastern Nebraska Research, Extension and Education Center (ENREEC), Mead, NE
# Latitude: 41.164° N, Longitude: 96.470° W
mead_lat <- 41.145
mead_lon <- -96.462
# Define area around Mead site (small bounding box)
# Format: North, West, South, East
mead_area <- c(mead_lat + 0.1, mead_lon - 0.1, mead_lat - 0.1, mead_lon + 0.1)

for (my_year in c(seq(from = 2016, to = 2025, by = 1))){
  request <- 
    list(
      dataset_short_name = "reanalysis-era5-single-levels",
      format = "netcdf",
      product_type = "reanalysis",
      variable = "boundary_layer_height",
      year = as.character(my_year),
      month = c("01", "02", "03", "04", "05", "06", 
                "07", "08", "09", "10", "11", "12"),
      day = c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
              "11", "12", "13", "14", "15", "16", "17", "18", "19", "20",
              "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31"),
      time = c("00:00", "01:00", "02:00", "03:00", "04:00", "05:00",
               "06:00", "07:00", "08:00", "09:00", "10:00", "11:00",
               "12:00", "13:00", "14:00", "15:00", "16:00", "17:00",
               "18:00", "19:00", "20:00", "21:00", "22:00", "23:00"),
      area = mead_area,
      grid = c(0.01, 0.01),  # Higher resolution for precise location
      target = paste0("era5_pblh_", my_year, ".nc")
    )
  
  ltar_pblh <- wf_request(
    request = request,
    transfer = TRUE,
    path = "./footprint/era5_pblh",
    verbose = TRUE)
}
#####
nc_file_path_2015 <- here("footprint", "era5_pblh", "era5_pblh_2015.nc")
nc_file_path_2016 <- here("footprint", "era5_pblh", "era5_pblh_2016.nc")
nc_file_path_2017 <- here("footprint", "era5_pblh", "era5_pblh_2017.nc")
nc_file_path_2018 <- here("footprint", "era5_pblh", "era5_pblh_2018.nc")
nc_file_path_2019 <- here("footprint", "era5_pblh", "era5_pblh_2019.nc")
nc_file_path_2020 <- here("footprint", "era5_pblh", "era5_pblh_2020.nc")
nc_file_path_2021 <- here("footprint", "era5_pblh", "era5_pblh_2021.nc")
nc_file_path_2022 <- here("footprint", "era5_pblh", "era5_pblh_2022.nc")
nc_file_path_2023 <- here("footprint", "era5_pblh", "era5_pblh_2023.nc")
nc_file_path_2024 <- here("footprint", "era5_pblh", "era5_pblh_2024.nc")
nc_file_path_2025 <- here("footprint", "era5_pblh", "era5_pblh_2025.nc")



nc <- nc_open(nc_file_path_2015)
all_vars <- names(nc$var)
all_dims <- names(nc$dim)

cat("Available variables:", paste(all_vars, collapse = ", "), "\n")
cat("Available dimensions:", paste(all_dims, collapse = ", "), "\n")

extract_mead_data <- function(nc_file_path, target_lat, target_lon){
  # Read variables
  nc <- nc_open(nc_file_path)
  pbl_height <- ncvar_get(nc, "blh")
  lon <- ncvar_get(nc, "longitude")
  lat <- ncvar_get(nc, "latitude")
  time <- ncvar_get(nc, "valid_time")
  
  # Convert time to POSIXct
  time_units <- ncatt_get(nc, "valid_time", "units")$value
  time_posix <- as.POSIXct(time, origin = "1970-01-01 00:00:00 UTC", 
                           tz = "Etc/GMT+6")
  # Find closest grid point to Mead coordinates
  lat_idx <- which.min(abs(lat - mead_lat))
  lon_idx <- which.min(abs(lon - mead_lon))
  
  # Extract data for Mead site
  mead_data <- data.frame(
    DateTime = time_posix,
    PBL_Height = as.vector(pbl_height[lon_idx, lat_idx, ]),
    Latitude = lat[lat_idx],
    Longitude = lon[lon_idx],
    Grid_Lat_Index = lat_idx,
    Grid_Lon_Index = lon_idx)
  
  # Close the netCDF file
  nc_close(nc)
  
  return(mead_data)
}


ltar_pblh_2015 <- extract_mead_data(nc_file_path_2015, mead_lat, mead_lon)
ltar_pblh_2016 <- extract_mead_data(nc_file_path_2016, mead_lat, mead_lon)
ltar_pblh_2017 <- extract_mead_data(nc_file_path_2017, mead_lat, mead_lon)
ltar_pblh_2018 <- extract_mead_data(nc_file_path_2018, mead_lat, mead_lon)
ltar_pblh_2019 <- extract_mead_data(nc_file_path_2019, mead_lat, mead_lon)
ltar_pblh_2020 <- extract_mead_data(nc_file_path_2020, mead_lat, mead_lon)
ltar_pblh_2021 <- extract_mead_data(nc_file_path_2021, mead_lat, mead_lon)
ltar_pblh_2022 <- extract_mead_data(nc_file_path_2022, mead_lat, mead_lon)
ltar_pblh_2023 <- extract_mead_data(nc_file_path_2023, mead_lat, mead_lon)
ltar_pblh_2024 <- extract_mead_data(nc_file_path_2024, mead_lat, mead_lon)
ltar_pblh_2025 <- extract_mead_data(nc_file_path_2025, mead_lat, mead_lon)
###
ltar_pblh <- 
  bind_rows(ltar_pblh_2015,
            ltar_pblh_2016,
            ltar_pblh_2017,
            ltar_pblh_2018,
            ltar_pblh_2019,
            ltar_pblh_2020,
            ltar_pblh_2021,
            ltar_pblh_2022,
            ltar_pblh_2023,
            ltar_pblh_2024,
            ltar_pblh_2025) |> 
  select(my_datetime = DateTime,
         pblh        = PBL_Height) |> 
  pad(by = "my_datetime", interval = "30 min") |> 
  mutate(pblh_interpolated = na.approx(pblh))

saveRDS(object = ltar_pblh, 
        file   = here("footprint", "era5_pblh", "ltar_pblh.rds"))
ltar_pblh <- readRDS(file   = here("footprint", "era5_pblh", "ltar_pblh.rds"))
######


# crop mask and reproject crop type data for mHM-Nitrate model input

# if(!require('pacman')) {
#   install.packages('pacman')
#   library('pacman')
# }
library('pacman')
p_load(tidyverse,terra,sf,here)

# 
process_crop_data <- function(year) {
  cat("Processing crop data for year:", year, "\n")
  
  # Load crop data for specific year
  crop_file <- here(paste0("data/raw/croptypes_", year, ".tif"))
  cropdata <- rast(crop_file)
  cat("Loaded crop data for", year, "\n")
  
  # Read domain
  domain <- st_read(here("./data/raw/domain.shp"))
  
  # Reproject domain to match crop crs
  domain <- st_transform(domain, crs(cropdata))
  
  # Crop to domain
  cropdata_domain <- crop(cropdata, domain,ext=TRUE)
  cat("Cropped to domain\n")
  
  # Read bode catchment dem for reprojection
  # LAI <- rast(here("data/raw/LAI_class.asc"))
  dem <- rast(here("data/raw/dem_25.tif"))
  crs(dem) <- "+proj=tmerc +lat_0=0 +lon_0=12 +k=1 +x_0=4500000 +y_0=0 +ellps=bessel +towgs84=598.1,73.7,418.2,0.202,0.045,-2.455,6.7 +units=m +no_defs"
  # Reproject to match dem
  cropdata_reproj <- project(cropdata_domain, dem, res = 25, method = "near")
  cat("Reprojected to match dem\n")
  

  # Save reprojected data
  output_file <- here(paste0("data/processed/bode_cropType_10m_proj_", year, ".tif"))
  writeRaster(cropdata_reproj,filename =  output_file,  NAflag = -9999, overwrite = TRUE)
  cat("Saved processed raster:", output_file, "\n")
}


years <- 2021:2024

 
map_dfr(years, process_crop_data)


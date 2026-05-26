######################################################
####### extracting directly from GWF avoiding Google Earth Engine

library(httr2)
library(jsonlite)

library(dplyr)
library(purrr)


library(terra)
library(sf)

options(error = NULL)


range<-st_read("range/SCrange.shp")
target_crs <- "EPSG:6933"
res_m <- 2000 # 2km IUCN resolution request

range_utm<-st_transform(range, target_crs)
extent<-ext(range_utm)


template_2km <- rast(ext = extent, res = res_m, crs = target_crs)
values(template_2km) <- 1
template_2km <- mask(template_2km, range_utm)  # NA outside AOI


source("authenticate.R")
source("helpers.R")

aoi_sf<-range

api_key<-api_key

BASE_URL   <- "https://data-api.globalforestwatch.org"


##########################################################
#get data approach

download_raster_for_aoi <- function(dataset,
                                    version = "latest",
                                    pixel_meaning,
                                    grid = NULL,
                                    aoi_sf,
                                    out_dir = "gfw_tiles",
                                    max_tiles = 500) {
  
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  assets <- get_dataset_assets(dataset, version)
  asset_row <- pick_asset(assets, pixel_meaning = pixel_meaning, grid = grid)
  
  # Infer grid/pixel_meaning from URI if not provided
  if (is.null(grid)) grid <- parse_grid_from_uri(asset_row$asset_uri)
  
  message("asset_id: ", asset_row$asset_id)
  message("grid: ", grid, " | pixel_meaning: ", pixel_meaning)
  
  tiles_info <- get_tiles_info(asset_row$asset_id)
  tiles_sf <- tiles_info_to_sf(tiles_info)
  
  # option if we want to inspect once to confirm the tile-name column
  # print(names(tiles_sf)); print(head(tiles_sf))
  
  tiles_hit <- select_tiles_bbox(tiles_sf, aoi_sf)
  
  # determine where the tile filename lives
  name_col <- if ("name" %in% names(tiles_hit)) "name" else {
    # sometimes it's stored as "properties.name" or similar—pick any col that looks like a path to tif
    cand <- names(tiles_hit)[sapply(tiles_hit, \(z) any(grepl("\\.tif$", as.character(z))))]
    if (length(cand) == 0) stop("Could not find a tile name column ending in .tif in tiles_info output.")
    cand[1]
  }
  
  tile_ids <- vapply(as.character(tiles_hit[[name_col]]), extract_tile_id, character(1))
  tile_ids <- unique(tile_ids)
  
  message("Tiles intersecting AOI bbox: ", length(tile_ids))
  if (length(tile_ids) > max_tiles) {
    stop("Too many tiles (", length(tile_ids), "). Consider a smaller AOI or raise max_tiles.")
  }
  
  files <- map_chr(tile_ids, function(tid) {
    out_file <- file.path(out_dir, sprintf("%s_%s_%s_%s.tif", dataset, version, pixel_meaning, tid))
    if (!file.exists(out_file)) {
      download_geotiff_tile(dataset, version, grid, pixel_meaning, tid, out_file)
    } else out_file
  })
  
  # Mosaic + crop/mask
  r_list <- lapply(files, terra::rast)
  
  r_mos <- if (length(r_list) == 1) {
    r_list[[1]]
  } else {
    do.call(terra::mosaic, r_list)
  }
  
  
  aoi_v <- terra::vect(st_transform(st_make_valid(aoi_sf), 4326))
  r_crop <- terra::crop(r_mos, aoi_v)
  r_mask <- terra::mask(r_crop, aoi_v)
  
  list(raster = r_mask, files = files, asset = asset_row)
}

###########################################################


loss_year_all <- download_raster_for_aoi(
  dataset = "umd_tree_cover_loss",
  version = "latest",
  pixel_meaning = "year",
  grid = "10/40000",
  aoi_sf = range,
  out_dir = "gfw_tiles_loss_year_all"
)


loss_year_r <- loss_year_all$raster

loss_year_r
crs(loss_year_r)
ext(loss_year_r)


writeRaster(loss_year_r, "data/loss_year_all_AOI.tif", overwrite = TRUE)

global(loss_year_r, fun = base::range, na.rm = TRUE)
head(freq(loss_year_r), 30)


aoi_v  <- vect(st_transform(st_make_valid(aoi_sf), 4326))


target_crs <- "EPSG:6933"

# Loss-year is categorical -> use nearest neighbor
loss_eq <- project(loss_year_r, target_crs, method = "near")

# AOI in same CRS
aoi_eq <- project(aoi_v, target_crs)

# 2 km template raster covering AOI
template_2km <- rast(ext(aoi_eq), res = 2000, crs = target_crs)

# Mask template to AOI 
template_2km <- rasterize(aoi_eq, template_2km, field = 1, background = NA)

code = year - 2000


# Pixel area in m² at the equal-area raster resolution
px_area_m2 <- cellSize(loss_eq, unit = "m")


years <- 2001:2025

loss_2km_layers <- lapply(years, function(y) {
  code <- y - 2000L
  
  # area lost in that year (m²) at native resolution
  m2 <- ifel(loss_eq == code, px_area_m2, 0)
  
  # sum m² into 2 km cells, convert to ha
  ha_2km <- resample(m2, template_2km, method = "sum") / 10000
  
  names(ha_2km) <- paste0("loss_ha_", y)
  ha_2km
})

loss_2km <- rast(loss_2km_layers)
loss_2km <- mask(loss_2km, aoi_eq)

writeRaster(loss_2km, "data/loss_2km_ha_2001_2025.tif", overwrite = TRUE)

gc()



##forest cover 2000
assets_tcd <- get_dataset_assets("umd_tree_cover_density_2000", "latest")
head(assets_tcd$data$asset_uri, 20)

#yep


tcd2000 <- download_raster_for_aoi(
  dataset = "umd_tree_cover_density_2000",
  version = "latest",
  pixel_meaning = "percent",     # check it matches uri
  grid = "10/40000",             # check same grid
  aoi_sf = range,
  out_dir = "gfw_tiles_tcd2000"
)

tcd2000_r <- tcd2000$raster

# Reproject + downsample canopy cover using area-weighted averaging
# (GDAL "average" resampling is appropriate for continuous % data)
tcd2000_2km <- project(tcd2000_r, template_2km, method = "average")
tcd2000_2km <- mask(tcd2000_2km, aoi_eq)
names(tcd2000_2km) <- "tcd2000_pct_mean"


final_stack <- c(tcd2000_2km, loss_2km)


writeRaster(final_stack, "data/gfw_2km_forestcover2000_and_loss2001_2025.tif", overwrite = TRUE)


###################################################
##cover change

loss_eq <- project(loss_year_r, target_crs, method = "near")      # categorical
tcd_eq  <- project(tcd2000_r,  target_crs, method = "bilinear")   # continuous %

# Ensure they align (same grid). If they don't, snap lossyear to tcd grid:
loss_eq <- resample(loss_eq, tcd_eq, method = "near")


years <- 2000:2025

# Build yearly canopy rasters at 2km
tcd2km_years <- lapply(years, function(y) {
  k <- y - 2000L  # 2000->0, 2001->1, ... 2025->25
  
  # Pixels lost on/before year y -> 0 canopy, else keep baseline tcd
  # Treat NA in loss_eq as "no loss"
  tcd_y <- ifel(!is.na(loss_eq) & loss_eq <= k, 0, tcd_eq)
  
  # Aggregate to 2km by mean (area-weighted average behavior is acceptable here)
  tcd_2km <- project(tcd_y, template_2km, method = "average")
  tcd_2km <- mask(tcd_2km, aoi_eq)
  
  names(tcd_2km) <- paste0("tcd_pct_", y)
  tcd_2km
})

tcd_2km_stack <- rast(tcd2km_years)


writeRaster(tcd_2km_stack, "data/canopy_pct_2km_2000_2025.tif", overwrite = TRUE)

gc()

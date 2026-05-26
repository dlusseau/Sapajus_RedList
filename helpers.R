# Helper: authenticated GET




gfw_get_json <- function(url) {
  key <- Sys.getenv("GFW_API_KEY")
  stopifnot(nzchar(key))
  
  resp <- request(url) |>
    req_headers(
      `x-api-key` = key,
      # ask explicitly for json/geojson (doesn't always fix server mislabeling, but helps)
      Accept = "application/geo+json, application/json;q=0.9, */*;q=0.1"
    ) |>
    req_perform()
  
  resp_check_status(resp)
  
  ct <- resp_content_type(resp) %||% ""
  if (grepl("json", ct, ignore.case = TRUE)) {
    return(resp_body_json(resp, simplifyVector = TRUE))
  }
  
  # Content-type is not JSON (e.g., application/octet-stream) → parse raw
  raw <- resp_body_raw(resp)
  
  # If gzipped (magic bytes 1F 8B), decompress
  if (length(raw) >= 2 && raw[[1]] == as.raw(0x1f) && raw[[2]] == as.raw(0x8b)) {
    raw <- memDecompress(raw, type = "gzip")
  }
  
  txt <- rawToChar(raw)
  jsonlite::fromJSON(txt, simplifyVector = TRUE)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b


gfw_download_raw <- function(url) {
  key <- Sys.getenv("GFW_API_KEY")
  stopifnot(nzchar(key))
  
  resp <- request(url) |>
    req_headers(`x-api-key` = key) |>
    req_perform()
  
  resp_check_status(resp)
  resp_body_raw(resp)
}


parse_grid_pixel_from_uri <- function(uri) {
  # Find ".../<grid>/<pixel_meaning>/geotiff/..."
  m <- regexec("/([^/]+)/([^/]+)/geotiff/", uri)
  r <- regmatches(uri, m)[[1]]
  if (length(r) < 3) return(NULL)
  list(grid = r[[2]], pixel_meaning = r[[3]])
}

# Convert sf polygon to bbox polygon in WGS84 (for tile prefilter)
aoi_bbox_wgs84 <- function(aoi_sf) {
  aoi_ll <- st_transform(st_make_valid(aoi_sf), 4326)
  st_as_sfc(st_bbox(aoi_ll))
}



get_dataset_meta <- function(dataset) {
  url <- sprintf("https://data-api.globalforestwatch.org/dataset/%s", dataset)
  gfw_get_json(url)
}

get_dataset_assets <- function(dataset, version = "latest") {
  url <- sprintf("https://data-api.globalforestwatch.org/dataset/%s/%s/assets", dataset, version)
  gfw_get_json(url)
}


pick_asset <- function(assets_json, pixel_meaning, grid = NULL) {
  df <- as_tibble(assets_json$data)
  
  df2 <- df |>
    filter(grepl("/geotiff/", asset_uri)) |>
    filter(grepl(paste0("/", pixel_meaning, "/geotiff/"), asset_uri))
  
  if (!is.null(grid)) {
    df2 <- df2 |> filter(grepl(paste0("/", grid, "/"), asset_uri, fixed = TRUE))
  }
  
  if (nrow(df2) == 0) stop("No matching asset found for: ", pixel_meaning, " (grid=", grid, ")")
  df2[1, ]
}

parse_grid_from_uri <- function(uri) {
  # Example: .../epsg-4326/10/40000/year__tcd30_2000/geotiff/{tile_id}.tif
  parts <- strsplit(uri, "/", fixed = TRUE)[[1]]
  i <- match("geotiff", parts)
  if (is.na(i)) return(NULL)
  # grid is the two elements before pixel_meaning (which is right before geotiff)
  paste(parts[(i-3):(i-2)], collapse = "/")
}

parse_pixel_from_uri <- function(uri) {
  parts <- strsplit(uri, "/", fixed = TRUE)[[1]]
  i <- match("geotiff", parts)
  if (is.na(i)) return(NULL)
  parts[i-1]
}


as_assets_df <- function(assets_json) {
  d <- assets_json$data
  
  # Case A: already a data.frame/tibble
  if (inherits(d, "data.frame")) {
    # make sure required columns exist
    need <- c("asset_id", "asset_uri")
    miss <- setdiff(need, names(d))
    if (length(miss)) stop("assets$data is a data.frame but missing columns: ", paste(miss, collapse=", "))
    return(dplyr::as_tibble(d))
  }
  
  # Case B: list with asset_id/asset_uri as named vectors (list-of-columns)
  if (is.list(d) && all(c("asset_id", "asset_uri") %in% names(d))) {
    return(tibble::tibble(asset_id = d$asset_id, asset_uri = d$asset_uri))
  }
  
  # Case C: list-of-records
  if (is.list(d)) {
    asset_id  <- vapply(d, function(x) if (!is.null(x[["asset_id"]])) as.character(x[["asset_id"]]) else NA_character_, character(1))
    asset_uri <- vapply(d, function(x) if (!is.null(x[["asset_uri"]])) as.character(x[["asset_uri"]]) else NA_character_, character(1))
    return(tibble::tibble(asset_id = asset_id, asset_uri = asset_uri))
  }
  
  stop("Unrecognized assets$data structure: ", paste(class(d), collapse = ", "))
}


get_tiles_info <- function(asset_id) {
  url <- sprintf("https://data-api.globalforestwatch.org/asset/%s/tiles_info", asset_id)
  gfw_get_json(url)
}




tiles_info_to_sf <- function(tiles_info_json) {
  gj_txt <- toJSON(tiles_info_json, auto_unbox = TRUE)
  
  tmp <- tempfile(fileext = ".geojson")
  writeLines(gj_txt, tmp, useBytes = TRUE)
  sf::st_read(tmp, quiet = TRUE)
  
}

extract_tile_id <- function(x) {
  # expects ".../000R_000C.tif" or "000R_000C.tif"
  sub("\\.tif$", "", basename(x))
}

select_tiles_bbox <- function(tiles_sf, aoi_sf) {
  aoi_ll <- st_transform(st_make_valid(aoi_sf), 4326)
  bb <- st_as_sfc(st_bbox(aoi_ll))
  tiles_ll <- st_transform(tiles_sf, 4326)
  tiles_ll[st_intersects(tiles_ll, bb, sparse = FALSE)[,1], ]
}

extract_tile_id <- function(tile_name) {
  # docs example indicates tile name ends like ".../000R_000C.tif" and tile_id is "000R_000C" [1](https://developer.openepi.io/how-tos/getting-started-using-global-forest-watch-data-api)
  b <- basename(tile_name)
  sub("\\.tif$", "", b)
}



download_geotiff_tile <- function(dataset, version, grid, pixel_meaning, tile_id, out_file) {
  url <- sprintf(
    "https://data-api.globalforestwatch.org/dataset/%s/%s/download/geotiff?grid=%s&tile_id=%s&pixel_meaning=%s",
    dataset, version, grid, tile_id, pixel_meaning
  )
  bin <- gfw_download_raw(url)
  writeBin(bin, out_file)
  out_file
}

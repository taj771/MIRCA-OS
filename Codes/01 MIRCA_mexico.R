library(terra)
library(sf)
library(stringr)
library(dplyr)
library(purrr)
library(progressr)

# ----------------------------
# 1. Read AOI
# ----------------------------
aoi <- st_read("Monthly Growing Area Grids/shapefile/basins/conchos_basin.shp")
aoi_wgs84 <- st_transform(aoi, 4326)
aoi_vect <- terra::vect(aoi_wgs84)

# ----------------------------
# 2. List all year folders
# ----------------------------
base_dir <- "./Monthly Growing Area Grids/Monthly Growing Area Grids"

year_dirs <- list.dirs(base_dir, recursive = FALSE)

# ----------------------------
# 3. Build a metadata table for all files
# ----------------------------
meta <- purrr::map_dfr(year_dirs, function(dir_path) {
  
  year <- basename(dir_path)
  
  files <- list.files(
    dir_path,
    pattern = "\\.nc$",
    full.names = TRUE
  )
  
  tibble(
    file = files,
    year = year,
    crop = str_extract(basename(files), "(?<=MIRCA-OS_).*(?=_\\d{4})"),
    irrig = str_extract(basename(files), "(ir|rf)")
  )
})

# ----------------------------
# 4. Processing function
# ----------------------------
process_file <- function(file, crop, irrig, year) {
  r <- rast(file)
  r_crop <- crop(r, aoi_vect)
  r_mask <- mask(r_crop, aoi_vect)
  
  df <- as.data.frame(r_mask, xy = TRUE, na.rm = TRUE)
  
  df$crop <- crop
  df$irrigation <- irrig
  df$year <- year
  
  return(df)
}

# ----------------------------
# 5. Run with progress bar
# ----------------------------
handlers("txtprogressbar")

all_crops_df <- progressr::with_progress({
  pmap_dfr(meta, process_file)
})

# ----------------------------
# 6. Check final data
# ----------------------------
head(all_crops_df)


total_ir_point_year <- all_crops_df %>%
  filter(irrigation == "ir") %>%
  mutate(
    total_area = rowMeans(
      across(matches("^harvested_area_month=\\d+$"), ~na_if(., 0)),
      na.rm = TRUE
    )
  ) %>%
  group_by(year) %>%
  summarise(total_area = sum(total_area, na.rm = TRUE)) %>%
  ungroup()



library(ggplot2)

ggplot(total_ir_point_year, aes(x = year, y = total_area, group = 1)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Total Irrigated Harvested Area by Year",
    x = "Year",
    y = "Total Irrigated Harvested Area (ha)"
  ) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 5),
    labels = scales::comma
  )+
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank()
  )



total_ir_point_year_crop <- all_crops_df %>%
  filter(irrigation == "ir") %>%
  mutate(
    total_area = rowMeans(
      across(matches("^harvested_area_month=\\d+$"), ~na_if(., 0)),
      na.rm = TRUE
    )
  ) %>%
  group_by(year,crop) %>%
  summarise(total_area = sum(total_area, na.rm = TRUE)) %>%
  ungroup()




ggplot(total_ir_point_year_crop, aes(x = year, y = total_area, group = crop)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Total Irrigated Harvested Area by Crop and Year",
    x = "Year",
    y = "Total Irrigated Harvested Area (ha)"
  ) +
  theme_minimal() +
  facet_wrap(~ crop, scales = "free_y")+
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 60, hjust = 1)
  )



 ###############################################################################
# Lower Rio Grande Basin

# ----------------------------
# 1. Read AOI
# ----------------------------
aoi <- st_read("Monthly Growing Area Grids/shapefile/basins/lowerRioGrande_basin_MX_clip.shp")
aoi_wgs84 <- st_transform(aoi, 4326)
aoi_vect <- terra::vect(aoi_wgs84)

# ----------------------------
# 2. List all year folders
# ----------------------------
base_dir <- "./Monthly Growing Area Grids/Monthly Growing Area Grids"

year_dirs <- list.dirs(base_dir, recursive = FALSE)

# ----------------------------
# 3. Build a metadata table for all files
# ----------------------------
meta <- purrr::map_dfr(year_dirs, function(dir_path) {
  
  year <- basename(dir_path)
  
  files <- list.files(
    dir_path,
    pattern = "\\.nc$",
    full.names = TRUE
  )
  
  tibble(
    file = files,
    year = year,
    crop = str_extract(basename(files), "(?<=MIRCA-OS_).*(?=_\\d{4})"),
    irrig = str_extract(basename(files), "(ir|rf)")
  )
})

# ----------------------------
# 4. Processing function
# ----------------------------
process_file <- function(file, crop, irrig, year) {
  r <- rast(file)
  r_crop <- crop(r, aoi_vect)
  r_mask <- mask(r_crop, aoi_vect)
  
  df <- as.data.frame(r_mask, xy = TRUE, na.rm = TRUE)
  
  df$crop <- crop
  df$irrigation <- irrig
  df$year <- year
  
  return(df)
}

# ----------------------------
# 5. Run with progress bar
# ----------------------------
handlers("txtprogressbar")

all_crops_df <- progressr::with_progress({
  pmap_dfr(meta, process_file)
})

# ----------------------------
# 6. Check final data
# ----------------------------
head(all_crops_df)


total_ir_point_year <- all_crops_df %>%
  filter(irrigation == "ir") %>%
  mutate(
    total_area = rowMeans(
      across(matches("^harvested_area_month=\\d+$"), ~na_if(., 0)),
      na.rm = TRUE
    )
  ) %>%
  group_by(year) %>%
  summarise(total_area = sum(total_area, na.rm = TRUE)) %>%
  ungroup()



library(ggplot2)

ggplot(total_ir_point_year, aes(x = year, y = total_area, group = 1)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Total Irrigated Harvested Area by Year",
    x = "Year",
    y = "Total Irrigated Harvested Area (ha)"
  ) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 5),
    labels = scales::comma
  )+
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank()
  )



total_ir_point_year_crop <- all_crops_df %>%
  filter(irrigation == "ir") %>%
  mutate(
    total_area = rowMeans(
      across(matches("^harvested_area_month=\\d+$"), ~na_if(., 0)),
      na.rm = TRUE
    )
  ) %>%
  group_by(year,crop) %>%
  summarise(total_area = sum(total_area, na.rm = TRUE)) %>%
  ungroup()




ggplot(total_ir_point_year_crop, aes(x = year, y = total_area, group = crop)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "Total Irrigated Harvested Area by Crop and Year",
    x = "Year",
    y = "Total Irrigated Harvested Area (ha)"
  ) +
  theme_minimal() +
  facet_wrap(~ crop, scales = "free_y")+
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 60, hjust = 1)
  )





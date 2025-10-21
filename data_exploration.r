library(tidyverse)
library(visdat)
library(sf)
library(rnaturalearth)
library(ggmap)
library(ggspatial)
library(rosm)
library(prettymapr)
library(maptiles)

setwd("C:/Users/awsmilor/Git/Ward Lab/Fort-Hood-Abundance/Data")
getwd()

counts <- read.csv(file = "./20251015-182354/FORT_CAVAZOS_PointCount.csv") %>% 
  mutate(PointName = as.character(PointName))
coords <- read.csv(file = "./20251015-182354/FORT_CAVAZOS_SamplingUnitsCsv.csv") %>% 
  filter(Types == "Point Count Point") %>% 
  rename(PointName = Name)
veg <- readxl::read_xlsx("./2025_GBBS_Veg_Data.xlsx")

point_count <- left_join(counts, coords, by = join_by(PointName))

point_count_clean <- point_count %>% 
  select(-c(Description,ShortName,EventNote,ObservationNote)) %>% 
  filter(CommonName != "Surveyed No Birds") %>% 
  mutate(TransectName = as.character(TransectName))

vis_dat(point_count_clean)

rel_ab <- point_count_clean %>%
  group_by(PointName, BirdCd) %>%
  summarise(total_count = sum(BirdCount, na.rm = TRUE), .groups = "drop_last") %>%
  mutate(rab_GRSP = ifelse(BirdCd == "GRSP", total_count, 0),
         rab_NOBO = ifelse(BirdCd == "NOBO", total_count, 0)) %>%
  summarise(
    rab_GRSP = sum(rab_GRSP) / sum(total_count) * 100,
    rab_NOBO = sum(rab_NOBO) / sum(total_count) * 100,
    .groups = "drop"
  )

rel_ab_fin <- left_join(rel_ab, point_count_clean %>% 
                          distinct(PointName, .keep_all = TRUE) %>% 
                          select(PointName, TransectName, Latitude, Longitude), 
                        by = join_by(PointName))

rel_ab_fin %>% 
  group_by(TransectName) %>% 
  summarise(mean_GRSP = mean(rab_GRSP),
            mean_NOBO = mean(rab_NOBO))


###############
xmin <- min(rel_ab_fin$Longitude, na.rm = TRUE) - .01
xmax <- max(rel_ab_fin$Longitude, na.rm = TRUE) + .01
ymin <- min(rel_ab_fin$Latitude, na.rm = TRUE) - .01
ymax <- max(rel_ab_fin$Latitude, na.rm = TRUE) + .01

# Define bounding box
bbox <- st_bbox(c(xmin = xmin, ymin = ymin, xmax = xmax, ymax = ymax), crs = st_crs(4326))

# Download satellite basemap from Esri
basemap <- get_tiles(bbox, provider = "Esri.WorldImagery", zoom = 12)

# Plot
ggplot() +
  layer_spatial(basemap) +
  geom_point(data = rel_ab_fin, 
             aes(x = Longitude, y = Latitude, size = rab_GRSP, color = TransectName),
             alpha = 0.9) +
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax), expand = FALSE) +
  theme_minimal()

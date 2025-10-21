library(tidyverse)
library(visdat)
library(sf)
library(rnaturalearth)
library(ggspatial)
library(maptiles)
library(tidymodels)

#### Set working Directory
setwd("C:/Users/awsmilor/Git/Ward Lab/Fort-Hood-Abundance/Data") #work directory
setwd("/Users/alexsmilor/Ward Lab/Fort-Hood-Abundance/Data") #personal directory
getwd()

#### Read in Data and Perform Preliminary Cleaning ####
### Read in the point count data
counts <- read.csv(file = "./20251015-182354/FORT_CAVAZOS_PointCount.csv") %>% 
  mutate(PointName = as.character(PointName)) #Change the PointName column to the character class for consistency

### Read in the point coordinates (important for any future mapping)
coords <- read.csv(file = "./20251015-182354/FORT_CAVAZOS_SamplingUnitsCsv.csv") %>% 
  filter(Types == "Point Count Point") %>% #Filter out extraneous rows in the dataset and only include point coordinates
  rename(PointName = Name) #Rename the name column for consistency

### Read in the vegetation data for each point
veg <- readxl::read_xlsx("./2025_GBBS_Veg_Data.xlsx") %>% 
  select(-c(Column2)) #remove Column2, which has no data
colnames(veg) <-gsub(" ", "_", colnames(veg)) #Change the column names that have spaces to an underscore for easier use
#Clean up the point data and create a PointName column that matches the
veg <- veg %>% 
  mutate(Original_Point = as.character(Original_Point)) %>% 
  mutate(Correct_Point = as.numeric(ifelse(Correct_Point == "\"", Original_Point, Correct_Point)), #Replace all blank rows in the Correct Point column with their corresponding value in the Original_Point column
         Original_Point = as.numeric(Original_Point)) %>% 
  mutate(PointName = paste0(Transect, 0, Original_Point)) %>% 
  mutate(Shrub_Height = as.numeric(Shrub_Height))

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
model_prep <- left_join(rel_ab_fin, veg %>% 
                          distinct(PointName, .keep_all = TRUE))

vis_dat(model_prep)

#### Data Exploration Prior to Modeling
ggplot(model_prep, aes(x = Shrub_Coverage, y = rab_GRSP)) +
  # Add points colored by mean flow
  geom_point(aes(color = Shrub_Height)) +
  # Add a linear regression line
  geom_smooth(method = "lm", color = "red", linetype = 2) +
  # Apply the viridis color scale
  scale_color_viridis_c() +
  # Add a title, axis labels, and theme (w/ legend on the bottom)
  theme_linedraw() + 
  theme(legend.position = "bottom") + 
  labs(title = "Abundance vs Grass Height vs Tree Distance", 
       x = "Grass Height", 
       y = "Abundance GRSP",
       color = "Tree Distance")

#### Modeling ####
set.seed(101)
split <- initial_split(model_prep, prop = 0.7)

train <- training(split)
test <- testing(split)

cv <- vfold_cv(train, v = 10)

#Model Fitting and Workflow

rec <-  recipe(reb_GRSP ~ , data = penguins_train) %>%
  step_naomit(all_predictors(), all_outcomes())

rf_model <- rand_forest() %>%
  set_engine("ranger", importance = "impurity") %>%
  set_mode("classification")

rf_wf <- workflow() %>%
  # Add the recipe
  add_recipe(rec) %>%
  # Add the model
  add_model(rf_model) %>%
  # Fit the model
  fit(data = penguins_train) 

log_model <- logistic_reg() %>% 
  set_engine("glm") %>% 
  set_mode("classification")

log_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(log_model) %>%
  fit(data = penguins_train)

wf <- workflow_set(list(rec), list(log_model, rf_model)) %>%
  workflow_map('fit_resamples', resamples = penguins_cv) 

autoplot(wf)

rank_results(wf, rank_metric = "accuracy", select_best = TRUE)


############### Mapping Attempt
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
  geom_point(data = point_count_clean %>% 
               filter(BirdCd == "GRSP"), 
             aes(x = Longitude, y = Latitude#, size = rab_GRSP, color = TransectName
                 ),
             alpha = 0.8) +
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax), expand = FALSE) +
  theme_minimal()

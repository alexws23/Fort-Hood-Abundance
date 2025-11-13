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

data <- left_join(point_count_clean, veg %>% 
                          distinct(PointName, .keep_all = TRUE))

vis_dat(data)

write.csv(data, file = "Fort_Hood_Point_Count.csv")

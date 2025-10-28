library(tidyverse)

setwd("C:/Users/awsmilor/Git/Ward Lab/Fort-Hood-Abundance/Data") #work directory
setwd("/Users/alexsmilor/Ward Lab/Fort-Hood-Abundance/Data") #personal directory
getwd()

#### Read in Data and Perform Preliminary Cleaning and Data Prepatarion ####
### Read in the point count data
counts <- read.csv(file = "./20251015-182354/FORT_CAVAZOS_PointCount.csv") %>% 
  mutate(PointName = as.character(PointName)) #Change the PointName column to the character class for consistency

# Create a new dataframe that includes all species that had a count greater than 25 across the whole project
species <- counts %>% 
  group_by(BirdCd) %>% 
  summarise(count = sum(BirdCount)) %>% #Summarise how many of each species were counted in 2025
  filter(count > 25) %>% #If you want to adjust the parameters for the number of species included in the analysis, you can do so by changing the value here.
  ungroup()

# Change that dataframe to a list that includes only the species with a count of 25 or more
species <- unique(species$BirdCd)

## For loop for the relative abundance of each species for each point.
for (i in species) {
  colname1 <- paste0("rab_",i)
  
  tmp <- counts %>% 
    group_by(PointName,BirdCd) %>% 
    summarise(total_count = sum(BirdCount, na.rm = TRUE), .groups = "drop_last") %>% #calculate how many of each species were counted at each point
    mutate(prep = ifelse(BirdCd == i, total_count, 0)) %>% #create a column that has counts only for the species i
    ungroup() %>% 
    group_by(PointName) %>% 
    #Calculate relative abundance
    summarise(
      rab = sum(prep) / sum(total_count) * 100
    )
  #rename the relative abundance column to include the species (important for later)
  tmp[[colname1]] <- tmp$rab
  
  #Remove to old column
  tmp <- tmp %>% 
    select(-c(rab))
  
  #Rename the dataframe to include the species name.
  assign(paste("point_",i, sep = ""), tmp)
}

# Create a list of all dataframes
df_list <- mget(ls(pattern = "^point_.*"))

# Join all of the data frames together to create on dataframe with the relative abundance for each species that had a count greater than 25.
relative_abundance_point <- df_list %>% 
  reduce(full_join, by = "PointName")

#Remove individual dataframes to clean up the environment
rm(list = ls(pattern = "^point_.*"))

#Export the data as a csv
write.csv(relative_abundance_point, file = "relative_abundance_point.csv")

################
## For loop for the relative abundance of each species for each transect.
for (i in species) {
  colname1 <- paste0("rab_",i)
  
  tmp <- counts %>% 
    group_by(TransectName,BirdCd) %>% 
    summarise(total_count = sum(BirdCount, na.rm = TRUE), .groups = "drop_last") %>% 
    mutate(prep = ifelse(BirdCd == i, total_count, 0)) %>% 
    summarise(
      rab = sum(prep) / sum(total_count) * 100,
      .groups = "drop"
    )
  
  tmp[[colname1]] <- tmp$rab
  
  tmp <- tmp %>% 
    select(-c(rab))
  
  assign(paste("transect_",i, sep = ""), tmp)
}

# Create a list of all dataframes
df_list_2 <- mget(ls(pattern = "^transect_.*"))

# Join all of the data frames together to create on dataframe with the relative abundance for each species that had a count greater than 25.
relative_abundance_transect <- df_list_2 %>% 
  reduce(full_join, by = "TransectName")

rm(list = ls(pattern = "^transect_.*"))

write.csv(relative_abundance_transect, file = "relative_abundance_transect.csv")

################
## For loop for the overall relative abundance of each species
for (i in species) {
  colname1 <- paste0("rab_",i)
  
  tmp <- counts %>% 
    group_by(ProjectId,BirdCd) %>% 
    summarise(total_count = sum(BirdCount, na.rm = TRUE), .groups = "drop_last") %>% 
    mutate(prep = ifelse(BirdCd == i, total_count, 0)) %>% 
    summarise(
      rab = sum(prep) / sum(total_count) * 100,
      .groups = "drop"
    )
  
  tmp[[colname1]] <- tmp$rab
  
  tmp <- tmp %>% 
    select(-c(rab))
  
  assign(paste("overall_",i, sep = ""), tmp)
}

# Create a list of all dataframes
df_list_3 <- mget(ls(pattern = "^overall_.*"))

# Join all of the data frames together to create on dataframe with the relative abundance for each species that had a count greater than 25.
relative_abundance_overall <- df_list_3 %>% 
  reduce(full_join, by = "ProjectId")

#Rename columns to remove the "rab_" prefix
colnames(relative_abundance_overall) <- gsub("rab_","",colnames(relative_abundance_overall))

#pivot the dataframe longer
relative_abundance_overall <- relative_abundance_overall %>% 
  select(-c(ProjectId)) %>% 
  pivot_longer(cols = AMCR:YBCU,              # all columns
               names_to = "species",                # new column name for species
               values_to = "relative_abundance")                 # new column name for relative abundance

rm(list = ls(pattern = "^overall_.*"))

write.csv(relative_abundance_overall, file = "relative_abundance_overall.csv")

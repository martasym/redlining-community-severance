# Load necessary R packages

library(sf)
library(dplyr)
library(ggplot2) 
library("patchwork") 

# The purpose of this R document is to assign each 2019 block group the 1940 census tract 
  # values for the tract that takes up the largest area.
### Updated December 5, 2026 per revision.

## the map demonstrates overlap between two census groups 
census1940_sf %>%
  ggplot(aes(fill = Tot_Pop)) + 
  geom_sf(color = NA) + 
  geom_sf(data = spatial_context, color = "blue", fill = NA, alpha = 0) +
  geom_sf(data = census2019_sf_bg, color = "yellow", fill = NA) +
  scale_fill_viridis_c(option = "magma", direction = -1)

####################
# Try to adjust tract with water population discrepancy - spatial outline

check_overlap <- ggplot() +
  geom_sf(data = census1940_sf, color = "red", fill = NA ) +
  geom_sf(data = census2019_sf_bg, color = "blue", fill = NA) +
  geom_sf(data = index_join, color = "green", fill = "green", alpha = 0) +
  scale_fill_viridis_c(option = "magma", direction = -1)
check_overlap
###################


# Calculate the original tract areas
census1940_sf$area_1940 <- as.numeric(st_area(census1940_sf))

# 1) Create an intersection data set, representing the smaller spacial pieces 
  # formed through overlap between the 2019 census 

bg2019_census1940_overlap <- sf::st_intersection(census2019_sf_bg, census1940_sf)

# The intersected data is mapped here.
bg2019_census1940_overlap %>%
  ggplot(aes(fill = NA, alpha = 0)) + 
  geom_sf(color = NA, alpha = 0) +   
  geom_sf(data = bg2019_census1940_overlap, color = "blue", fill = "blue", alpha = 0.5) +
  geom_sf(data = bg2019_census1940_overlap$geometry[453], color = "black", fill = "black" )+
  geom_sf(data = census2019_sf_bg, color = "yellow", fill = NA, alpha = 0)

# 2) Determine what percentage of the 1940 census the intersections make up. 
bg2019_census1940_overlap$percentage <- as.numeric(st_area(bg2019_census1940_overlap)) /
  bg2019_census1940_overlap$area_1940

bg2019_census1940_overlap$percentage_2019 <- as.numeric(st_area(bg2019_census1940_overlap)) / 
  as.numeric(st_area(census2019_sf_bg[match(bg2019_census1940_overlap$GEOID20,census2019_sf_bg$GEOID20), ]))

bg_overlap <- bg2019_census1940_overlap[0,]
bg_overlap <- subset(bg_overlap, select = -c( GISJOIN,AREANAME, area_1940, percentage_2019))
bg_overlap[(nrow(bg_overlap) + 1):(nrow(bg_overlap) + 578), ] <- NA
bg_overlap$GEOID20 <- census2019_sf_bg$GEOID20

bg_overlap$white_pop <- 0
bg_overlap$nonwhite_pop <- 0
bg_overlap$native_white_born_pop <- 0
bg_overlap$Black_pop <- 0
bg_overlap$person_per_occupied_dwelling_unit <- 0
bg_overlap$Median_Home_Value <- 0
bg_overlap$Radio_Ownership <- 0
bg_overlap$TotHighSchoolEdu <- 0
bg_overlap$Tot_Pop <- 0
bg_overlap$Tot_Occupied_Dwelling_Units <- 0
bg_overlap$Tot_Dwelling_Units <- 0
bg_overlap$Median_Gross_Monthly_Rent <- 0
bg_overlap$Tot_Dwelling_Units_Needing_Repairs <- 0
bg_overlap$Employed <- 0
bg_overlap$Foreign_Born_White_Pop <- 0
bg_overlap$geometry <- census2019_sf_bg$geometry
bg_overlap$percentage <- 0

for(i in 1:nrow(bg2019_census1940_overlap)){
  if(bg2019_census1940_overlap$GEOID20[i] %in% bg_overlap$GEOID20){
    val <- which(bg_overlap$GEOID20 == bg2019_census1940_overlap$GEOID20[i])
    percent <- as.numeric(bg2019_census1940_overlap$percentage[i]) 
    bg_overlap$white_pop[val] <- bg_overlap$white_pop[val] + bg2019_census1940_overlap$white_pop[i] * percent
    bg_overlap$nonwhite_pop[val] <- bg_overlap$nonwhite_pop[val] + bg2019_census1940_overlap$nonwhite_pop[i] * percent
    bg_overlap$native_white_born_pop[val] <- bg_overlap$native_white_born_pop[val] + bg2019_census1940_overlap$native_white_born_pop[i] * percent
    bg_overlap$Black_pop[val] <- bg_overlap$Black_pop[val] + bg2019_census1940_overlap$Black_pop[i] * percent
    bg_overlap$Radio_Ownership[val] <- bg_overlap$Radio_Ownership[val] + bg2019_census1940_overlap$Radio_Ownership[i] * percent
    bg_overlap$TotHighSchoolEdu[val] <- bg_overlap$TotHighSchoolEdu[val] + bg2019_census1940_overlap$TotHighSchoolEdu[i] * percent
    bg_overlap$Tot_Pop[val] <- bg_overlap$Tot_Pop[val] + bg2019_census1940_overlap$Tot_Pop[i] * percent
    bg_overlap$Tot_Occupied_Dwelling_Units[val] <- as.numeric(bg_overlap$Tot_Occupied_Dwelling_Units[val]) + as.numeric(bg2019_census1940_overlap$Tot_Occupied_Dwelling_Units[i]) * percent
    bg_overlap$Tot_Dwelling_Units[val] <- as.numeric(bg_overlap$Tot_Dwelling_Units[val]) + as.numeric(bg2019_census1940_overlap$Tot_Dwelling_Units[i]) * percent
    bg_overlap$Employed[val] <- as.numeric(bg_overlap$Employed[val]) + as.numeric(bg2019_census1940_overlap$Employed[i]) * percent
    bg_overlap$Foreign_Born_White_Pop[val] <- as.numeric(bg_overlap$Foreign_Born_White_Pop[val]) + as.numeric(bg2019_census1940_overlap$Foreign_Born_White_Pop[i]) * percent
    bg_overlap$Tot_Dwelling_Units_Needing_Repairs[val] <- bg_overlap$Tot_Dwelling_Units_Needing_Repairs[val] + bg2019_census1940_overlap$Tot_Dwelling_Units_Needing_Repairs[i] * percent
    
    bg_overlap$Median_Home_Value[val] <- bg_overlap$Median_Home_Value[val] + bg2019_census1940_overlap$Median_Home_Value[i] * bg2019_census1940_overlap$percentage_2019[i]
    bg_overlap$Median_Gross_Monthly_Rent[val] <- bg_overlap$Median_Gross_Monthly_Rent[val] + bg2019_census1940_overlap$Median_Gross_Monthly_Rent[i] * bg2019_census1940_overlap$percentage_2019[i]
    bg_overlap$person_per_occupied_dwelling_unit[val] <- bg_overlap$person_per_occupied_dwelling_unit[val] +  bg2019_census1940_overlap$person_per_occupied_dwelling_unit[i] * bg2019_census1940_overlap$percentage_2019[i]
    
    bg_overlap$percentage[val] <- as.numeric(bg_overlap$percentage[val]) + as.numeric(bg2019_census1940_overlap$percentage_2019[i])
  }
}

summary(bg_overlap$percentage)

bg_overlap_prop <- subset(bg_overlap, select = c(GEOID20, geometry))

# calculate the percentages
bg_overlap_prop$prop_non_white <- bg_overlap$nonwhite_pop/ bg_overlap$Tot_Pop
bg_overlap_prop$prop_black <- bg_overlap$Black_pop/ bg_overlap$Tot_Pop
bg_overlap_prop$prop_foreign_born_white <- bg_overlap$Foreign_Born_White_Pop/ bg_overlap$Tot_Pop
bg_overlap_prop$prop_employed <- bg_overlap$Employed/ bg_overlap$Tot_Pop
bg_overlap_prop$prop_high_school <- bg_overlap$TotHighSchoolEdu/ bg_overlap$Tot_Pop
bg_overlap_prop$prop_homes_major_repairs <- bg_overlap$Tot_Dwelling_Units_Needing_Repairs/ bg_overlap$Tot_Dwelling_Units
bg_overlap_prop$prop_homes_radios <- bg_overlap$Radio_Ownership/ bg_overlap$Tot_Occupied_Dwelling_Units
bg_overlap_prop$people_per_unit <- bg_overlap$person_per_occupied_dwelling_unit
bg_overlap_prop$median_home_value <- bg_overlap$Median_Home_Value
bg_overlap_prop$Tot_Pop <- bg_overlap$Tot_Pop/ st_area(bg_overlap$geometry)

names(bg_overlap_prop)[names(bg_overlap_prop) == "Tot_Pop"] <- "population_density_1940"
bg_overlap_prop$Tot_Pop <- bg_overlap$Tot_Pop

# 3) Prepare the data set with the community severance index and HOLC grade to be 
  #joined to the 1940 census data
HOLC_CSI <- subset(index_join, select = c(GEOID20, geometry, Com_Severance_Index, HOLC_grade))

# 4) Joins the HOLC_CSI data set with the 1940 census data set.
census1940_HOLC_CSI <- dplyr::left_join(HOLC_CSI, sf::st_drop_geometry(bg_overlap_prop), by = "GEOID20")
census1940_HOLC_CSI$population_density_1940 <- as.numeric(census1940_HOLC_CSI$population_density_1940)

# 5) Saves the the data in the final data folder.
saveRDS(census1940_HOLC_CSI, paste0(main_folder, generated.data.folder, "HOLC.CSI.1940Census_dta_us.rds"))

rm(spatial_context, sf_census_gis, sf_block_groups, rrmc_results,rrmc_grid, pcp_outs)
rm(census_dta,census_gis, sf_census_dta, config, built_social_block_comm_sev_m)
rm(cng_comm_sev_vars, cng)
rm(census2019_sf_prop)
rm(bg2019_census1940_overlap)
rm(HOLC_CSI, bg_no_overlap_2019ids, census2019_sf_bg, index_join, bg_overlap)


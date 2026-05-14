#Making MAPS national wide study districts
library(sf)
library(ggplot2)
#library(incursion)
library(ggmap)
library(dplyr)
library(readr)
library(ggspatial)
library(ggmapcn)
library(ggthemes)
#remotes::install_github("mstevenson888/incursion", build_vignettes = TRUE)
setwd("C:\\TEMP")
getwd()
list.files()


national_data<-read_csv("C:\\TEMP\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_2.csv")
national_data

#### Convert the CSV files of our GPS farm location to the sf object (Missing data were imputed in this new file)
national_data_sf <- st_as_sf(national_data, coords = c("Long", "Lat"), crs = 4326)  # WGS 84  # Convert to sf object
national_data_sf


# All shape files
#country.sf<-st_read(dsn = getwd(), layer = "npl_admn_ad0_py_s0_depofsurvey_pp_country")
#province.sf <- st_read(dsn = getwd(), layer = "npl_admn_ad1_ln_s0_depofsurvey_pp_province")
#district.sf <- st_read(dsn = getwd(), layer = "npl_admn_ad2_ln_s0_depofsurvey_pp_district")
#local_level.sf<-st_read(dsn=getwd(), layer = "npl_admn_ad3_ln_s0_depofsurvey_pp_municipality")
#study_sites.sf<-st_read(dsn=getwd(),layer= "Nepal_AMR_study_district_map_1")

## New maps shape files 
country.sf<-st_read(dsn = getwd(), layer = "hermes_NPL_new_wgs_0")
province.sf <- st_read(dsn = getwd(), layer = "hermes_NPL_new_wgs_1")
district.sf <- st_read(dsn = getwd(), layer = "hermes_NPL_new_wgs_2")
local_level.sf<-st_read(dsn=getwd(), layer = "hermes_NPL_new_wgs_3")
study_sites.sf<-st_read(dsn=getwd(),layer= "Nepal_AMR_study_district_map_1")
library(ggplot2)
library(sf)
#library(incursion)
library(ggspatial)
library(cowplot)
# make variable factor 

# Ensure Study_dist is a factor
study_sites.sf$Study_dist <- as.factor(study_sites.sf$Study_dist)


## Asisigning the name of districts on map (ADDED 20 March 2025)

# Create a new column for district labels (1 to 20)
study_sites.sf<- study_sites.sf %>%
  mutate(District_Label = case_when(
    DISTRICT == "Jhapa" ~ 1,
    DISTRICT == "Morang" ~ 2,
    DISTRICT == "Sunsari" ~ 3,
    DISTRICT == "Dhanusha" ~ 4,
    DISTRICT == "Mahottari" ~ 5,
    DISTRICT == "Bhaktapur" ~ 6,
    DISTRICT == "Chitawan" ~ 7,
    DISTRICT == "Kathmandu" ~ 8,
    DISTRICT == "Lalitpur" ~ 9,
    DISTRICT == "Nuwakot" ~ 10,
    DISTRICT == "Kaski" ~ 11,
    DISTRICT == "Rupandehi" ~ 12,
    DISTRICT == "Surkhet" ~ 13,
    DISTRICT == "Kailali" ~ 14,
    DISTRICT == "Kanchanpur" ~ 15,
    TRUE ~ NA_real_  # Assign NA to districts not listed
  ))
str(study_sites.sf$District_Label)

# Filter out rows with NA in District_Label
study_sites.sf <- study_sites.sf %>%
  filter(!is.na(District_Label))
study_sites.sf


# Create a mapping of District_Label to district names
district_labels <- c(
  "1" = "1 - Jhapa",
  "2" = "2 - Morang",
  "3" = "3 - Sunsari",
  "4" = "4 - Dhanusha",
  "5" = "5 - Mahottari",
  "6" = "6 - Bhaktapur",
  "7" = "7 - Chitawan",
  "8" = "8 - Kathmandu",
  "9" = "9 - Lalitpur",
  "10" = "10 - Nuwakot",
  "11" = "11 - Kaski",
  "12" = "12 - Rupandehi",
  "13" = "13 - Surkhet",
  "14" = "14 - Kailali",
  "15" = "15 - Kanchanpur"
)



#### adding names of province to the maps 

# Assuming province.sf has a column 'Province_Name' for the names of the provinces
library(dplyr)

# Create a new column for PR_Name based on the existing PR_NAME
province.sf <- province.sf %>%
  mutate(Province_name = case_when(
    PR_NAME == "Province No 1" ~ "Koshi",
    PR_NAME == "Province No 2" ~ "Madesh",
    PR_NAME == "Bagmati Pradesh" ~ "Bagmati",
    PR_NAME == "Gandaki Pradesh" ~ "Gandaki",
    PR_NAME == "Province No 5" ~ "Lumbini",
    PR_NAME == "Karnali Pradesh" ~ "Karnali",
    PR_NAME == "Sudurpashchim Pradesh" ~ "Farwestern",
    TRUE ~ PR_NAME  # Keep the original name if no match
  ))
province.sf
# Check the updated data frame
print(province.sf)
# Calculate centroids for province labels
province_centroids <- province.sf %>%
  st_centroid() %>%
  mutate(new_label = Province_name)  # Assuming 'Province_Name' is the column with name # Adjust this value as needed


#3#

plot2a <- ggplot() +
  #geom_sf(data = province.sf,fill = "NA", color = "black", size = 1.2) +  # Fill province layer
  geom_sf(data = study_sites.sf, aes(fill = as.factor(District_Label)), color = "grey", size = 0.5, alpha = 0.7) +  # Fill study sites based on District_Label
  geom_sf(data = province.sf,fill = "NA", color = "black", size = 0.5) +
  geom_sf_text(data = province_centroids, aes(label = new_label), size = 4, color = "black", na.rm = TRUE) +  # Add province names as labels
  geom_sf_text(data = study_sites.sf, aes(label = District_Label), size = 4, color = "black", na.rm = TRUE) +  # Add district numbers as labels
  scale_fill_manual(values = c("1" = "grey", "2" = "grey", "3" = "grey", "4" = "lightblue", "5" = "lightblue", 
                               "6" = "lightseagreen", "7" = "lightseagreen", "8" = "lightseagreen", "9" = "lightseagreen", 
                               "10" = "lightseagreen", "11" = "lightsalmon", "12" = "lightsteelblue", 
                               "13" = "lightpink", "14" = "lightgreen", "15" = "lightgreen"), 
                    labels = district_labels,  # Use the mapping for labels
                    na.value = "lightgrey",   # Specify color for NA values
                    na.translate=FALSE) +
  theme_tufte() +
  labs(x = "Easting (km)",
       y = "Northing (km)",
       fill = "Study districts") +  # Add legend title
  theme(legend.position = c(0.9,1),  # Position legend at the top left
        legend.justification = c("right", "top"),  # Justify the legend to the left and top
        legend.text = element_text(size = 8),  # Set the size of the legend text
        legend.title = element_text(size = 12)) + # Set the size of the legend title
  annotation_scale(location = "bl",  # Position the scale bar in the bottom left
                   width_hint = 0.2)  # Adjust the width of the scale bar

# Print the plot
print(plot2a)



print(plot3a)
########################################## Removing the legends as the map looks busy 

plot4a <- ggplot() +
  geom_sf(data = study_sites.sf, aes(fill = as.factor(District_Label)), color = "grey", size = 0.5, alpha = 0.7) +  # Fill study sites based on District_Label
  geom_sf(data = province.sf, fill = "NA", color = "black", size = 0.5) +
  geom_sf_text(data = province_centroids, aes(label = new_label), size = 4, color = "black", na.rm = TRUE) +  # Add province names as labels
  geom_sf_text(data = study_sites.sf %>% filter(!District_Label %in% c("6", "8", "9")),  # Exclude labels for 6, 8, and 9
               aes(label = District_Label), size = 4, color = "black", na.rm = TRUE) +  # Add district numbers as labels
  scale_fill_manual(values = c("1" = "grey", "2" = "grey", "3" = "grey", "4" = "lightblue", "5" = "lightblue", 
                               "6" = "lightseagreen", "7" = "lightseagreen", "8" = "lightseagreen", "9" = "lightseagreen", 
                               "10" = "lightseagreen", "11" = "lightsalmon", "12" = "lightsteelblue", 
                               "13" = "lightpink", "14" = "lightgreen", "15" = "lightgreen"), 
                    na.value = "lightgrey",   # Specify color for NA values
                    na.translate = FALSE) +
  theme_tufte() +
  theme(
    legend.position = "none",
    axis.title.x = element_blank(),  # Remove default "x" title
    axis.title.y = element_blank(),  # Remove default "y" title
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  annotation_scale(location = "bl", width_hint = 0.2) +
  # annotation_north_arrow(location = "tr", which_north = "true",
  #                        pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
  #                        style = north_arrow_fancy_orienteering) +
  coord_sf(crs = st_crs(4326)) # ma



# Print the plot
print(plot4a)

## more fetures
## Adding inset map on top 


library(sf)
library(ggplot2)
library(cowplot)

# Read the shapefile
study_sites.sf <- st_read(dsn = getwd(), layer = "Nepal_AMR_study_district_map_1")

# Filter for the specific districts
inset_data <- study_sites.sf %>%
  filter(DISTRICT %in% c("Kathmandu", "Bhaktapur", "Lalitpur")) %>%
  mutate(DISTRICT_LABEL = case_when(
    DISTRICT == "Kathmandu" ~ "8",
    DISTRICT == "Bhaktapur" ~ "6",
    DISTRICT == "Lalitpur" ~ "9",
    TRUE ~ DISTRICT  # Keep original name if not matched
  ))

# Create the inset map
#inset_map <- ggplot(data = inset_data) +
# geom_sf(fill = "lightseagreen", color = "black", size=0.1) +
#theme_void() 


# Calculate centroids for the inset labels
inset_data_centroids <- st_centroid(inset_data)

#
# Create the inset map with district labels
inset_map <- ggplot(data = inset_data) +
  geom_sf(fill = "lightseagreen", color = "black", size = 0.1) +
  geom_text(data = inset_data_centroids, aes(label = DISTRICT, 
                                             x = st_coordinates(geometry)[,1], 
                                             y = st_coordinates(geometry)[,2]), 
            size = 4, color = "black") +  # Adjust size and color as needed
  theme_void()
inset_map
# Create the inset map with just by number labels (OPTIONAL)
inset_map <- ggplot(data = inset_data) +
  geom_sf(fill = "lightseagreen", color = "black", size = 0.1) +
  geom_text(data = inset_data_centroids, aes(label = DISTRICT_LABEL , 
                                             x = st_coordinates(geometry)[,1], 
                                             y = st_coordinates(geometry)[,2]), 
            size = 4, color = "black") +  # Adjust size and color as needed
  theme_void() 
inset_map


# Combine the maps
combined_map <- ggdraw() +
  draw_plot(plot4a) +
  draw_plot(inset_map, x = 0.65, y = 0.6, width = 0.25, height = 0.18)  # Adjust position and size
print(combined_map)

# Add an arrow pointing to the inset map
library(grid)
combined_map <- combined_map + 
  annotation_custom(
    grob = linesGrob(
      x = unit(c(0.65, 0.75), "npc"),  # Starting and ending x coordinates
      y = unit(c(0.4, 0.7), "npc"),  # Starting and ending y coordinates
      gp = gpar(col = "black", lwd = 1.5)  # Line color and width
    )
  )
combined_map
# Save the combined map
#ggsave(filename = "inset_map_nepal_final_20072025.jpg", plot = combined_map, width = 14, height = 8, dpi = 300)
ggsave(filename = "inset_map_nepal_final_12122025.tiff", plot = combined_map, width = 14, height = 8, dpi = 300)

# Save the plot to a file
ggsave("study_districts_map.jpg", plot = plot1a, width = 12, height = 8, dpi = 300)

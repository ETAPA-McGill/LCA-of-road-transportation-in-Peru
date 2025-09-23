################################################################################
# This code allows you to split large (over X meters) lines (road segments) into 
# smaller road segments within a specific area. A shapefile folder of the  
# desired area is required (which can be obtained from Open Street Map). If 
# residential road segments are included in the area of study, they should be
# added in this code. 

################################################################################


################################################################################

# Setting up.

################################################################################

# Installing and loading required packages. 
install.packages("sf")
install.packages("dplyr")
install.packages("units")
library(sf)
library(dplyr)
library(units)

# Cleaning the environment.
rm(list=ls())

# Setting the working directory to the location of the shapefile.
setwd("C:/location of your shapefile folder")


################################################################################

# Initiating the map.

################################################################################

# Loading the shapefile. 
Shapefile_Map <- st_read("Name_of_your_shapefile_folder/shape/roads.shp")  

# Filtering the different road types.
Primary_roads <- Shapefile_Map[Shapefile_Map$type %in% c("primary", "primary_link"), ]
Secondary_roads <- Shapefile_Map[Shapefile_Map$type %in% c("secondary", "secondary_link"), ]
Tertiary_roads <- Shapefile_Map[Shapefile_Map$type %in% c("tertiary", "tertiary_link"), ]
Motorway <- Shapefile_Map[Shapefile_Map$type %in% c("motorway", "motorway_link"), ]

# Residential roads can be included if included in the area of study. If included, add "Residential_roads" in the "Combined_roads".
Residential_roads <- Shapefile_Map[Shapefile_Map$type %in% c("residential", "residential_link"), ]

# Combining the different road types into a single road network for intersection detection. 
Combined_roads <- rbind(Primary_roads, Secondary_roads, Tertiary_roads, Motorway)


################################################################################

# Preparing for the splitting of road segments.

################################################################################

# Converting the combined roads to an sf object.
Combined_roads_sf <- st_as_sf(Combined_roads)

# Calculating the length of each road segment.
Combined_roads_sf$length_m <- st_length(Combined_roads_sf$geometry)

# Defining a threshold length in meters (500 meters) for the split. 
# A smaller threshold can be defined, but is more computationally intensive.
threshold_length <- set_units(500, "m") # Modify based on the desired threshold.

# Setting the UTM zone. 
utm_crs <- 32618  # Replace with the appropriate UTM zone for your location


################################################################################

# Splitting the road segments over 500 meters in two new segments. 
# This part of the code can be run multiple times until no road segments are 
# above the desired threshold. If the code is to be run mutliple times, a new 
# "updated_data" and "new_data" list must be initialized for each iteration.

################################################################################

# Initializing empty lists to store the updated and new road segments.
updated_data <- list()
new_data <- list()


# Looping through each observation in the dataset and splitting.
for (i in 1:nrow(Combined_roads_sf)) {
  
  # Extracting the geometry and length for the current observation.
  geom <- Combined_roads_sf$geometry[i]
  len <- Combined_roads_sf$length_m[i]
  
  # Converting the length to numeric for comparison.
  len_numeric <- as.numeric(len)
  threshold_numeric <- as.numeric(threshold_length)
  
  # Printing the current observation processed for tracking.
  print(paste("Processing observation", i, "with length", len_numeric))
  
  # Checking if the length is greater than or equal to the threshold.
  if (len_numeric >= threshold_numeric) {
    
    # Reprojecting the geometry to UTM for accurate distance calculations.
    geom_projected <- st_transform(geom, utm_crs)
    
    # Getting the individual points along the LINESTRING.
    geom_points <- st_cast(geom_projected, "POINT")
    
    # Extracting coordinates as matrix.
    coords <- st_coordinates(geom_points)
    
    # Computing the cumulative distances between the points along the line.
    distances <- st_distance(geom_points[-1, ], geom_points[-length(geom_points), ], by_element = TRUE)
    cumulative_distance <- c(0, cumsum(as.numeric(distances)))
    
    # Finding the midpoint index (where cumulative distance exceeds half of the length).
    mid_length <- len_numeric / 2
    mid_index <- which(cumulative_distance >= mid_length)[1]
    
    # Ensuring mid_index is valid and within range, and split the line if it is.
    if (!is.na(mid_index) && mid_index > 0 && mid_index < nrow(coords)) {
      
      # Splitting the LINESTRING into two parts.
      first_half_coords <- coords[1:mid_index, , drop = FALSE]
      second_half_coords <- coords[(mid_index):nrow(coords), , drop = FALSE]
      
      # Converting coordinates back to LINESTRING.
      first_half <- st_linestring(first_half_coords)
      second_half <- st_linestring(second_half_coords)
      
      # Reprojecting back to the original CRS.
      first_half <- st_transform(st_sfc(first_half, crs = utm_crs), st_crs(geom))
      second_half <- st_transform(st_sfc(second_half, crs = utm_crs), st_crs(geom))
      
      # Calculating the lengths of both halves.
      first_half_length <- as.numeric(st_length(first_half))
      second_half_length <- as.numeric(st_length(second_half))
      
      # Printing the length of the two new road segments for tracking. 
      print(paste("First half length:", first_half_length, "meters"))
      print(paste("Second half length:", second_half_length, "meters"))
      
      # Updating the original observation with the first half geometry.
      updated_observation <- Combined_roads_sf[i, ]
      updated_observation$geometry <- st_geometry(first_half)
      updated_observation$length_m <- first_half_length
      
      # Creating a new observation for the second half.
      new_observation <- Combined_roads_sf[i, ]
      new_observation$geometry <- st_geometry(second_half)
      new_observation$length_m <- second_half_length
      
      # Adding the updated and new observations to their respective lists.
      updated_data[[length(updated_data) + 1]] <- updated_observation
      new_data[[length(new_data) + 1]] <- new_observation
    } else {
      print(paste("Skipping observation", i, "due to invalid midpoint index."))
    }
  } else {
    # If length is less than the threshold, just keep the original observation
    updated_data[[length(updated_data) + 1]] <- Combined_roads_sf[i, ]
  }
}

# Combining the updated_data and new_data into a final dataset of road segments within the area of study.
final_data <- do.call(rbind, c(updated_data, new_data))

# Saving the final dataset of road segments within the area of study to a shapefile.
st_write(final_data, "Road_segments.shp")  






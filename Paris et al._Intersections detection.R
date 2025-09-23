################################################################################
# This code allows you to detect intersections of motorways and primary, 
# secondary, and tertiary road segments within a specific area. A shapefile 
# folder of the desired area is required (which can be obtained from Open Street
# Map). If large computing power is available, residential road segments can 
# also be included in the detection.
################################################################################


################################################################################

# Setting up.

################################################################################

# Installing and loading required packages. 
install.packages("sf")
install.packages("tmap")
install.packages("dplyr")
install.packages("geosphere")
library(sf)
library(tmap)
library(dplyr)
library(geosphere)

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

# Residential roads can be included if sufficient computing power is available. If included, add "Residential_roads" in the "Combined_roads".
Residential_roads <- Shapefile_Map[Shapefile_Map$type %in% c("residential", "residential_link"), ]

# Combining the different road types into a single road network for intersection detection. 
Combined_roads <- rbind(Primary_roads, Secondary_roads, Tertiary_roads, Motorway)


################################################################################

# Detecting intersections within the road network and storing in a data frame.

################################################################################

# Creating an empty data frame to store intersections.
intersections <- data.frame()

# Detecting intersections.
for (i in 1:(nrow(Combined_roads) - 1)) {
  # Starting a timer to track computing time.
  start_time <- Sys.time()
  
  for (j in (i + 1):nrow(Combined_roads)) {
    intersection <- st_intersection(Combined_roads[i, ], Combined_roads[j, ])
    if (nrow(intersection) > 0) {
      intersections <- rbind(intersections, data.frame(id1 = i, id2 = j, geom = intersection$geometry))
    }
  }
  
  # Displaying the timer information for tracking.
  end_time <- Sys.time()
  time_taken <- end_time - start_time
  cat(sprintf("Processed row %d in %f seconds\n", i, as.numeric(time_taken, units = "secs")))
}


################################################################################

# Formatting intersections and saving coordinates.

################################################################################

# Converting intersections to sf object and extracting coordinates.
if (nrow(intersections) > 0) {
  intersections_sf <- st_as_sf(intersections, crs = st_crs(Combined_roads))
  coords <- st_coordinates(st_centroid(intersections_sf))
  
  # Initiating a function to convert "decimal degrees" to "degrees, minutes, seconds". 
  convert_to_dms <- function(coord, is_lat = TRUE) {
    degrees <- floor(abs(coord))
    minutes <- floor((abs(coord) - degrees) * 60)
    seconds <- ((abs(coord) - degrees) * 60 - minutes) * 60
    direction <- ifelse(is_lat, ifelse(coord >= 0, "N", "S"), ifelse(coord >= 0, "E", "W"))
    return(sprintf("%02d°%02d'%04.1f\"%s", degrees, minutes, seconds, direction))
  }
  
  # Convert coordinates to DMS format.
  intersections_sf$latitude <- sapply(coords[, "Y"], convert_to_dms, is_lat = TRUE)
  intersections_sf$longitude <- sapply(coords[, "X"], convert_to_dms, is_lat = FALSE)
  
  # Renaming and reordering columns in the intersections data frame.
  intersections_sf <- intersections_sf %>%
    mutate(Y_coordinate = coords[, "Y"],
           X_coordinate = coords[, "X"]) %>%
    select(id1, id2, Y_coordinate, X_coordinate, geometry, latitude, longitude)
  
  # Converting coordinates to numeric. 
  intersections_sf$Y_coordinate <- as.numeric(gsub("[^0-9.-]", "", intersections_sf$Y_coordinate))
  intersections_sf$X_coordinate <- as.numeric(gsub("[^0-9.-]", "", intersections_sf$X_coordinate))
  
  # Saving the intersections to a CSV file.
  write.csv(intersections_sf, "Detected_intersections.csv", row.names = FALSE)
} else {
  intersections_sf <- NULL
  print("No intersections found")
}


################################################################################ 

#Removing any overlapping intersections (intersections which have a distance 
# less than <20 meters). 

################################################################################

# Initializing the minimum distance between 2 intersections.
Min_distance <- 20 # Modify based on the desired minimum distance.

# Initiating a function to calculate the Haversine distance between 2 intersections.
calculate_distance <- function(lat1, lon1, lat2, lon2) {
  dist <- distHaversine(c(lon1, lat1), c(lon2, lat2))
  return(dist)
}

# Creating a matrix to store distances between intersections (n x n).
n <- nrow(intersections_sf)
dist_matrix <- matrix(NA, n, n)

# Calculating the distance between intersections (n x n).
for (i in 1:(n - 1)) {
  for (j in (i + 1):n) {
    dist_matrix[i, j] <- calculate_distance(
      intersections_sf$Y_coordinate[i], intersections_sf$X_coordinate[i],
      intersections_sf$Y_coordinate[j], intersections_sf$X_coordinate[j]
    )
  }
}

# Creating a vector to keep track of which intersections to remove.
to_remove <- rep(FALSE, n)

# Identifying intersections that are less than 20 meters apart for removal.
for (i in 1:(n - 1)) {
  for (j in (i + 1):n) {
    if (!is.na(dist_matrix[i, j]) && dist_matrix[i, j] < Min_distance) {
      to_remove[j] <- TRUE
    }
  }
}

# Filtering out overlapping intersections.
filtered_intersections <- intersections_sf[!to_remove, ]

# Saving the coordinates of filtered intersections to a CSV file.
write.csv(filtered_intersections, "Filtered_intersections.csv", row.names = FALSE)

# Converting filtered intersections to a sf object.
filtered_intersections_sf <- st_as_sf(filtered_intersections, coords = c("X_coordinate", "Y_coordinate"), crs = 4326)


################################################################################

# Plotting a map of the road network and filtered intersections.

################################################################################

# Displaying a map of the area with the different road types and detected intersections.
# Adding residential roads as thin green lines.
tm_shape(Residential_roads) +
  tm_lines(lwd = 0.05, col = "green") +
  # Adding tertiary roads as thin blue lines.
  tm_shape(Tertiary_roads) +
  tm_lines(lwd = 0.1, col = "blue") +
  # Adding secondary roads as black lines.
  tm_shape(Secondary_roads) +
  tm_lines(lwd = 0.5, col = "black") +
  # Adding primary roads as red lines.
  tm_shape(Primary_roads) +
  tm_lines(lwd = 1, col = 'red', alpha = 0.3) +
  # Adding motorways as thick red lines.
  tm_shape(Motorway) +
  tm_lines(lwd = 3, col = 'red', alpha = 0.3) +
  # Adding intersections as red dots.
  tm_shape(filtered_intersections_sf) +
  tm_dots(col = 'red', size = 0.1)
  


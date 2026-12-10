library(tidyverse)
library(sf)

#define path to gnss data
path = "data/waypoints_all.gpkg"

#view layers in file
st_layers(path)

#load gnss data
pts = st_read(path)              

#make single column with both latitude and longitude
pts = pts |>
  mutate(lat_lon = paste0(lat,', ',lon))

#get number of waypoints for each lat/lon, filter to only include those with >1 waypoint
dup_pts = pts |>
  st_drop_geometry() |>
  group_by(lat_lon) |>
  summarise(number_of_waypoints = n()) |>
  filter(n > 1)

#make comma-delimited string of waypoint ids for each lat/lon, add to dataframe
waypoint_vects = sapply(dup_pts$lat_lon, function(ll){
  pts_filt = pts |> filter(lat_lon == ll)
  pts_vect = pts_filt$name |> paste(collapse = ', ')
})

dup_pts$waypoints = waypoint_vects

#view dataframe of duplicate waypoints
view(dup_pts)

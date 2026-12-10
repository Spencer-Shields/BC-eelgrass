library(tidyverse)
library(googledrive)
library(sf)
library(pbapply)

#get access to google drive
drive_auth()

#get tibble of raw gpx files within google drive
raw_tbl = drive_ls(path = '~/Data/gps/raw')

#load each gpx file as a list of sf objects
sf_l = pblapply(1:nrow(raw_tbl), function(i){
  
  id = raw_tbl$id[i]
  
  #make temporary file
  tmp = tempfile(fileext = '.gpx')
  on.exit(unlink(tmp))
  
  #download data to temporary file
  drive_download(as_id(id), path = tmp, overwrite = T)
  
  lyrs = st_layers(tmp)
  
  feat = st_read(tmp, layer = 'waypoints', quiet = T)
  return(feat)
})

#The purpose of this code is to combine the raw gpx files of waypoints collected by our garmin devices
#into a single master list of waypoints.

#combine sf objects into single sf object
waypoints_all = bind_rows(sf_l)

#drop columns which only contain NA values
na_cols = waypoints_all |> 
  st_drop_geometry() |> 
  select(where(~ all(is.na(.x)))) |>
  names()

waypoints_all = waypoints_all[, !(names(waypoints_all) %in% c(na_cols, 'ele'))] #also drop elevation column since this data is whack and the elevation is always sea level

#export geopackage (to visualize points)
tmp = tempfile(fileext = '.gpkg')
st_write(waypoints_all, tmp, quiet=T)
drive_upload(tmp, path = '~/Data/gps/', name = 'waypoints_all.gpkg', overwrite=T)
unlink(tmp)

#export csv (for manually entering and cleaning data based on field notes)
coords = st_coordinates(waypoints_all)

waypoints_all_df = waypoints_all |> 
  st_drop_geometry() |>
  mutate(lat = coords[,'Y'],
         lon = coords[,'X'])

tmp = tempfile(fileext = '.csv')
st_write(waypoints_all_df, tmp, quiet=T)
drive_upload(tmp, path = '~/Data/gps/', name = 'waypoints_all_fieldnotes_xy.csv', overwrite=F)
unlink(tmp)

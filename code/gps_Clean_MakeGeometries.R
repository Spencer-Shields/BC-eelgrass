library(googlesheets4)
library(googledrive)
library(tidyverse)
library(sf)

#authorization to load waypoint data from google drive
message('Login to Expedition Eelgrass Google account to access data.')
gs4_auth(email = FALSE, cache = FALSE,
         scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")

#run all
{
  #load raw waypoint data
  points_raw = read_sheet('https://docs.google.com/spreadsheets/d/1bg0wUEXLWRgA_5rozBZW0z4arPuqMvHS48fLgZDoeuE/edit?gid=1618228365#gid=1618228365',
                          sheet = 'waypoints_all_fieldnotes')
  
  #---- filtering and cleaning ----
  #filter out points flagged as invalid
  points_raw_filt = points_raw |> 
    filter(is.na(additional_note)|!str_detect(additional_note, 'ignore'),
           !str_detect(field_notes,'ignore'))
  
  #reformat dates, filter out points that fall outside date range
  points_raw_filt <- points_raw_filt |>
    mutate(date_time = ymd_hms(date_time, tz = "UTC")) |>
    mutate(date_time_Pacific = ymd_hms(date_time) - hours(7)) |>
    filter(
      date_time_Pacific >= ymd("2026-05-31"),
      date_time_Pacific < ymd("2026-09-09")
    )
  
  #reformat feature_id and name columns (since they currently contain lists for some reason)
  
  points_raw_filt = points_raw_filt |>
    mutate(feature_id = unlist(feature_id),
           name = unlist(name))
  
  
  #drop unnecessary columns
  cols_to_drop = c('date_time', 'date', 'HIDE_time_string', 'time_corrected', 'cmt', 'desc', 'sym')
  
  points_raw_filt = points_raw_filt |>
    select(-all_of(cols_to_drop))
  
  #make missing geometry_to_make values "Point"
  points_raw_filt = points_raw_filt |> 
    mutate(geometry_to_make = ifelse(is.na(geometry_to_make), 'Point', geometry_to_make))
  
  #make missing Recipient values "Unrestricted"
  points_raw_filt = points_raw_filt |>
    mutate(Recipient = ifelse(is.na(Recipient), 'Unrestricted', Recipient))
  
  #make missing EG_presence values "N"
  points_raw_filt = points_raw_filt |>
    mutate(EG_presence = ifelse(is.na(EG_presence), 'N', EG_presence))
  
  #---- make new geometries ----
  
  # 1. Convert to sf points (WGS84), sorted by time within each feature
  pts <- points_raw_filt |>
    filter(!is.na(lat), !is.na(lon)) |>
    arrange(feature_id, date_time_Pacific) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  
  # 2. Points: keep as-is
  points_sf <- pts |>
    filter(geometry_to_make == "Point")
  
  # 3. Lines: union points per feature_id (preserves row order), cast to LINESTRING
  lines_sf <- pts |>
    filter(geometry_to_make == "Line") |>
    group_by(feature_id) |>
    summarise(
      across(c(name, Recipient, EG_presence, additional_note, field_notes),
             ~ paste(unique(na.omit(.x)), collapse = "; ")),
      start_time = min(date_time_Pacific),
      end_time   = max(date_time_Pacific),
      n_points   = n(),
      geometry_to_make = first(geometry_to_make),
      do_union = FALSE        # keeps vertex order
    ) |>
    filter(n_points >= 2) |>
    mutate(geometry = st_cast(geometry, "LINESTRING"))
  
  # 4. Polygons: same, but close the ring
  polys_sf <- pts |>
    filter(geometry_to_make == "Polygon") |>
    group_by(feature_id) |>
    summarise(
      across(c(name, Recipient, EG_presence, additional_note, field_notes),
             ~ paste(unique(na.omit(.x)), collapse = "; ")),
      start_time = min(date_time_Pacific),
      end_time   = max(date_time_Pacific),
      n_points   = n(),
      geometry_to_make = first(geometry_to_make),
      do_union = FALSE
    ) |>
    filter(n_points >= 3) |>
    mutate(geometry = st_cast(geometry, "POLYGON"))
  
  
  #----save data, sort data into bins for recipients----
  
  #define function for saving data as a geopackage, with option to filter for different recipients
  write_gpkg = function(filename, filt = NA){
    
    to_drop = c("name", "Recipient", "geometry_to_make", "lat", "lon")
    
    if(!is.na(filt)){
      points_sf = points_sf |> 
        filter(Recipient == filt) |>
        select(feature_id, date_time_Pacific, EG_presence, field_notes, additional_note, name, geometry)
      lines_sf = lines_sf |> 
        filter(Recipient == filt) |>
        select(feature_id, start_time, end_time, EG_presence, field_notes, additional_note, name, geometry)
      polys_sf = polys_sf |> 
        filter(Recipient == filt) |>
        select(feature_id, start_time, end_time, EG_presence, field_notes, additional_note, name, geometry)
    }
    
    st_write(points_sf, filename, layer = 'points', delete_layer = T)
    st_write(lines_sf, filename, layer = 'lines', delete_layer = T)
    st_write(polys_sf, filename, layer = 'polygons', delete_layer = T)
  }
  
  #define google drive main directory
  drive_dir = 'Data/gps/'
  
  #save all data to Rproject/Github repo
  
  write_gpkg(filename = 'data/gps_cleaned_all.gpkg')
  
  #save geopackages to Google Drive
  
  tmp_gpkg = tempfile(fileext = '.gpkg')
  write_gpkg(tmp_gpkg)
  
  recips = c(unique(points_raw_filt$Recipient), NA)
  
  lapply(recips, function(recipient){
    
    #filter, save temporary file
    tmp_gpkg = tempfile(fileext = '.gpkg')
    write_gpkg(tmp_gpkg, filt = recipient)
    
    # find or create the destination folder
    if(is.na(recipient)){
      folder = drive_get(drive_dir)
      fname = 'all_spatial.gpkg'
    } else {
      folders = drive_ls(drive_dir, type = 'folder')
      folder = folders[folders$name == recipient, ]
      if(nrow(folder) == 0) folder = drive_mkdir(recipient, path = drive_dir)
      fname = paste0(gsub("'", "", recipient), '_spatial.gpkg')
    }
    
    #upload to google drive
    drive_upload(
      media = tmp_gpkg,
      path = folder,
      name = fname,
      overwrite = TRUE
    )
    
    
  })
  
  
  
}


library(tidyverse)


#----load trip schedule data from google sheets----


sheet_name = '0.4' #which sheet in the google sheet should be loaded?

library(googlesheets4)

gs4_auth(email = FALSE, cache = FALSE,
         scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")

schedule_df <- read_sheet(
  "https://docs.google.com/spreadsheets/d/1_uK-_hyLVkg2MFWS-8iTIfdCl7BAdpsPL8jZ5MvK_Eg/edit",
  sheet = sheet_name
)

schedule_df <- schedule_df |>
  mutate(
    Leg = sapply(Leg, \(x) if (is.null(x)) NA else as.character(x)),
    `Leg day` = sapply(`Leg day`, \(x) if (is.null(x)) NA else as.character(x))
  ) |>
  filter(!is.na(`End location`))

#----make schedule into sf object with points for stops/campsites----

library(sf)

schedule_sf <- schedule_df |>
  separate(`End lat lon`, into = c("End_lat", "End_lon"), sep = ", ", convert = TRUE, remove =F) |>
  st_as_sf(coords = c('End_lon', 'End_lat'), crs = 4326) |>
  mutate(Date = as.Date(Date),
         # `Daily distance (km)` = round(`Distance (km)`,1),
         `Cumulative distance (km)` = round(`Cumulative distance (km)`,1)
  ) |>
  select(-`Distance (nm)`)

#---add tide data to schedule----
# {
#   #get tide data
#   source('code/CHS tide data acquisition.R')
#   
#   #convert tide data to spatvector object
#   tides_sf = st_as_sf(tide_station_data_df, coords = c('longitude', 'latitude'), crs = 4326) |>
#     st_transform(3005)
#   
#   #set distance to search for points
#   search_dist = 20000
#   schedule_sf_proj = schedule_sf |> 
#     st_transform(3005) |>
#     select(`End location`, geometry) |>
#     distinct()
#   sched_buffer = schedule_sf_proj |> 
#     st_buffer(search_dist) 
#   
#   lc_dir = paste0('data/least_cost_rad=',search_dist)
#   if(!dir.exists(lc_dir)){dir.create(lc_dir)}
#   
#   #do least cost analysis for tide stations within search_dist of the sites in schedule_buffer
#   library(terra)
#   library(leastcostpath)
#   
#   for(i in 1:nrow(sched_buffer)){
#     
#     f = paste0(lc_dir,'/',sched_buffer$`End location`[i],'.csv')
#     cat('\nChecking',f,', ',i,'/',nrow(sched_buffer),', ',format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
#     if(!file.exists(f)){
#       
#       sch = schedule_sf_proj[i,] |> vect()
#       sb = sched_buffer[i,]
#       station_candidates = tides_sf|>
#         st_intersection(sb) |>
#         select(id,officialName,geometry)|>
#         distinct()|>
#         vect()
#       
#       #if there are fewer than two station candidates, expand the buffer
#       while(nrow(station_candidates) <= 1) {
#         sb <- st_buffer(sb, 500)
#         station_candidates <- tides_sf |>
#           st_intersection(sb) |>
#           select(id, officialName, geometry) |>
#           distinct() |>
#           vect()
#       }
#       
#       #load bc land layer if necessary
#       if(!exists('land_r')){
#         library(bcmaps)
#         
#         bc = bc_bound_hres()
#         
#         vi_bbox = st_read('data/vi_bbox.geojson') |>
#           st_transform(st_crs(bc))
#         
#         land_sf = st_intersection(bc, vi_bbox) |>
#           st_transform(3005)
#         
#         land_spv = land_sf |> vect()
#         dummy_r = rast(ext(land_spv), resolution = 10, crs = crs(land_spv)) #make dummy raster (res = 10m)
#         land_r <<- rasterize(land_spv, dummy_r, 'OBJECTID') #rasterize using dummy
#         land_r <<- extend(land_r, c(1, 0)) #add extra blank row to bottom of raster so that least cost analysis works properly
#       }
#       
#       #subset land layer
#       land_r_sub = crop(land_r, sb, mask=T)
#       
#       #turn subset land layer into resistance layer
#       land_res_r = ifel(is.na(land_r_sub),1, NA)
#       land_res_r = crop(land_res_r, sb, mask=T)
#       
#       #snap station points to nearest water cell
#       {
#         # assuming water = NA in land_r, invert to get a water raster
#         water_r = ifel(is.na(land_r_sub), 1, NA)
#         
#         # function to snap a point to nearest non-NA cell
#         snap_to_water = function(pt, r) {
#           
#           # convert point to cell index
#           cell = cellFromXY(r, geom(pt)[, c("x", "y"), drop=F])
#           
#           if (!is.na(values(r)[cell])) return(pt)  # already in water, no snap needed
#           
#           # find nearest non-NA cell
#           water_cells = which(!is.na(values(r)))
#           water_xy    = xyFromCell(r, water_cells)
#           pt_xy       = geom(pt)[, c("x", "y")]
#           
#           dists   = sqrt((water_xy[,1] - pt_xy[1])^2 + (water_xy[,2] - pt_xy[2])^2)
#           nearest = water_xy[which.min(dists), ]
#           
#           vect(data.frame(x = nearest[1], y = nearest[2]), geom = c("x","y"), crs = crs(r))
#         }
#         
#         # snap all points so that they sit in water (so that LCA works)
#         station_snapped = do.call(rbind, lapply(1:nrow(station_candidates), function(j) {
#           snap_to_water(station_candidates[j,], water_r)
#         })) |> st_as_sf()
#         
#         sch_snapped = do.call(rbind, lapply(1:nrow(sch), function(j) {
#           snap_to_water(sch[j,], water_r)
#         })) |> st_as_sf()
#       }
#       
#       #create cost surface
#       cs = leastcostpath::create_cs(land_res_r)
#       
#       #find least cost paths
#       lcp = leastcostpath::create_lcp(x = cs, origin = sch_snapped, destination = station_snapped, cost_distance = T)
#       
#       # lcp_proj = lcp |> st_transform(3005)
#       lcp$officialName = station_candidates$officialName
#       lcp$id = station_candidates$id
#       lcp$`End location` = sched_buffer$`End location`[i]
#       
#       lcp_df = lcp |>
#         st_drop_geometry() |>
#         mutate(station_distance_m = cost * 10) |>
#         select(officialName, id, `End location`, station_distance_m)
#       
#       write_csv(lcp_df,f)
#     }
#   }
#   
#   
#   #reload least cost data
#   library(vroom)
#   fl = list.files(lc_dir,full.names = T)
#   station_lc_df = vroom(fl)
#   
# }

#----load other data----

#marine trails data
bcmt_sf = read_sf('data/BCMT Sites (Proximity).geojson')
if(st_crs(bcmt_sf) != st_crs(schedule_sf)){
  bcmt_sf = st_transform(bcmt_sf, st_crs(schedule_sf))
}

bcmt_df = bcmt_sf |> st_drop_geometry()

#eelgrass sampling location polygons
eg_sf = read_sf('data/eelgrass_sampling_locations.shp')
if(st_crs(eg_sf) != st_crs(schedule_sf)){
  eg_sf = st_transform(eg_sf, st_crs(schedule_sf))
}

eg_df = eg_sf |> st_drop_geometry()

#----make leaflet map with crosstalk dataframe----
library(leaflet)
library(crosstalk)
library(DT)

#helper function to make popups
make_popup <- function(row) {
  vals <- as.list(row)
  paste0(
    "<div style='max-height:200px; overflow-y:auto;'>",
    paste(
      paste0("<b>", names(vals), ":</b> ", vals),
      collapse = "<br>"
    ),
    "</div>"
  )
}

eg_sf$popup <- unname(apply(eg_df, 1, make_popup))
bcmt_sf$popup <- unname(apply(bcmt_df, 1, make_popup))

{
  
  #make shared data for map and table
  shared_schedule <- SharedData$new(schedule_sf)
  
  #make leaflet map
  leaflet_map <- leaflet() |>
    addTiles() |>
    #expedition eelgrass trip plan data
    addCircleMarkers(
      data = shared_schedule,
      group = "Expedition stops",
      popup = ~paste0(
        "<b>", `End location`, "</b><br>",
        `End lat lon`, "<br>",
        "Day ", `Trip day`, '<br>',
        Date, "<br>",
        `Daily agenda`
      ),
      radius = 6,
      color = "black",
      weight = 1.5,
      fillColor = "steelblue",
      fillOpacity = 1,   # unselected points are faint
      opacity = 1        # border also faint when unselected
    ) |>
    #eelgrass sampling locations
    addPolygons(
      data = eg_sf,
      group = 'Eelgrass sampling locations',
      popup = eg_sf$popup,
      fillColor = 'purple',
      color = 'black'
    ) |>
    #bc marine trails data
    addCircleMarkers(
      data = bcmt_sf,
      popup = bcmt_sf$popup,
      group = "BC Marine Trails sites",
      fillColor = "firebrick",
      color='black',
      weight = 1.5,
      radius = 4,
      fillOpacity = 0.5
    ) |>
    #bc parks and protected areas
    addWMSTiles(
      baseUrl = "https://openmaps.gov.bc.ca/geo/pub/WHSE_TANTALIS.TA_PARK_ECORES_PA_SVW/ows",
      layers = "pub:WHSE_TANTALIS.TA_PARK_ECORES_PA_SVW",
      options = WMSTileOptions(
        format = "image/png",
        transparent = TRUE,
        version = "1.3.0"
      ),
      attribution = "DataBC",
      group = "BC Parks and Protected Areas"
    )|>
    addMeasure(
      position = "bottomleft",
      primaryLengthUnit = "meters",
      secondaryLengthUnit = 'kilometers',
      primaryAreaUnit = "sqmeters",
      secondaryAreaUnit = 'hectares',
      activeColor = "#FFA500",
      completedColor = "#FFDBBB"
    ) |>
    #control layer visibility
    addLayersControl(
      overlayGroups = c("Expedition stops", "Eelgrass sampling locations", "BC Marine Trails sites", "BC Parks and Protected Areas"),
      options = layersControlOptions(collapsed = FALSE)
    ) |>
    hideGroup("BC Marine Trails sites") |>
    hideGroup("BC Parks and Protected Areas")|>
    hideGroup('Eelgrass sampling locations')
  
  
  #make table that points to leaflet map
  table <- datatable(
    shared_schedule,
    extensions = "Scroller",
    style = "bootstrap",
    width = "100%",
    rownames = F,
    options = list(
      deferRender = TRUE,
      scrollY = 300,
      scrollX = T,
      scroller = TRUE
    )
  )
  
  #combine table and map
  highlight_css <- htmltools::tags$style("
  .leaflet-interactive.crosstalk-map-selected {
    fill: yellow !important;
    fill-opacity: 1 !important;
    stroke: red !important;
    stroke-width: 3px !important;
  }
")
  
  combined <- bscols(
    widths = 12,
    htmltools::tagList(highlight_css, leaflet_map),
    table
  )
  combined
}


#----export html file for webmap, automatically update on github----

htmltools::save_html(combined, 'expedition_map.html')

#automatically commit and push to github
library(gert)

git_pull()
git_add(
  #update html map
  "expedition_map.html"
  ,list.files(path = 'data', pattern = 'eelgrass_sampling_locations', full.names = T))
git_commit("update map")
git_push()

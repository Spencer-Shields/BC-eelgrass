#tide interpolation experiments

#----calculate distance of every tide station from every other tide station----

library(tidyverse)
library(sf)
library(terra)
library(pbapply)

#get tide data
source('code/CHS tide data acquisition.R')

#convert tide data to spatvector object
tides_sf = st_as_sf(tide_station_data_df, coords = c('longitude', 'latitude'), crs = 4326) |>
  # st_transform(3005) |>
  select(id, officialName, geometry) |>
  distinct()

#make directory to store data
tide_exp_dir = paste0('data/tide interpolation experiments')
if(!dir.exists(tide_exp_dir)){dir.create(tide_exp_dir)}

#load vancouver island land layer if necessary
if(!exists('land_r')){
  library(bcmaps)
  
  bc = bc_bound_hres()
  
  vi_bbox = st_read('data/vi_bbox.geojson') |>
    st_transform(st_crs(bc))
  
  land_sf = st_intersection(bc, vi_bbox) #|>
  # st_transform(3005)
  
  land_spv = land_sf |> vect()
  dummy_r = rast(ext(land_spv), resolution = 10, crs = crs(land_spv)) #make dummy raster (res = 10m)
  land_r <<- rasterize(land_spv, dummy_r, 'OBJECTID') #rasterize using dummy
  land_r <<- extend(land_r, c(1, 0)) #add extra blank row to bottom of raster so that least cost analysis works properly
}

tides_sf = tides_sf |> 
  st_transform(3005) |> 
  st_intersection(vi_bbox)

#turn subset land layer into resistance layer
land_res_r = ifel(is.na(land_r),1, NA)

# #snap station points to nearest water cell
# {
#   # assuming water = NA in land_r, invert to get a water raster
#   water_r = ifel(is.na(land_r), 1, NA)
#   
#   # function to snap a point to nearest non-NA cell
#   # snap_to_water = function(pt, r) {
#   #   
#   #   # convert point to cell index
#   #   cell = cellFromXY(r, geom(pt)[, c("x", "y"), drop=F])
#   #   
#   #   if (!is.na(values(r)[cell])) return(pt)  # already in water, no snap needed
#   #   
#   #   # find nearest non-NA cell
#   #   water_cells = which(!is.na(values(r)))
#   #   water_xy    = xyFromCell(r, water_cells)
#   #   pt_xy       = geom(pt)[, c("x", "y")]
#   #   
#   #   dists   = sqrt((water_xy[,1] - pt_xy[1])^2 + (water_xy[,2] - pt_xy[2])^2)
#   #   nearest = water_xy[which.min(dists), ]
#   #   
#   #   vect(data.frame(x = nearest[1], y = nearest[2]), geom = c("x","y"), crs = crs(r))
#   # }
#   snap_to_water = function(pt, r) {
#     
#     # convert point to cell index
#     cell = cellFromXY(r, geom(pt)[, c("x", "y"), drop=F])
#     
#     if (!is.na(values(r)[cell])) return(pt)  # already in water, no snap needed
#     
#     # Get point coordinates
#     pt_xy = geom(pt)[, c("x", "y")]
#     
#     # Define bounding box within 1km (100 cells) of point
#     res_x = res(r)[1]
#     res_y = res(r)[2]
#     search_dist = 100 * max(res_x, res_y)  # 1km in map units
#     
#     bbox_ext = ext(
#       pt_xy[1] - search_dist,
#       pt_xy[1] + search_dist,
#       pt_xy[2] - search_dist,
#       pt_xy[2] + search_dist
#     )
#     
#     # Crop raster to search window and find non-NA cells within it
#     r_crop = crop(r, bbox_ext)
#     water_cells_crop = which(!is.na(values(r_crop)))
#     
#     if (length(water_cells_crop) == 0) {
#       warning("No water cells found within 1km of point, returning original point.")
#       return(pt)
#     }
#     
#     water_xy = xyFromCell(r_crop, water_cells_crop)
#     
#     dists   = sqrt((water_xy[,1] - pt_xy[1])^2 + (water_xy[,2] - pt_xy[2])^2)
#     nearest = water_xy[which.min(dists), ]
#     
#     vect(data.frame(x = nearest[1], y = nearest[2]), geom = c("x","y"), crs = crs(r))
#   }
#   
#   # snap all points so that they sit in water (so that LCA works)
#   tides_spv = vect(tides_sf)
#   station_snapped = do.call(rbind, pblapply(1:nrow(tides_spv), function(j) {
#     snap_to_water(tides_spv[j,], water_r)
#   })) |> st_as_sf()
# }

# snap station points to nearest water cell
{
  # assuming water = NA in land_r, invert to get a water raster
  water_r = ifel(is.na(land_r), 1, NA)
  
  # Pre-compute water cell coordinates ONCE outside the function
  water_cells = which(!is.na(values(water_r)))
  water_xy    = xyFromCell(water_r, water_cells)
  
  tides_spv = vect(tides_sf)
  
  snap_to_water = function(pt, r, water_xy) {
    
    pt_xy = geom(pt)[, c("x", "y"), drop = F]
    cell  = cellFromXY(r, pt_xy)
    
    if (!is.na(r[cell][,1])) {return(pt)}else{cat('Not in water')}  # already in water, no snap needed
    
    # Fast box filter to reduce candidates before sqrt
    dx = water_xy[,1] - pt_xy[1]
    dy = water_xy[,2] - pt_xy[2]
    within_box = abs(dx) <= 300 & abs(dy) <= 300
    water_xy_near = water_xy[within_box, , drop = FALSE]
    
    if (nrow(water_xy_near) == 0) {
      warning("No water cells found within 300m of point, returning original point.")
      return(pt)
    }
    
    dists   = sqrt((water_xy_near[,1] - pt_xy[1])^2 + (water_xy_near[,2] - pt_xy[2])^2)
    nearest = water_xy_near[which.min(dists), ]
    vect(data.frame(x = nearest[1], y = nearest[2]), geom = c("x","y"), crs = crs(r))
  }
  
  # snap all points so that they sit in water (so that LCA works)
  station_snapped = do.call(rbind, pblapply(1:nrow(tides_spv), function(j) {
    snap_to_water(tides_spv[j,], water_r, water_xy)
  })) |> st_as_sf()
}

#create cost surface
cs = leastcostpath::create_cs(land_res_r)

#find least cost paths
station_grid = expand_grid(pt1 = station_snapped$officialName, pt2 = station_snapped$officialName)
station_grid = station_grid |> 
  filter(pt1 < pt2)

pblapply(1:nrow(station_grid), function(i){
  
  orig = station_grid$pt1[i]
  dest = station_grid$pt2[i]
  
  f = paste0(tide_exp_dir,'/',orig,'_to_',dest,'.geojson')
  cat('\n',orig,'to',dest,', ',i,'/',nrow(station_grid),', ',format(Sys.time(), "%H:%M:%S %m-%d"))
  if(!file.exists(f)){
    lcp = leastcostpath::create_lcp(x = cs, 
                                    origin = station_snapped |> filter(officialName==orig), 
                                    destination = station_snapped |> filter(officialName==dest)
                                    )
    write_sf(lcp, f)
  }
})



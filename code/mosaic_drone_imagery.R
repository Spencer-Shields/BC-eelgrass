library(tidyverse)
library(terra)
library(exifr)
library(exiftoolr)

dir_path = "G:/My Drive/photos reupload"

#get list of all files
fl = list.files(dir_path, full.names=T, recursive=T)

#get list of files with "DJI" in the name
dji_fl = fl[grepl('DJI', fl)]

#see types of dji files
dji_fl |> tolower() |> tools::file_ext() |> table() #lots of jpg, a few mp4, one xml

#get list of mp4 video files
mp4_fl = dji_fl[tools::file_ext(tolower(dji_fl)) == 'mp4']

#loop over videos

lapply(mp4_fl, function(f){
  
  #extract EXIF telemetry data
  raw <- exif_call(args = c("-ee", "-G3", "-s", "-n"),
                   path = f, quiet = T)
  d <- raw[grepl("^\\[Doc\\d+\\]", raw)]
  m <- str_match(d, "^\\[Doc(\\d+)\\]\\s+(\\S+)\\s+:\\s*(.*)$")
  
  track <- tibble(doc = as.integer(m[,2]), tag = m[,3], val = m[,4]) |>
    filter(tag %in% c("SampleTime", "SampleDuration",
                      "GPSLatitude", "GPSLongitude", "GPSAltitude"
                      # ,"SpeedX-err", "SpeedY-err", "SpeedZ-err",         
                      # "Pitch-err",  "Yaw-err",  "Roll-err", "CameraPitch-err",  "CameraYaw-err",      
                      # "CameraRoll-err"
                      )) |>
    pivot_wider(names_from = tag, values_from = val) |>
    mutate(across(-doc, as.numeric))
  
  
})

f = dji_fl[2]

inf = exifr::read_exif(f)

r = rast(f)

f2 = dji_fl[429]
inf2 = exifr::read_exif(f2)

raw <- exif_call(args = c("-ee", "-G3", "-s", "-n"),
                 path = f2, quiet = F)
head(raw, 30)   # check the tag names and Doc numbering first

library(stringr); library(dplyr); library(tidyr)

d <- raw[grepl("^\\[Doc\\d+\\]", raw)]
m <- str_match(d, "^\\[Doc(\\d+)\\]\\s+(\\S+)\\s+:\\s*(.*)$")

d <- raw[grepl("^\\[Doc\\d+\\]", raw)]
m <- str_match(d, "^\\[Doc(\\d+)\\]\\s+(\\S+)\\s+:\\s*(.*)$")

track <- tibble(doc = as.integer(m[,2]), tag = m[,3], val = m[,4]) |>
  filter(tag %in% c("SampleTime", "SampleDuration",
                    "GPSLatitude", "GPSLongitude", "GPSAltitude")) |>
  pivot_wider(names_from = tag, values_from = val) |>
  mutate(across(-doc, as.numeric))

head(track)

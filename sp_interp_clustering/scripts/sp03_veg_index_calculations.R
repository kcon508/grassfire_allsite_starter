######## Veg Index Calculations ##########
# This script creates vegetation indices from sentinel reflectance data and fuel (field) data -- any changes to calculation for plot-level fuel measures should ALSO be changed for AOI-level indices

# Change path to OneDrive path local connection here:
online.path<-"/Users/Kathy/OneDrive - University of Illinois - Urbana/grassfire_starter"

# Set GitHub path
local.path<-setwd(rstudioapi::getActiveProject())

# Current 12 November 2026
# Kathleen Condon kcondon@illinois.edu

# prereqs: 
# 1. fuel data should be linked to satellite-extracted reflectance data (all_fuel_properties_sentinel.csv from download_check_sentinel_data.R) 

# next step: move to analysis and predicted maps

# Step 1: setup ==================================
library(terra)
library(sf)
library(tidyverse)
library(randomForest)
library(ggplot2)

study.shorthand<-"dstx" 

## paths (match the download script)
spatial.dat<-paste0(online.path,"/spatial_data/Sentinel2")
spatial.exports<-paste0(spatial.dat,"/Sentine_2_R_out")   
aoi.in<-file.path(spatial.exports,"AOI_imgs")
aoi.out<-file.path(spatial.exports,"AOI_vegindex")
dir.create(aoi.out,showWarnings=FALSE)

list.files(aoi.in) # check

## load fuel data & check
fuel<-read.csv("sp_interp_clustering/data/all_fuel_properties_sentinel.csv")  # new path from download script
glimpse(fuel)

fuel%>%
  filter(is.na(year)) # any plots missing year are also missing all other date (drop them)

fuel<-fuel%>%
  drop_na(year)

## load AOI rasters and check
aoi.rasters<-list.files(aoi.in,
                        pattern=paste0("^",study.shorthand,"_.*_AOI\\.tif$"),
                        full.names=TRUE)

# save all AOI rasters in a list
aoi.list<-lapply(aoi.rasters,rast)
names(aoi.list)<-basename(aoi.rasters)

# FUELS: calc veg indexes (plots - to add to fuel csv) ===========================
head(fuel,2)

fuel_index<-fuel%>%
  mutate(
    # NDVI = (NIR-Red)/(NIR+Red)
    NDVI = (B08_nir-B04_red)/(B08_nir+B04_red),
    NDVI_alt = (B8A_nir08-B04_red)/(B8A_nir08+B04_red),
    # DFI = 100 * (1-(SWIR2/SWIR1))*(Red/NIR)
    DFI = 100*(1-(B12_swir22/B11_swir16))*(B04_red/B08_nir),
    DFI_alt = 100*(1-(B12_swir22/B11_swir16))*(B04_red/B8A_nir08),
    # NDTI = (SWIR1-SWIR2)/(SWIR1+SWIR2)
    NDTI = (B11_swir16-B12_swir22)/(B11_swir16+B12_swir22),
    # SATVI = (SWIR1-Red)/(SWIR1+Red+0.5)*(1+0.5)-(SWIR2/2)
    SATVI = (B11_swir16-B04_red)/(B11_swir16+B04_red+0.5)*(1+0.5)-(B12_swir22/2),
    # NDII7 = (NIR-SWIR2)/(NIR+SWIR2)
    NDII7 = (B08_nir-B12_swir22)/(B08_nir+B12_swir22),
    NDII7_alt = (B8A_nir08-B12_swir22)/(B8A_nir08+B12_swir22),
    # RVI = NIR/Red
    RVI = B08_nir/B04_red,
    RVI_alt = B8A_nir08/B04_red,
    # EVI = 2.5*((NIR-Red)/(NIR+6*Red-7.5*Blue+1))
    EVI = 2.5*((B08_nir-B04_red)/(B08_nir+6*B04_red-7.5*B02_blue+1)),
    EVI_alt = 2.5*((B8A_nir08-B04_red)/(B8A_nir08+6*B04_red-7.5*B02_blue+1)))

head(fuel_index)

## calculate BAI's
# Notes:
# bai = 180 - atan(y1/x1) + atan(y2/x2)
# x1 - wav(b2-b1), y1 = ref_2 - ref_1
# x2 = wav(b3-b2), y2 = ref_3 - ref_2
# wav(b2-b1)=(b2-b1)/2500
# b1, b2, b3, etc. are the band's central wavelength 
# (from band metadata -- extracted in center_BXX above)
# ref_1, ref_2, ref_3 are the reflectance for the bands (for us, at each plot)

# get central wavelengths of bands from metadata 
meta<-read.csv(paste0(spatial.exports,"/band_metadata.csv"))
head(meta)

centers<-setNames(meta$center_nm,meta$layer_name)
centers

# run function to calculate BAI's with correct bands for each
calc_bai<-function(dat,b1,b2,b3){
  # x1 = center2 - center1 / 2500
  # x2 = center3 - center2 / 2500
  x1<-(centers[[b2]]-centers[[b1]])/2500
  x2<-(centers[[b3]]-centers[[b2]])/2500
  # y1 = reflectance2 - reflectance1
  # y2 = reflectance3 - reflectance2
  y1<-dat[[b2]]-dat[[b1]]
  y2<-dat[[b3]]-dat[[b2]]
  # equation
  180 - atan(y1/x1)*(180/pi) + atan(y2/x2)*(180/pi)
}

# bai codes -- 1 = blue, 2 = green, 3 = red, 4 = NIR, 5 = swir1, 6 = swir2
fuel_index_bai<-fuel_index%>%
  mutate(bai_126=calc_bai(.,"B02_blue","B03_green","B12_swir22"),
         bai_136=calc_bai(.,"B02_blue","B04_red","B12_swir22"),
         bai_236=calc_bai(.,"B03_green","B04_red","B12_swir22"),
         bai_246=calc_bai(.,"B03_green","B08_nir","B12_swir22"),
         bai_246_alt=calc_bai(.,"B03_green","B8A_nir08","B12_swir22"))

head(fuel_index_bai,3)
summary(fuel_index_bai)

#### **Export fuel index csv updated here** ####
write.csv(fuel_index_bai,"sp_interp_clustering/data/all_fuel_properties_sentinel_calcs.csv",row.names=FALSE)

# AOI: calc veg indexes (full AOI maps -- to add as new layers) ==================
aoi.list

out.folder<-aoi.out
list.files(out.folder)

# loop through all rasters to calc indexes (for each -- calculate, then save name to add as new layers at end)
for (i in seq_along(aoi.list)){
  
  # skip if the file is done already
  out.file<-paste0(out.folder,basename(aoi.rasters[[i]]))
  
  if (file.exists(out.file)){
    message("Skipping existing raster ",i," of ",length(aoi.list))
    next
  }
  
  # # always start from the original 10-band image (not from any rasters already modified in memory)
  aoi.list[[i]]<-rast(aoi.rasters[[i]])
  stopifnot("source AOI raster should have only the 10 raw bands"=nlyr(aoi.list[[i]])==10)
  
  # NDVI = (NIR-Red)/(NIR+Red)
  ndvi <- (aoi.list[[i]][["B08_nir"]]-aoi.list[[i]][["B04_red"]])/
    (aoi.list[[i]][["B08_nir"]]+aoi.list[[i]][["B04_red"]])
  ndvi_alt <- (aoi.list[[i]][["B8A_nir08"]]-aoi.list[[i]][["B04_red"]])/
    (aoi.list[[i]][["B8A_nir08"]]+aoi.list[[i]][["B04_red"]])
  
  names(ndvi)<-"NDVI"
  names(ndvi_alt)<-"NDVI_alt"
  
  # DFI = 100 * (1-(SWIR2/SWIR1))*(Red/NIR)
  dfi <- 100*(1-(aoi.list[[i]][["B12_swir22"]]/aoi.list[[i]][["B11_swir16"]]))*
    (aoi.list[[i]][["B04_red"]]/aoi.list[[i]][["B08_nir"]])
  dfi_alt <- 100*(1-(aoi.list[[i]][["B12_swir22"]]/aoi.list[[i]][["B11_swir16"]]))*
    (aoi.list[[i]][["B04_red"]]/aoi.list[[i]][["B8A_nir08"]])
  
  names(dfi)<-"DFI"
  names(dfi_alt)<-"DFI_alt"
  
  # NDTI = (SWIR1-SWIR2)/(SWIR1+SWIR2)
  ndti <- (aoi.list[[i]][["B11_swir16"]]-aoi.list[[i]][["B12_swir22"]])/
    (aoi.list[[i]][["B11_swir16"]]+aoi.list[[i]][["B12_swir22"]])
  
  names(ndti)<-"NDTI"
  
  # SATVI = (SWIR1-Red)/(SWIR1+Red+0.5)*(1+0.5)-(SWIR2/2)
  satvi <- (aoi.list[[i]][["B11_swir16"]]-aoi.list[[i]][["B04_red"]])/
    (aoi.list[[i]][["B11_swir16"]]+aoi.list[[i]][["B04_red"]]+0.5)*
    (1+0.5)-(aoi.list[[i]][["B12_swir22"]]/2)
  
  names(satvi)<-"SATVI"
  
  # NDII7 = (NIR-SWIR2)/(NIR+SWIR2)
  ndii7 <- (aoi.list[[i]][["B08_nir"]]-aoi.list[[i]][["B12_swir22"]])/
    (aoi.list[[i]][["B08_nir"]]+aoi.list[[i]][["B12_swir22"]])
  ndii7_alt <- (aoi.list[[i]][["B8A_nir08"]]-aoi.list[[i]][["B12_swir22"]])/
    (aoi.list[[i]][["B8A_nir08"]]+aoi.list[[i]][["B12_swir22"]])
  
  names(ndii7)<-"NDII7"
  names(ndii7_alt)<-"NDII7_alt"
  
  # RVI = NIR/Red
  rvi <- aoi.list[[i]][["B08_nir"]]/aoi.list[[i]][["B04_red"]]
  rvi_alt <- aoi.list[[i]][["B8A_nir08"]]/aoi.list[[i]][["B04_red"]]
  
  names(rvi)<-"RVI"
  names(rvi_alt)<-"RVI_alt"
  
  # EVI = 2.5*((NIR-Red)/(NIR+6*Red-7.5*Blue+1))
  evi <- 2.5*((aoi.list[[i]][["B08_nir"]]-aoi.list[[i]][["B04_red"]])/
                (aoi.list[[i]][["B08_nir"]]+6*aoi.list[[i]][["B04_red"]]-
                   7.5*aoi.list[[i]][["B02_blue"]]+1))
  evi_alt <- 2.5*((aoi.list[[i]][["B8A_nir08"]]-aoi.list[[i]][["B04_red"]])/
                    (aoi.list[[i]][["B8A_nir08"]]+6*aoi.list[[i]][["B04_red"]]-
                       7.5*aoi.list[[i]][["B02_blue"]]+1))
  
  names(evi)<-"EVI"
  names(evi_alt)<-"EVI_alt"
  
  # BAI's
  bai_126<-calc_bai(aoi.list[[i]],"B02_blue","B03_green","B12_swir22")
  bai_136 <- calc_bai(aoi.list[[i]],"B02_blue","B04_red","B12_swir22")
  bai_236 <- calc_bai(aoi.list[[i]],"B03_green","B04_red","B12_swir22")
  bai_246 <- calc_bai(aoi.list[[i]],"B03_green","B08_nir","B12_swir22")
  bai_246_alt <- calc_bai(aoi.list[[i]],"B03_green","B8A_nir08","B12_swir22")
  
  names(bai_126)<-"bai_126"
  names(bai_136)<-"bai_136"
  names(bai_236)<-"bai_236"
  names(bai_246)<-"bai_246"
  names(bai_246_alt)<-"bai_246_alt"
  
  # save all layers (but stop if any layers got duplicated)
  aoi.list[[i]]<-c(aoi.list[[i]],ndvi,ndvi_alt,dfi,dfi_alt,
                   ndti,satvi,ndii7,ndii7_alt,rvi,rvi_alt,evi,evi_alt,
                   bai_126,bai_136,bai_236,bai_246,bai_246_alt)
  
  stopifnot("duplicate layer names"=!anyDuplicated(names(aoi.list[[i]])))
  # note: another cause of stop/error/warning will be if the file is Cloud-only on device -- in that case, make sure the img folder is set to "always keep on device" at least while rerunning this script 
  
  # save new rasters
  writeRaster(aoi.list[[i]],out.file,overwrite=TRUE)
  
  message("Saved raster ",i," of ",length(aoi.list))
  
}



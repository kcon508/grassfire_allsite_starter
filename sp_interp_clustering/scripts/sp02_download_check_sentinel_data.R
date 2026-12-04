######## Sentinel Data Access/Downloads ##########
# This script accesses and downloads selected sentinel data based on fuel sampling/available sat. image dates using saved date/image pairs from xxxx_c1_selected_sentinel_plot-visits_ids_all.csv

# To save storage, plot-paired Sentinel data is accessed only but all satellite images are NOT saved -- values for sentinel bands are saved in csv 
# End of script identifies and downloads a clear date over the whole AOI sometime near the middle of each season-year sample date's -- these images will be used to make fuel predicted maps

# Current: 3 Dec 2026
# Kathleen Condon kcondon@illinois.edu

# prereqs:
# 1. have matched sample dates/satellite dates to pull Sentinel ID's from
# 2. have xxxx_all_fuel_properties.csv ready to add Sentinel band data to field fuel data + plot info w/ lat/lon

# next step: after running this code, move to random forest modeling to create landscape-level predicted fuel maps 

#### files setup ===================
library(rstac)
library(terra)
library(sf)
library(tidyverse)

## get project (GitHub) path
local.path<-rstudioapi::getActiveProject()

## sharepoint/onedrive/google path
online.path<-"/Users/Kathy/OneDrive - University of Illinois - Urbana/grassfire_starter"

## set up path to SharePoint/Google Drive (wherever the project ends up -- in personal sharepoint for now)
spatial.exports<-paste0(online.path,"/spatial_data/Sentinel2/Sentine_2_R_out")
dir.create(spatial.exports,showWarnings = FALSE)

spatial.dat<-paste0(online.path,"/spatial_data/Sentinel2")

## choose season and data to run
dat<-read.csv(paste0(local.path,"/shared_data/processed/jhks_all_fuel_properties.csv"))
study.shorthand<-"jhks"
utm_code<-32614

# dat<-read.csv(paste0(local.path,"/shared_data/processed/dstx_all_fuel_properties.csv"))
# study.shorthand<-"dstx"
# utm_code<-32613

season.pick<-"summer_2026"

## read in data
selected<-read.csv(paste0(spatial.dat,"/",study.shorthand,"_c1_selected_sentinel_plot-visit_ids_all.csv"))%>%
  filter(season_year==season.pick)%>%
  mutate(plot_id=as.character(plot_id),
         field_sample_date_ymd=as.Date(field_sample_date_ymd,format="%Y-%m-%d"))

glimpse(selected)
glimpse(dat)

## fix fuel data
fuel<-dat%>%
  drop_na(year)%>%
  mutate(plot_id=as.character(plot_id),
         field_sample_date_ymd=as.Date(field_sample_date_ymd,
                                       format="%Y-%m-%d"),
         season_year=paste0(season,"_",year))
glimpse(fuel)

## AOI based on plot locations
utm_zone<-utm_code
aoi_buffer_m<-1000 # buffer around outermost plots (meters)

plot_map<-st_as_sf(fuel,coords=c("longitude","latitude"),crs=4326)
bb_plots<-plot_map%>%
  st_transform(utm_zone)%>%
  st_bbox()

aoi_plots<-st_as_sfc(st_bbox(
  c(xmin=unname(bb_plots["xmin"])-aoi_buffer_m,
    xmax=unname(bb_plots["xmax"])+aoi_buffer_m,
    ymin=unname(bb_plots["ymin"])-aoi_buffer_m,
    ymax=unname(bb_plots["ymax"])+aoi_buffer_m),
  crs=st_crs(utm_zone)))%>% # converted to UTM for meters and then back to WGS 84 in st_transform()
  st_transform(4326)

plot_vect<-vect(plot_map[,"plot_id"])
glimpse(plot_vect)

## set bands to extract from STAC search
## note: Sentinel 2 L2A Collection 1 uses bands as names (blue, green, redge#, swir##, etc.) instead of by number - the bands we want are
# B02 - "blue" (10m)
# B03 - "green" (10m)
# B04 - "red" (10m)
# B05 - "rededge1" (20m)
# B06 - "rededge2" (20m)
# B07 - "rededge3"(20m)
# B08 - "nir" (10m)
# B8A - "nir08" (20m)
# B11 - "swir16" (20m)
# B12 - "swir22" (20m)

bands_10m<-c("blue","green","red","nir")
bands_20m<-c("rededge1","rededge2","rededge3","nir08","swir16","swir22")

# band code -> STAC asset name (used for extracting data and exported layer names)
band_codes<-c(blue="B02",green="B03",red="B04",
              rededge1="B05",rededge2="B06",rededge3="B07",
              nir="B08",nir08="B8A",swir16="B11",swir22="B12")
band_order<-c("B02","B03","B04","B05","B06","B07","B08","B8A","B11","B12")
band_layer_names<-paste0(band_order,"_",names(band_codes)[match(band_order,band_codes)])
#### note -- can skip from here to step 5 is re-search is not needed (e.g. step 2-5 have been done already) ####

# Step 2: check selected plot/date IDs that were selected/matched in extract_dates_sentinel_search.R ==================
## save each ID only once if the same img is used for multiple sample dates
selected.ids<-unique(selected$final_id) 
## create an error message if the ID file is not ready! (This line will do nothing as long as extract_dates_sentinel_search.R has been properly completed first)
stopifnot("NA or check manually IDs still exist in CSV, return to extract_dates_sentinel_search.R to correct this!!!"=
            !any(is.na(selected.ids)|selected.ids=="check_manually"))

# Step 3: run search to find selected sat. images =============================
# this is the same as before in extract_dates_sentinel_search.R, but now we are only going to search for the IDs we've selected, not all available images
stac.source<-stac("https://earth-search.aws.element84.com/v1")
stac.source

img.selected<-stac.source%>%
  # set search parameters
  stac_search(
    collections="sentinel-2-c1-l2a", # use L2A (c1 = collection 1 -- updated data)
    # collections="sentinel_2_l2a", # this L2A will be phased out as collection 1 is updated (collections = "sentinel-2-pre-c1-l2a" has same formatting of c1-l2a but without data reprocessing (formatting only))
    ids=selected.ids,
    limit=999)%>%
  # send the search request
  post_request()%>%
  items_fetch()

glimpse(img.selected,max.level=1)
glimpse(img.selected$features[[1]]$assets[[1]],max.level=1)
glimpse(img.selected$features[[1]]$assets[[1]]$`eo:bands`[[1]]) # gives band names and common_name

## check that images were all found in search
length(img.selected$features)==length(selected.ids) # should be true
setdiff(selected.ids,sapply(img.selected$features,\(f) f$id)) # should be character(0)

# Step 4: extract band values at each plot for the selected images (keep off when not running) =============
# reflectance = DN * 0.0001 (scale) - 0.1 (offset) (should be automatic for reading with terra)

# set remote reads to allow retrying failed requests/reads that drop partway through
setGDALconfig(c("GDAL_HTTP_MAX_RETRY=5","GDAL_HTTP_RETRY_DELAY=3"))

# loop through each selected image
extract.list<-list() # empty list for exports - do **NOT** rerun this list if the loop drops any images, otherwise it will empty the list entirely again

for (i in seq_along(img.selected$features)){
  # features are each image, one at a time
  feat<-img.selected$features[[i]]
  
  # skip any images that have already been extracted (when resuming after error/retry)
  if (feat$id %in% names(extract.list)) next
  
  # plots that use this image
  ids.here<-selected$plot_id[selected$final_id==feat$id]
  pts<-plot_vect[plot_vect$plot_id %in% ids.here,]
  
  vals<-data.frame(sentinel_id=feat$id,plot_id=pts$plot_id)
  
  # loop through each band and read the value under each plot (bands stay at their 10 or 20m resolutions)
  for (b in names(band_codes)){
    # access each img to read (try up to 5 times if read fails)
    read<-NULL
    
    for (attempt in 1:5){
      read<-tryCatch({
        # access image without downloading (vsicurl)
        r<-rast(paste0("/vsicurl/",feat$assets[[b]]$href))
        # extract values from image
        terra::extract(r, project(pts,crs(r)))[,2]}, # ,2 drops the ID column
        # error if unable to extract
        error=function(e) NULL)
      
      if (!is.null(read)) break
      message("Read failed for ",feat$id," ",b," attempt ", attempt," of 5, trying again...")
      Sys.sleep(5)
    }
    
    stopifnot("could not read this band after 5 attempts -- rerun the loop to try again or check the file"=!is.null(read))
    
    # check that imgs are being read with offset and scale applied (terra should do this automatically)
    check<-scoff(r)
    stopifnot("scale/offset does not seem to have been applied, band values may not be reflectance...expected 0.0001 scale and -0.1 offset OR scale/offset not readable"=
                all(abs(check[,1]-0.0001)<1e-9) & all(abs(check[,2]+0.1)<1e-9))
    
    # continue reading/saving data from bads (with column names as "name_B#")
    vals[[paste0(band_codes[[b]],"_",b)]]<-read  
  }
  
  extract.list[[feat$id]]<-vals
  message("Extracted ",feat$id," (",i," of ",length(img.selected$features),")")
}

# save all together
band.vals<-do.call(rbind,extract.list)
head(band.vals) # if values are 0-1, terra applied a scale from the file

# add bands to the plot-visit key (sat. date is in the ID: S2A_T13TDE_20241101T175842_L2A -> 2024-11-01)
selected.bands<-selected%>%
  # keep sentinel band selection reason for reference if needed later
  mutate(sentinel_reason=selected_reason)%>%
  # set cols to kee
  select(season_year,plot_id,field_sample_date_ymd,
         sentinel_id=final_id,sentinel_reason)%>%
  # join extracted band data to sentinel/plot info (join w/ fuels below)
  left_join(band.vals,by=c("sentinel_id","plot_id"))%>%
  # format date and save gap of image used
  mutate(sat_date=as.Date(substr(sentinel_id,12,19),format="%Y%m%d"),
         sat_gap_days=as.numeric(sat_date-field_sample_date_ymd))

# also join to fuel data -- adding band data as columns in fuel properties csv
fuel.sentinel<-fuel%>%
  left_join(selected.bands,by=c("season_year","plot_id","field_sample_date_ymd"))

stopifnot(nrow(fuel.sentinel)==nrow(fuel)) # join shouldn't add or drop rows

sum(is.na(fuel.sentinel$B04_red)) # any unexpected NAs?
setdiff(selected$plot_id, plot_vect$plot_id) # check selected plots with no coordinates

#### ***Export all_fuel_properties_sentinel.csv here*** #####
fuel.sentinel.path<-"sp_interp_clustering/data/all_fuel_properties_sentinel.csv"

# filter to just this season to add band values
fuel.sentinel.new<-fuel.sentinel%>%
  filter(season_year==season.pick)

# do NOT overwrite file every export -- only replace rows in the current season
if (file.exists(fuel.sentinel.path)){
  fuel.sentinel.all<-read.csv(fuel.sentinel.path)%>%
    mutate(plot_id=as.character(plot_id),
           field_sample_date_ymd=as.Date(field_sample_date_ymd,format="%Y-%m-%d"),
           sat_date=as.Date(sat_date,format="%Y-%m-%d"),
           season_year=paste0(season,"_",year))%>%
    filter(season_year!=season.pick)%>%
    bind_rows(fuel.sentinel.new)
} else {
  fuel.sentinel.all<-fuel.sentinel.new
}

fuel.sentinel.all<-fuel.sentinel.all%>%
  arrange(field_sample_date_ymd,plot_id)

# # check old before overwriting lines
# old.fuel<-read.csv("clean_tables/fuel/all_fuel_properties_sentinel.csv")
# glimpse(old.fuel)
# glimpse(fuel.sentinel.all) # changes one row 

# overwrite file
write.csv(fuel.sentinel.all,fuel.sentinel.path,row.names=FALSE)
table(fuel.sentinel.all$season_year) # check # of rows in each season so far


# # Step 5: new STAC search for clear AOI's to make maps =========================
# These full AOI imgs will be used after modeling to make landscape-level predicted fuel maps -- so now we want whole AOI clear, plot areas no longer matter
# first get sampling dates for each season-year
dates<-fuel%>%
  group_by(year,season)%>%
  dplyr::summarise(
    # earliest sampling date
    min.date=min(as.Date(field_sample_date_ymd,format="%Y-%m-%d")),
    # latest sampling date
    max.date=max(as.Date(field_sample_date_ymd,format="%Y-%m-%d")),
    # middle date between earliest and latest
    mid.date=min.date+((max.date-min.date)/2))

search.dates<-dates%>%
  ungroup()%>%
  # save in correct format including time to match sentinel
  mutate(ranges=paste0(mid.date-10,"T00:00:00Z/",mid.date+10,"T23:59:59Z"))%>%
  # set up season-year identifier
  mutate(season.yr=paste0(season,"_",year))%>%
  # search one season at a time
  filter(season.yr==season.pick)

# pull out just sample/yr identifier + ranges values
ranges<-setNames(search.dates$ranges,search.dates$season.yr)

## do the STAC search for full AOI clear images
# search each season-yr for imgs that overlap AOI
aoi.imgs<-list() # initialize empty list

for (i in names(ranges)){
  aoi.imgs[[i]]<-stac.source%>%
    stac_search(
      collections="sentinel-2-c1-l2a",
      bbox=as.numeric(st_bbox(aoi_plots)),
      datetime=ranges[[i]],
      limit=999)%>%
    post_request()%>%
    items_fetch()
  message(i,": ",length(aoi.imgs[[i]]$features)," images found")
}

# for each AOI, check how much of the AOI is covered by the image and how much is cloudy
# using SCL (20m) only for AOI window to check cloud/snow coverage
# pixels outside SCL will be 0/NA, so count as non-coverage areas
bad.scl<-c(0,1,3,7,8,9,10,11) # SCL classes we want to count as bad (cloudy/cloud shadows/snow/unclassified or missing)

aoi.checks<-list() # do NOT rerun this if loop stops partway, rerun loop part only to continue

for (s in names(aoi.imgs)){
  for (i in seq_along(aoi.imgs[[s]]$features)){
    # check each image one at a time
    feat<-aoi.imgs[[s]]$features[[i]]

    # skip images that have been checked already (if resuming after error)
    if (feat$id %in% names(aoi.checks)) next

    # read SCL values for AOI window (attempt up to 5 times if img read fails)
    try.c<-NULL

    for (attempt in 1:5){
      try.c<-tryCatch({
        # read scl layer without downloading (vsicurl)
        scl<-rast(paste0("/vsicurl/",feat$assets$scl$href))
        # make aoi area match scl project/crs
        aoi.box<-st_bbox(st_transform(aoi_plots,st_crs(crs(scl))))
        # set aoi as window to check
        aoi.window<-ext(as.numeric(aoi.box[c("xmin","xmax","ymin","ymax")]))
        if (is.null(terra::intersect(aoi.window,ext(scl)))) {         
          # no-overlap
          NA_real_
        } else {
          values(crop(scl,aoi.window),mat=FALSE)
        }},
        error=function(e){                                      
          # show the error
          message("  error: ",conditionMessage(e))
          NULL
        })
      if (!is.null(try.c)) break
      message("Read failed for ",feat$id," attempt",attempt," of 5, tying again...")
      Sys.sleep(5)
    }
    stopifnot("could not read this SCL after 5 attempt -- rerun loop to try again or check the file"=!is.null(try.c))

  # pixel counts to get cloud %
  ## calculate entire aoi window area
  n.total<-round(unname(aoi.box["xmax"]-aoi.box["xmin"])/res(scl)[1])*
    round(unname(aoi.box["ymax"]-aoi.box["ymin"])/res(scl)[2])
  ## get AOI pixels that have data
  n.valid<-sum(!is.na(try.c) & try.c!=0)
  ## get cloudy pixels in AOI
  n.bad<-sum(try.c %in% setdiff(bad.scl,0))

  aoi.checks[[feat$id]]<-data.frame(
    season_year=s,
    id=feat$id,
    date=as.Date(substr(feat$properties$datetime,1,10)),
    tile=feat$properties$`grid:code`,
    tile_cloud_perc=feat$properties$`eo:cloud_cover`,
    aoi_cover_perc=pmin(100,100*n.valid/n.total),
    aoi_cloud_perc=100*n.bad/n.total)

  message("Checked ",feat$id," (",s," image ",i," of ",length(aoi.imgs[[s]]$features),")")
  }
}

# save all season-years together
aoi.new<-bind_rows(aoi.checks)%>%
  left_join(search.dates%>%select(season.yr,mid.date),by=c("season_year"="season.yr"))%>%
  mutate(gap_to_mid=abs(as.numeric(date-mid.date)))

# select which image to use (one per each season-yr) -- clear and close to middle sampling date
cloud.max<-3 # max % of the AOI that can be cloudy
cover.min<-99 # minimum % of AOI that tile should cover

aoi.pick.new<-aoi.new%>%
  filter(aoi_cloud_perc<=cloud.max & aoi_cover_perc>=cover.min)%>%
  group_by(season_year)%>%
  slice_min(gap_to_mid,n=1,with_ties=FALSE)%>%
  ungroup()

aoi.pick.new

# season-yrs with no image clear to pick
setdiff(names(ranges),aoi.pick.new$season_year)

##### ***Export full AOI image checks and picks here*** #####
aoi.all.path<-file.path(spatial.exports,
                        paste0(study.shorthand,"_c1_full_aoi_all_imgs.csv"))
aoi.pick.path<-file.path(spatial.exports,
                         paste0(study.shorthand,
                                "_c1_full_aoi_cloud_picks.csv"))

# update existing files without replacing other season-years
if (file.exists(aoi.all.path)){
  aoi.all<-read.csv(aoi.all.path)%>%
    mutate(date=as.Date(date,format="%Y-%m-%d"),
           mid.date=as.Date(mid.date,format="%Y-%m-%d"))%>%
    filter(season_year!=season.pick)%>%
    bind_rows(aoi.new)
} else {
  aoi.all<-aoi.new
}

if (file.exists(aoi.pick.path)){
  aoi.pick<-read.csv(aoi.pick.path)%>%
    mutate(date=as.Date(date,format="%Y-%m-%d"),
           mid.date=as.Date(mid.date,format="%Y-%m-%d"))%>%
    filter(season_year!=season.pick)%>%
    bind_rows(aoi.pick.new)
} else {
  aoi.pick<-aoi.pick.new
}

# write.csv(aoi.all,aoi.all.path,row.names=FALSE)
# write.csv(aoi.pick,aoi.pick.path,row.names=FALSE)


# Step 6: download and resample AOI imgs ========
# uses aoi.pick from Step 5 (one clear image per season-year) -- run this stuff if re-starting session/skipping from step 2
stac.source<-stac("https://earth-search.aws.element84.com/v1")

aoi.pick.path<-file.path(spatial.exports,
                         paste0(study.shorthand,"_c1_full_aoi_cloud_picks.csv"))
aoi.pick<-read.csv(aoi.pick.path)%>%
  filter(season_year==season.pick)

# each saved file has the same 10 bands we extracted at the plots, in band_order (B02-B12), all at 10m
# files are named <study_shorthand_><season_year>_<sentinel id>_AOI.tif
sentinel.out<-file.path(spatial.exports,"AOI_imgs")
dir.create(sentinel.out,showWarnings=FALSE)

# get the STAC items for just the picked images
img.aoi.pick<-stac.source%>%
  stac_search(
    collections="sentinel-2-c1-l2a",
    ids=aoi.pick$id,
    limit=999)%>%
  post_request()%>%
  items_fetch()

length(img.aoi.pick$features)==nrow(aoi.pick) # should be true

# set remote reads to allow retrying failed requests/reads that drop partway through
setGDALconfig(c("GDAL_HTTP_MAX_RETRY=5","GDAL_HTTP_RETRY_DELAY=3"))

for (i in seq_along(img.aoi.pick$features)){
  # one picked image at a time
  feat<-img.aoi.pick$features[[i]]

  # which season-year this image was picked for
  season.yr<-aoi.pick$season_year[aoi.pick$id==feat$id]

  # setup file output (written to a temp name first so a dropped write never leaves a half-finished file that looks finished)
  out.file<-file.path(sentinel.out,paste0(study.shorthand,"_",season.yr,"_",feat$id,"_AOI.tif"))
  out.tmp<-file.path(sentinel.out,paste0(study.shorthand,"_",season.yr,"_",feat$id,"_AOI_tmp.tif"))
  
  if (file.exists(out.file)) next # if already downloaded/processed, go on to the next image

  # get the url links for the bands we want (10m's together and 20m's together - the 20m's get resampled to 10m)
  urls_10m<-img.aoi.pick%>%
    items_select(i)%>%
    assets_select(asset_names=bands_10m)%>%
    assets_url()%>%
    sort()
  urls_10m<-paste0("/vsicurl/",urls_10m) # vsicurl reads from the url without downloading the whole tile

  urls_20m<-img.aoi.pick%>%
    items_select(i)%>%
    assets_select(asset_names=bands_20m)%>%
    assets_url()%>%
    sort()
  urls_20m<-paste0("/vsicurl/",urls_20m)

  # set AOI as a window in the image's CRS
  r.full<-rast(urls_10m[[1]]) # whole tile, only to get CRS and extent
  boundary<-st_bbox(st_transform(aoi_plots,st_crs(crs(r.full))))
  aoi_window<-ext(as.numeric(boundary[c("xmin","xmax","ymin","ymax")]))
  aoi_window<-extend(aoi_window,50) # add 50m buffer on every side
  aoi_window<-terra::intersect(aoi_window,ext(r.full)) # keep the window inside the tile

  # read, resample, and save (try up to 5 times if the remote read drops)
  done<-FALSE
  scale.ok<-FALSE

  for (attempt in 1:5){
    done<-tryCatch({
      # read only the AOI window of each band
      r10<-rast(urls_10m,win=aoi_window,snap="out")
      r20<-rast(urls_20m,win=aoi_window,snap="out")

      # check that terra applied the scale/offset (so values are reflectance, same as the plot values)
      sc<-rbind(scoff(r10),scoff(r20))
      scale.ok<-all(abs(sc[,1]-0.0001)<1e-9) & all(abs(sc[,2]+0.1)<1e-9)

      if (scale.ok){
        # name each layer by band # (end of the filename, e.g. B04.tif -> B04)
        names(r10)<-sub("\\.tif$","",basename(urls_10m))
        names(r20)<-sub("\\.tif$","",basename(urls_20m))

        # put the 20m bands on the 10m grid and stack everything in band_order
        r20<-resample(r20,r10,method="near")
        r_stack<-c(r10,r20)[[band_order]]
        names(r_stack)<-band_layer_names

        # save one stacked file for this image
        writeRaster(r_stack,out.tmp,overwrite=TRUE,gdal=c("COMPRESS=DEFLATE"))
        file.rename(out.tmp,out.file)
      }
      TRUE}, # finished without an error
      error=function(e){
        message("  error: ",conditionMessage(e))
        FALSE
      })

    if (done) break
    message("Read/save failed for ",feat$id," attempt ",attempt," of 5, trying again...")
    Sys.sleep(5)
  }

  stopifnot("could not read/save this image after 5 attempts -- rerun the loop to try again or check the file"=done)
  stopifnot("scale/offset does not seem to have been applied, values may not be reflectance...expected 0.0001 scale and -0.1 offset OR scale/offset not readable"=scale.ok)

  message("Saved ",season.yr," ",feat$id," (",i," of ",length(img.aoi.pick$features),")")
}

# Step 7: save band metadata ============================================
feat_meta<-img.selected$features[[1]]

band_meta<-data.frame()

for (b in band_order){
  # get STAC name (ex. B08 = nir)
  asset<-names(band_codes)[band_codes==b]

  # get band info from the STAC item
  asset_info<-feat_meta$asset[[asset]]
  info<-asset_info$`eo:bands`[[1]]

  # get the metadata we want, or fill with NA if it's missing
  common.name<-ifelse(is.null(info$common_name),NA,info$common_name)
  center.nm<-ifelse(is.null(info$center_wavelength),NA,info$center_wavelength*1000) # converts um to nm
  fwhm.nm<-ifelse(is.null(info$full_width_half_max),NA,info$full_width_half_max*1000) # converts um to nm

  # check the native band resolutions
  res.m<-abs(asset_info$`proj:transform`[[1]])

  band_meta<-rbind(band_meta,data.frame(
    band_code=b,
    asset_name=asset,
    common_name=common.name,
    center_nm=center.nm,
    fwhm_nm=fwhm.nm,
    native_res_m=res.m,
    expected_res_m=ifelse(asset %in% bands_10m,10,20),
    resampled_res_m=10,
    layer_name=band_layer_names[band_order==b]))
}

# check that STAC resolutions match 10/20m band groups we used for resampling
if (anyNA(band_meta$native_res_m)) message("Native resoltuion not found for some bands, check band_meta")
stopifnot("STAC native resolution doesn't match bands_10m/bands_20m grouping"=
            all(band_meta$native_res_m==band_meta$expected_res_m,na.rm=TRUE))

# get saved resolution + layer names from an actual saved file
saved.files<-list.files(sentinel.out,pattern="_AOI\\.tif$",full.names=TRUE)
r.check<-rast(saved.files[1])
stopifnot("saved layer names don't match band_layer_names"=all(names(r.check)==band_layer_names))

band_meta$saved_res_m<-res(r.check)[1]
band_meta$resampled<-band_meta$native_res_m!=band_meta$saved_res_m

band_meta

##### ***Export band metadata here*** ####
write.csv(band_meta,file.path(spatial.exports,"band_metadata.csv"),row.names=FALSE)

# (mosaic tiles function example) ====================================
## note: currently only stand-in code for when AOI crosses multiple tiles and needs to be tested before trusting -- leave commented out for now but theoretically should not cause any issues if only one tile for AOI
# (only does anything if the AOI spans multiple tiles; single-tile dates are skipped)
# sample.keys<-selected.all%>%distinct(sampledate,final_id)
#
# for (d in unique(sample.keys$sampledate)){
#   ids.d<-sample.keys$final_id[sample.keys$sampledate==d]
#   if(length(ids.d)==1) next # only one tile for this date, nothing to mosaic
#
#   out.file<-file.path(sentinel.out,paste0("mosaic_",d,"_AOI.tif"))
#   if(file.exists(out.file)) next
#
#   files<-file.path(sentinel.out,paste0(ids.d,"_AOI.tif"))
#   stopifnot("a tile file is missing, rerun Step 5"=all(file.exists(files)))
#
#   m<-mosaic(sprc(lapply(files,rast)),fun="first") # tiles overlap a little, "first" keeps one value there
#   names(m)<-band_order
#   writeRaster(m,out.file,overwrite=TRUE)
#   message("Mosaicked ",length(ids.d)," tiles for ",d)
# }

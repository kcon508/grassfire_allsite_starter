######## Extracting and Matching Sampling Dates ##########
# Use this script in to match field sampling dates with available Sentinel satellite images
# Change path to OneDrive path local connection here:
local.path<-setwd(rstudioapi::getActiveProject())

# Current 2 Dec 2026
# Kathleen Condon kcondon@illinois.edu

# prereqs: 
# 1. have fuel data from converting biomass to fuel properties (xxxx_all_fuel_properties.csv) including lat/long

library(rstac)
library(terra)
library(sf)
library(tidyverse)
library(maps) # (for viz only)

#### files setup ===================
## get project (GitHub) path
local.path<-rstudioapi::getActiveProject()

## sharepoint/onedrive/google path
online.path<-"/Users/Kathy/OneDrive - University of Illinois - Urbana/grassfire_starter"

## set up path to SharePoint/Google Drive (wherever the project ends up -- in personal sharepoint for now)
spatial.exports<-paste0(online.path,"/spatial_data/Sentinel2")
dir.create(spatial.exports,recursive=TRUE)

## choose data to run
fuels.processed<-paste0(local.path,"/shared_data/processed")

# TX data & UTM 
# utm_code<-32613 # 32613 = UTM Zone 13N (Colorado, Texas)
# dat<-read.csv(paste0(fuels.processed,"/dstx_all_fuel_properties.csv"))
# study.shorthand<-"dstx"

# KS data & UTM 
utm_code<-32614 # 32614 = UTM Zone 14N (Kansas)
dat<-read.csv(paste0(fuels.processed,"/jhks_all_fuel_properties.csv"))
study.shorthand<-"jhks"
glimpse(dat)

## chose season to run
season.pick<-"summer_2026"

#### set AOI ===================
## quick viz of plot locations
plot_map<-st_as_sf(dat,coords=c("longitude","latitude"),crs=4326)
states<-ggplot2::map_data("state")
plot.check<-ggplot()+
  geom_polygon(data=states,
               aes(x=long,y=lat,group=group),
               fill=NA,color="red",linewidth=0.25)+
  geom_sf(data=plot_map,size=2,color="darkgreen")+
  coord_sf(crs=4326,
           xlim=range(dat$longitude)+c(-0.5,0.5),
           ylim=range(dat$latitude)+c(-0.5,0.5))+
  labs(title="Plot Locations",x="Longitude",y="Latitude")+
  theme_minimal()
plot.check

## AOI based on plot locations
utm_zone<-utm_code
aoi_buffer_m<-1000 # buffer around outermost plots (meters)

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

### check AOI on plots
plot.check+
  geom_sf(data=aoi_plots,fill=NA,color="blue",linewidth=0.7)+
  coord_sf(crs=4326,
           xlim=range(dat$longitude)+c(-0.5,0.5),
           ylim=range(dat$latitude)+c(-0.5,0.5))

#### **** set up sat. search for images w/i tile/date range ===================
## do a little set up if these need to change -- 
date.limit<-10 # buffer for searching dates for before/after earliest/latest field collection date (must stay > max.gap)
max.gap<-7 # max allowed gap between field collection date and linked sat. image

## identify the dates
dates<-dat%>%
  group_by(year,season)%>%
  # get earliest/latest sampling dates (± limit buffer set)
  dplyr::summarise(
    min.date=min(as.Date(field_sample_date_ymd,
                         format="%Y-%m-%d")-date.limit),
    max.date=max(as.Date(field_sample_date_ymd,
                         format="%Y-%m-%d")+date.limit))
search.dates<-dates%>%
  ungroup()%>%
  # save in correct format for search code -- including time
  mutate(ranges=paste0(min.date,"T00:00:00Z/",max.date,"T23:59:59Z"))%>%
  # set up sample/yr identifier
  mutate(season.yr=paste0(season,"_",year))

# pull out just sample/yr identifier + ranges values
ranges<-setNames(search.dates$ranges,search.dates$season.yr)

#### **** run sat. search loop to get img options ================
stac.source<-stac("https://earth-search.aws.element84.com/v1")
str(stac.source)

img.options<-stac.source%>%
  # set search parameters
  stac_search(
    collections="sentinel-2-c1-l2a", # use L2A (c1 = collection 1 -- updated data)
    # collections="sentinel_2_l2a", # this L2A will be phased out as collection 1 is updated
    bbox=as.numeric(st_bbox(aoi_plots)), # input our area of interest
    datetime=ranges[[season.pick]], # from selecting above
    limit=999)%>%
  # send the search request
  post_request()%>%
  items_fetch()

## check the images pulled from the search ##
n.imgs<-length(img.options$features)
stopifnot(n.imgs>0)
n.imgs

## setup and run loop to get img info ##
check<-data.frame(
  id=character(n.imgs),
  tile=character(n.imgs),
  date=as.Date(NA),
  plots_in_tile=NA_integer_)

plot_tiles_list<-vector("list",n.imgs)

for (i in 1:n.imgs){
  # one image at a time -- working in features
  img.features<-img.options$features[[i]]
  
  # get image info
  check$id[i]<-img.features$id
  check$tile[i]<-img.features$properties$`grid:code`
  check$date[i]<-as.Date(substr(img.features$properties$datetime,1,10)) # first 10 digits only are date, rest is time
  
  # get tile size/coordinates
  coords<-matrix(unlist(img.features$geometry$coordinates),ncol=2,byrow=TRUE)
  tile.poly<-st_sfc(st_polygon(list(coords)),crs=4326)
  
  # check which plots fall inside this tile in this img
  inside<-lengths(st_intersects(plot_map,tile.poly))>0
  check$plots_in_tile[i]<-sum(inside)
  if (any(inside)){
    plot_tiles_list[[i]]<-data.frame(id=img.features$id,
                                     plot_id=plot_map$plot_id[inside])}
  
}

# save the info to footprint table of to match img ID and plot ID
plot_tiles_list<-bind_rows(plot_tiles_list)

## check tiles and keep best coverage ##
tile_plots<-plot_tiles_list%>%
  left_join(check%>%select(id,tile),by="id")%>%
  distinct(tile,plot_id)

main_tile<-tile_plots%>%
  count(tile)%>%
  slice_max(n,n=1)%>%
  pull(tile)

plots_missing_from_main<-setdiff(unique(plot_map$plot_id),
                                 tile_plots$plot_id[tile_plots$tile==main_tile])

plots_missing_from_main # character(0) means main tile works for all plots

tile_plots%>%
  filter(plot_id %in% plots_missing_from_main) # 0 rows means main tile works for all 

## filter tile(s) to keep and update plot_tiles_list ##
# merge the main tile with any additional tiles that are needed from plots outside
tile.keep<-union(main_tile,tile_plots%>%
                   filter(plot_id %in% plots_missing_from_main)%>%
                   pull(tile)%>%
                   unique())

ids_keep<-check$id[check$tile %in% tile.keep & check$plots_in_tile>0]

# update the plot-tile list & filter images to only keep those from the tiles we want
plot_tiles_keep<-plot_tiles_list%>%
  filter(id %in% ids_keep)

img.options.filter<-items_filter(img.options, id %in% ids_keep) # items_filter is rstac filter function

## check filter worked correctly ##
length(img.options.filter$features)
length(ids_keep) # should match 

setdiff(plot_map$plot_id,plot_tiles_keep$plot_id) # should be character(0) when all plots are covered by some tile that we kept

#### **** run cloud checks @ plot level ================
## settings for plot/img checks ##
plot.buffer<-20 # set buffer (in meters) around each plot's location (change if plots are larger -- SCL is 20m resolution)
bad.scl<-c(0,1,3,7,8,9,10,11) # SCL classes that "fail" the img for the plot

## save plot locations as terra vector ##
plots.vect<-vect(plot_map[,"plot_id"])

## reset img length to the filtered options ##
n.imgs<-length(img.options.filter$features)

## set empty dataframe & fill w/ loop ##
cloud<-data.frame(
  id=character(n.imgs),
  tile=character(n.imgs),
  date=as.Date(NA),
  tile_cloud_perc=NA_real_,
  n_plots=NA_integer_,
  plots_bad_n=NA_integer_,
  plots_bad_perc=NA_real_)

plot.cloud.list<-vector("list",n.imgs) # list to add to w/ each plot check

for (i in 1:n.imgs){
  # one image at a time-- still working in features
  img.features<-img.options.filter$features[[i]]
  
  # get image info
  cloud$id[i]<-img.features$id
  cloud$tile[i]<-img.features$properties$`grid:code`
  cloud$date[i]<-as.Date(substr(img.features$properties$datetime,1,10)) # first 10 digits only
  cloud$tile_cloud_perc[i]<-img.features$properties$`eo:cloud_cover` # keeps whole tile cloud coverage (for reference)
  
  # check plots that are inside of this tile
  ids.here<-plot_tiles_keep$plot_id[plot_tiles_keep$id==cloud$id[i]]
  pts<-plots.vect[plots.vect$plot_id %in% ids.here,]
  cloud$n_plots[i]<-nrow(pts)
  
  # read in scl layer and check overlap of plots (w/ buffer) and scl pixels
  scl<-rast(img.features$assets$scl$href)
  pts.buf<-buffer(project(pts,crs(scl)),width=plot.buffer)
  
  # check if plot buffer falls outside of scl raster and stop if so
  e<-ext(pts.buf)
  r<-ext(scl)
  
  if(e$xmin<r$xmin | e$xmax>r$xmax | e$ymin<r$ymin | e$ymax>r$ymax){
    stop("img ",i," (",cloud$id[i],"): plot buffer extends past SCL raster")}
  
  # continue with scl layer 
  scl<-crop(scl,ext(pts.buf),snap="out") # only looks at the window around the plots
  ex<-terra::extract(scl,pts.buf,touches=TRUE) # extract to look at scl pixels that overlap with plot's buffered area
  names(ex)[1]<-"ID" # first part of ex table is the row number of the plot within pts/pts.buf (# of the plot in this tile, ≠ plot_id)
  names(ex)[2]<-"scl" # second part of the ex table is the scl value
  
  # check if any plots had no pixels and stop if so
  no.pix<-setdiff(seq_len(nrow(pts)),unique(ex$ID))
  
  if (length(no.pix)>0){
    stop("img ",i," (",cloud$id[i],"): no SCL pixels for plots ",
         paste(pts$plot_id[no.pix],collapse=", "))}
  
  # flag plots if ANY of the scl pixels are NA, cloud, shadow, or snow
  flag<-ex%>%
    group_by(ID)%>%
    dplyr::summarise(bad=any(is.na(scl)|scl %in% bad.scl),
                     .groups="drop")%>%
    mutate(plot_id=pts$plot_id[ID], # change row number to real plot_id
           id=cloud$id[i],
           date=cloud$date[i])%>%
    select(id,date,plot_id,bad)
  
  # check that there's one row per plot and stop if now
  if (nrow(flag)!=nrow(pts) | anyDuplicated(flag$plot_id)>0){
    stop("img ",i," (",cloud$id[i],"): flag table has ",nrow(flag),
         " rows for ",nrow(pts)," plots")}
  
  # save all the info
  plot.cloud.list[[i]]<-flag
  cloud$plots_bad_n[i]<-sum(flag$bad)
  cloud$plots_bad_perc[i]<-100*mean(flag$bad)
  
}

# combine the per-image plot tables into one long table with one row per image x plot
plot.cloud<-bind_rows(plot.cloud.list)

# check things look right
nrow(plot.cloud)==sum(cloud$n_plots) # want TRUE, every img has one row per plot
anyNA(plot.cloud$bad) # want FALSE, we want flags on all of the plots
anyDuplicated(plot.cloud[,c("id","plot_id")]) # want 0

# save dataframe for reference if needed later
dir.create(paste0(spatial.exports,"/cloud_checks"),showWarnings=FALSE)

cloud<-cloud[order(cloud$date,cloud$id),]
plot.cloud<-plot.cloud[order(plot.cloud$date,plot.cloud$id,plot.cloud$plot_id),]

##### Export cloud check reference dataframes here #####
write.csv(cloud,paste0(spatial.exports,"/cloud_checks/",study.shorthand,
                       "_c1_",season.pick,"_cloud_coverage.csv"),
          row.names=FALSE)
write.csv(plot.cloud,paste0(spatial.exports,"/cloud_checks/",study.shorthand,
                            "_c1_",season.pick,"_plot_cloud.csv"),
          row.names=FALSE)

# **** select sentinel data to download ==================================
## read in plot-level cloud data from exports of step 3
cloud.all<-read.csv(paste0(spatial.exports,"/cloud_checks/",study.shorthand,"_c1_",season.pick,"_plot_cloud.csv"))%>%
  mutate(plot_id=as.character(plot_id),
         date=as.Date(date,format="%Y-%m-%d"))
glimpse(cloud.all)

# keep only the images that are clear (no cloud, shadow, snow, or no data) at that plot
cloud<-cloud.all%>%
  filter(!bad)
glimpse(cloud)

## filter sampling dates to one season at a time -- one row per plot x sampling date ##
sample.dates<-dat%>%
  mutate(plot_id=as.character(plot_id),
         sampledate=as.Date(field_sample_date_ymd,format="%Y-%m-%d"),
         season.yr=paste0(season,"_",year))%>%
  filter(season.yr==season.pick)%>%
  distinct(plot_id,sampledate)%>%
  arrange(sampledate,plot_id)

# plots that were never checked (no coordinates or outside AOI) can't be matched -- look at them
sample.dates%>%filter(!plot_id %in% plot_map$plot_id)
sample.dates<-sample.dates%>%
  filter(plot_id %in% plot_map$plot_id) # save all plots that were checked

## set up loop to run through plot-visits and satellite date options ##
# add empty columns to fill
## closest clear date (clear = no cloud/shadow/snow/no data at that plot)
sample.dates$nearest_date<-as.Date(NA)
sample.dates$nearest_gap<-NA_real_
sample.dates$nearest_id<-NA_character_
## how many imgs (clear or not) cover the plot within max.gap -- used to explain failures
sample.dates$n_imgs_window<-NA_integer_

# loop through each plot-visit to fill in the closest clear satellite image
for (i in 1:nrow(sample.dates)){
  date<-sample.dates$sampledate[i]
  plot<-sample.dates$plot_id[i]
  
  ## all imgs covering this plot within max.gap (clear or not)
  all.plot<-cloud.all[cloud.all$plot_id==plot,]
  sample.dates$n_imgs_window[i]<-sum(abs(as.numeric(all.plot$date-date))<=max.gap)
  
  ## closest clear date for this plot
  clear.plot<-cloud[cloud$plot_id==plot,]
  gaps<-as.numeric(clear.plot$date-date) # negative = image before field date
  best<-order(abs(gaps),gaps,clear.plot$id)[1] # closest; ties go to the earlier image, then by id (repeatable). NA if no clear imgs
  sample.dates$nearest_date[i]<-clear.plot$date[best]
  sample.dates$nearest_gap[i]<-gaps[best]
  sample.dates$nearest_id[i]<-clear.plot$id[best]
}

# check NA's -- that would mean there is no clear satellite image for that plot all season
colSums(is.na(sample.dates))

## choose which satellite image to keep ##
sample.dates<-sample.dates%>%
  mutate(selected_id=case_when(
    # closest clear img is within max.gap of the sample date, good to use
    !is.na(nearest_gap) & abs(nearest_gap) <= max.gap ~ nearest_id,
    # OR if no clear img within max.gap, make a note to check manually later
    TRUE ~ "check_manually"))%>%
  mutate(selected_reason=case_when(
    !is.na(nearest_gap) & abs(nearest_gap) <= max.gap ~ "clear at plot within max.gap",
    n_imgs_window==0 ~ "check_manually: no img covers plot within max.gap",
    TRUE ~ "check_manually: all imgs within max.gap flagged at plot"))

# check for any more difficult plot-visits
table(sample.dates$selected_reason) # IF none say check manually, all is good -- run line below and skip manual code
# if any manual checks, continue to next part
sample.dates$final_id<-sample.dates$selected_id

# fix any missing difficult plot-visits -- check which ones need a manual decision and then make the decision
sample.dates%>%filter(selected_id=="check_manually")

# sample.dates<-sample.dates%>%
#   mutate(manual_id=case_when(
#     plot_id == "obs 67" & sampledate == "2024-11-21" ~ "S2A_T13TDE_20241101T175842_L2A",
#     plot_id == "obs 76" & sampledate == "2024-11-21" ~ "S2A_T13TDE_20241101T175842_L2A",
#     TRUE ~ NA_character_))%>%
#   mutate(final_id=case_when(
#     !is.na(manual_id) ~ manual_id,
#     is.na(manual_id) ~ selected_id))

#### **** do some manual checks ================
# checks: one row per plot-visit, nothing was lost
stopifnot(!anyDuplicated(sample.dates[,c("plot_id","sampledate")]),
          !anyNA(sample.dates$final_id))

# stop if any plot-visits still have no image assigned (resolve in manual_id above, then rerun from there)
n.manual<-sum(sample.dates$final_id=="check_manually")

if (n.manual>0){
  print(sample.dates%>%
          filter(final_id=="check_manually")%>%
          select(plot_id,sampledate,n_imgs_window,
                 nearest_date,nearest_gap,selected_reason))
  stop(n.manual," plot-date combos in ",season.pick,
       " still need a manual check -- fill in manual_id above, then rerun")
}

## to find image options for the plot -- use this filter
# cloud.all%>%filter(plot_id=="obs 67")%>%
#   arrange(date)
# cloud.all%>%filter(plot_id=="obs 76")%>%
#   arrange(date)

# check distribution of gap days (# of days between field sampling date and image)
table(sample.dates$nearest_gap) 

# check how many unique images are being saved to download from sentinel 
n_distinct(sample.dates$final_id[sample.dates$final_id!="check_manually"]) 

## export csv plot_id + sampledate vs. final_id key ##
# set filepath
selected.file<-paste0(spatial.exports,"/",study.shorthand,
                      "_c1_selected_sentinel_plot-visit_ids_all.csv")

# save season, plot, date, and sentinel ID to use
selected.new<-sample.dates%>%
  mutate(season_year=season.pick,
         field_sample_date_ymd=sampledate)%>%
  select(season_year,plot_id,field_sample_date_ymd,final_id,nearest_date,nearest_gap,selected_reason)

# do NOT overwrite file every export -- only replace rows that are in the current sample.dates check
## if the file already exists, filter out the rows that we just looked at only and overwrite those
if (file.exists(selected.file)){
  selected.all<-read.csv(selected.file)%>%
    mutate(plot_id=as.character(plot_id),
           field_sample_date_ymd=as.Date(field_sample_date_ymd,
                                         format="%Y-%m-%d"),
           nearest_date=as.Date(nearest_date,format="%Y-%m-%d"))%>%
    filter(season_year!=season.pick)%>%
    bind_rows(selected.new)
} else { # if the file doesn't exist yet, start it with the rows we just looked at
  selected.all<-selected.new
}

selected.all<-selected.all%>%
  arrange(field_sample_date_ymd,plot_id)

##### Export all plot/dates selected sentinel images file here #####
write.csv(selected.all,selected.file,row.names=FALSE)
table(selected.all$season_year) # check rows of each season so far

# Step 5: checks ==================================
# plot-visits per season, plots per season, and visits per plot
selected.checks<-selected.all%>%
  group_by(season_year)%>%
  summarise(visits=n(),
            plots=n_distinct(plot_id),
            dates=n_distinct(field_sample_date_ymd),
            max_visits_per_plot=max(table(plot_id)),
            n_manual=sum(final_id=="check_manually"),
            .groups="drop")
selected.checks

# join with what fuel had before the filters (to see what dropped out)
fuel.summary<-dat%>%
  mutate(plot_id=as.character(plot_id),season_year=paste0(season,"_",year))%>%
  distinct(season_year,plot_id,field_sample_date_ymd)%>%
  count(season_year,name="visits_in_fuel")

comparison.checks<-merge(selected.checks,fuel.summary,by="season_year")%>%
  mutate(lost_from_og_fuels=visits-visits_in_fuel)

comparison.checks

# check which plots were lost from fuel (if any missing -- if none missing, will error) 
bb<-st_bbox(aoi_plots)

# dat%>%
#   mutate(plot_id=as.character(plot_id),season_year=paste0(season,"_",year))%>%
#   distinct(season_year,plot_id)%>%
#   arrange(season_year,plot_id)%>%
#   mutate(reason=case_when(
#     !between(longitude,bb[["xmin"]],bb[["xmax"]]) &
#       !between(latitude,bb[["ymin"]],bb[["ymax"]]) ~ "outside AOI (lon and lat)",
#     !between(longitude,bb[["xmin"]],bb[["xmax"]]) ~ "outside AOI (lon)",
#     !between(latitude,bb[["ymin"]],bb[["ymax"]]) ~ "outside AOI (lat)",
#     TRUE ~ "inside AOI box, check ID/type mismatch"))

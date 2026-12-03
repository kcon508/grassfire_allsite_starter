############ Biomass to Fuel Data Conversions ##############
# This script checks biomass data, converts biomass to g/m2 and calculates fuel variables from biomass (litter, 1hr fuels, live herbaceous, and fuelbed depth)

# contact: kcondon@illinois.edu
# 2 Dec 2026

dat<-read.csv("cleanup/int_data/su26_tx_epibio.csv")
study_short<-"dstx"
glimpse(dat)

# dat<-read.csv("cleanup/int_data/su26_ks_epibio.csv")
# study_short<-"jhks"
# glimpse(dat)

#### Plot Averaged Biomass ==============================
biomass_fuels <- dat %>%
  # calculate clip area (75cm length x 25 or 50cm plotsize width)
  mutate(clip_area_m2 = (75*plot_size_cm)/10000)%>%
  # convert fuel data to g/m2
  mutate(
    # total biomass (divide by clip area)
    obs_biomass_g_m2 = standing_dry_g/clip_area_m2,
    # litter (divide by clip area)
    litter = litter_dry_g/clip_area_m2,
    # live herb (green biomass only)
    live_herb_load = (standing_dry_g*prop_green/100)/clip_area_m2,
    # dead 1hr (non-green biomass only)
    dead_1H_load = (standing_dry_g*(100-prop_green)/100)/clip_area_m2,
    # fuelbed depth (heights averaged -- note check above sees that 0's and NA's are different)
    fuelbed_depth = rowMeans(pick(starts_with("stand_height_")),na.rm=TRUE),
    # fuelbed depth in ft
    fuelbed_depth_ft = fuelbed_depth/30.48,
    # litter depth (averaged -- note more NA's in litter than standheights, but still 0's so we'll drop NA's)
    litter_depth = rowMeans(pick(starts_with("lit_height_")),na.rm=TRUE),
    # litter depth in ft
    litter_depth_ft = litter_depth/30.48)%>%
  # replace NaN's from row wise sums to NA
  mutate(across(where(is.numeric), ~replace(., is.nan(.), NA)))

biomass_summary <- biomass_fuels%>%
  group_by(plot_id, season, year)%>%
  dplyr::summarise(
    #### a bunch of plot info
    # subplots per plot
    n_subplots = n(),
    # distinct sampling dates
    n_sample_dates = n_distinct(sample_date_ymd,na.rm=TRUE),
    # subplot w/ biomass
    n_obs_biomass = sum(!is.na(obs_biomass_g_m2)), 
    # earliest collection date (used if plot has multiples)
    start_date = min(as.Date(sample_date_ymd,format="%Y-%m-%d"),na.rm=TRUE), 
    # latest collection date (used if plot has multiples)
    end_date = max(as.Date(sample_date_ymd,format="%Y-%m-%d"),na.rm=TRUE),
    # middle date b/t earliest and latest OR the single date if there were not multiple collection dates
    field_sample_date_ymd = start_date + (end_date-start_date)/2,
    # distinct latitudes
    n_lat = sum(!is.na(lat_plot_location)),
    # distinct longitudes
    n_lon = sum(!is.na(long_plot_location)),
    # average lat.
    latitude = mean(lat_plot_location),
    # average long.
    longitude =mean(long_plot_location),
    
    #### add fuel calculations
    # averaged biomass across subsamples IF multiple clips/weights per plot
    mean_obs_biomass_g_m2 = mean(obs_biomass_g_m2,na.rm=TRUE),
    # litter gm-2
    mean_litter = mean(litter,na.rm=TRUE),
    # dead-1h gm-2
    mean_dead_1H_load = mean(dead_1H_load,na.rm=TRUE),
    # live herb gm-2
    mean_live_herb_load = mean(live_herb_load,na.rm=TRUE),
    # depth in cm
    mean_fuelbed_depth = mean(fuelbed_depth,na.rm=TRUE),
    # depth in ft
    mean_fuelbed_depth_ft = mean(fuelbed_depth_ft,na.rm=TRUE),
    # litter depth cm
    mean_litter_depth = mean(litter_depth,na.rm=TRUE),
    # litter depth in ft
    mean_litter_depth_ft = mean(litter_depth_ft,na.rm=TRUE),
    # add study label
    study_shorthand=study_short)%>%
  mutate(across(where(is.numeric), ~ replace(., is.nan(.), NA)))

glimpse(biomass_summary)

## do some little checks
biomass_old<-dat
# did a lot of rows get collapsed together? (subplots averged)
nrow(dat)-nrow(biomass_summary) 
# did any plots have multiple locations?
biomass_summary%>%
  filter(n_lat>1 | n_lon>1)
# did any plots have multiple dates? ***check 11-B 6 plot label duplicate!***
biomass_summary%>%
  filter(n_sample_dates>1)
# check sum stats for anything else weird -- date ranges, lat/lon ranges, # of subplots, high/low fuel loads or depths
summary(biomass_summary)


#### Export data ==============================
write.csv(biomass_summary,paste0("shared_data/processed/",study_short,"_all_fuel_properties.csv"), row.names=FALSE)

#### Export metadata ==============================
# metadat <- tibble(column = names(biomass_summary)) %>%
#   mutate(
#     description = case_match(
#       column,
#       "plot_id" ~ "plot number w/ management unit",
#       "season" ~ "season of sampling; summer = July, fall = October/November",
#       "year" ~ "year of sampling",
#       "n_subplots" ~ "total number of subplots that a plot had",
#       "n_sample_dates" ~ "number of distinct sample dates from data collection (usually 1, sometimes 2 when subplots sampled on different dates, often 1-4 days gap when any)",
#       "n_obs_biomass" ~ "number of subplots with biomass measurements",
#       "start_date" ~ "date of earliest collection",
#       "end_date" ~ "date of latest collection",
#       "field_sample_date_ymd" ~ "midpoint between start_date and end_date collection dates (when only 1 date, this is the same as sampledate",
#       "n_lat" ~ "number of different latitudes recorded for each plot",
#       "n_lon" ~ "number of different longitudes recorded for each plot",
#       "latitude" ~ "plot latitude (averaged if location shifted)",
#       "longitude" ~ "plot longitude (averaged if location shifted)",
#       "mean_obs_biomass_g_m2" ~ "mean observed biomass (g/m2) -- average of subplots (including on different dates but same season/yr)",
#       "mean_litter" ~ "mean litter biomass (g/m2)",
#       "mean_dead_1H_load" ~ "mean dead 1-hour fuel load (g/m2)",
#       "mean_live_herb_load" ~ "mean live herbaceous biomass (g/m2)",
#       "mean_fuelbed_depth" ~ "mean fuelbed depth (cm)",
#       "mean_fuelbed_depth_ft" ~ "mean fuelbed depth (ft)",
#       "mean_litter_depth" ~ "mean litter depth (cm)",
#       "mean_litter_depth_ft" ~ "mean litter depth (ft)",
#       "study_shorthand" ~ "project shorthand title",
#       .default = NA_character_
#     )
#   )
# 
# # write.csv(metadat, "shared_data/processed/all_fuel_properties_metadata.csv", row.names = FALSE)






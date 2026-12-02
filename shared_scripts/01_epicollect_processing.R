############ Access and Download Epicollect Data ##############
# This script is currently a placeholder for updating to access Epicollect data directly from project.
# Steps in this script should download data from online project (so manual downloads are not required and we can timestamp when data was taken) and compare new downloads w/ previous versions to identify new rows.
# contact: kcondon@illinois.edu
# 2026 Dec 02

####### placeholder online access code -- note raw data should be downloaded as "epicollect_raw_XXXXXXXX.csv" (filled w/ current 8-digit date) into shared_data/raw 

# library(httr)
# library(jsonlite) # if needing json format
# 
# cID<-"999"      # client ID
# secret<- "F00HaHa00G" # client secret
# proj.slug<- "YourProjectSlug" # project slug
# form.ref<- "YourFormRef" # form reference
# branch.ref<- "YourFromRef+BranchExtension" # branch reference
# 
# res <- POST("https://five.epicollect.net/api/oauth/token",
#             body = list(grant_type = "client_credentials",
#                         client_id = cID,
#                         client_secret = secret))
# http_status(res)
# token <- content(res)$access_token
# 
# # url.form<- paste("https://five.epicollect.net/api/export/entries/", proj.slug, "?map_index=0&form_ref=", form.ref, "&format=json", sep= "") ## if using json
# url.form<- paste("https://five.epicollect.net/api/export/entries/", proj.slug, "?map_index=0&form_ref=", form.ref, "&format=csv&headers=true", sep= "")
# 
# res1<- GET(url.form, add_headers("Authorization" = paste("Bearer", token)))
# http_status(res1)
# # ct1<- fromJSON(rawToChar(content(res1))) ## if using json
# ct1<- read.csv(res1$url)
# str(ct1)
# 
# # url.branch<- paste("https://five.epicollect.net/api/export/entries/", proj.slug, "?map_index=0&branch_ref=", branch.ref, "&format=json&per_page=500", sep= "") ## if using json; pushing max number of records from default 50 to 500
# url.branch<- paste("https://five.epicollect.net/api/export/entries/", proj.slug, "?map_index=0&branch_ref=", branch.ref, "&format=csv&headers=true", sep= "")
# 
# res2<- GET(url.branch, add_headers("Authorization" = paste("Bearer", token)))
# http_status(res2)
# ct2<- read.csv(res2$url)
# # ct2<- fromJSON(rawToChar(content(res2))) ## if using json
# str(ct2)

### temporary manual access
library(jsonlite)
library(tidyverse)

initial<-read.csv("shared_data/raw/epicollect_raw_12022026.csv",header=TRUE,check.names=FALSE)
glimpse(initial)

# extract lat/long from epicollect + plot ID's
cleanup<-initial%>%
  rename(
    "grazing_severity"=`14_If_ungulate_grazi`,
    "soil_surf_crown_hits"=`31_Soil_surface_crow`)%>%
  filter(!ec5_uuid %in% c(
    # test entries
    "f39797e3-be6e-421f-9022-711fbe632b60",
    "2ae28f5d-45e6-4ca4-a350-3988bce6ac40"
  ))
  
glimpse(cleanup)

table(cleanup$site_name_common, useNA = "ifany")
table(cleanup$site_name_other, useNA = "ifany")
table(cleanup$UTM_Zone_plot_location, useNA = "ifany")

cleanup<-cleanup%>%
  mutate(site_name_clean=case_when(
    site_name_common %in% c("Boulder","Rita Blanca") ~ site_name_common,
    site_name_other %in% c("boulder","Boulder") ~ "Boulder",
    site_name_other %in% c("Konza","Komza") ~ "Konza",
    site_name_other == "Kiowa" ~ "Kiowa",
    site_name_other == "RB" ~ "Rita Blanca",
    site_name_other %in% c("Salina","Saline") ~ "Saline",
    TRUE ~ NA))

cleanup%>%
  filter(is.na(site_name_clean)) # none left

# get stand height, litter height
calcs.check<-cleanup%>%
  mutate(stand_av=rowSums(select(.,stand_height_1,stand_height_2,stand_height_3,stand_height_4),na.rm = FALSE)/4)%>%
  mutate(litter_av=rowSums(select(.,lit_height_1,lit_height_2,lit_height_3,lit_height_4),na.rm = FALSE)/4)
calcs.check

calcs.check%>%
  filter(is.na(stand_av)|is.na(litter_av)) # no missing litter or stand measurements

calcs<-calcs.check


# check sample dates vs. record dates
glimpse(calcs)

dates<-calcs%>%
  mutate(sample_date_corrected=lubridate::dmy(sample_date))

dates.check<-dates%>%
  mutate(created_date=as.Date(lubridate::ymd_hms(created_at)),
         days_diff=(created_date-sample_date_corrected))%>%
  filter(days_diff != 0) # only 1 row w/ 1 day difference -- that's fine
dates.check

view(dates)
# export (only slightly) cleaner csv
write.csv(dates,file="shared_data/processed/epicollect_12022026_basic_clean.csv",row.names=FALSE)
view(dates)

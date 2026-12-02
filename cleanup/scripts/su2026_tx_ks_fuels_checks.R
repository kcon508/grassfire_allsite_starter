####### Biomass Cleanup ##########
# This script is a quick clean/check of summer 2026 biomass data from TX and KS

library(tidyverse)
library(rstatix)

### TX ========
# -- combine epicollect info and biomass data
epi.dat<-read.csv("shared_data/processed/epicollect_12022026_basic_clean.csv")%>%
  rename("site_name"="site_name_clean")
glimpse(epi.dat)

biomass.dat<-read.csv("shared_data/raw/su26_schwilk_biomass.csv")
glimpse(biomass.dat)

# merge locations w/ biomass
tx.dat<-merge(biomass.dat,epi.dat,by=c("ec5_uuid"))
glimpse(tx.dat)

# check any notes
tx.notes<-tx.dat%>%
  filter(!is.na(plot_notes), plot_notes !="")
tx.notes ## -- none concerning

## reformat and export
tx.re<-tx.dat%>%
  mutate(sample_date_ymd=as.Date(sample_date_corrected,format="%Y-%m-%d"))%>%
  mutate(
    site_name=site_name,
    plot_id=paste0(mgmt_unit_name," ",plot_number),
    subplot=NA,
    year=year(sample_date_ymd),
    season=case_when(month(sample_date_ymd) %in% c(5:8) ~ "summer",
                     month(sample_date_ymd) %in% c(9:12) ~ "fall",
                     TRUE ~ "check_date"),
    plot_size_cm=50)%>%
  rename(standing_dry_g=mass.standing,
         litter_dry_g=mass.litter,
         prop_green=perc_standing_green,
         NDVI=ndvi,
         stand_av_cm=stand_av,
         litter_av_cm=litter_av)%>%
  select(!c(sample_date_corrected,site_name_common,site_name_other))
glimpse(tx.re)

write.csv(tx.re,"cleanup/int_data/su26_tx_epibio.csv",row.names=FALSE)

# check extreme values
litter.out<-tx.dat%>%
  identify_outliers(mass.litter)%>%
  mutate(outlier_var="litter_mass")
litter.out # 3a67ea91-8060-4573-96a2-b8c8aee73152 is outlier but not extreme (mass.litter = 166.33)

standing.out<-tx.dat%>%
  identify_outliers(mass.standing)%>%
  mutate(outlier_var="standing_mass")
standing.out # 877525ce-a6d3-4118-95a2-9db55e6dbbfd is outlier but not extreme (mass.standing = 241.77)

stand.height.out<-tx.dat%>%
  identify_outliers(stand_av)%>%
  mutate(outlier_var="stand_height")
stand.height.out # 0a614c89-1113-4c3d-93dc-1bda350d22b0 (29.25), 40eb5eff-b070-4a47-8592-b0308e31d788 (22.00), 51b34e52-8e5b-4c90-9066-ec2a7fc2b836 (22.25), 877525ce-a6d3-4118-95a2-9db55e6dbbfd (23.00), a0f9d141-5ad1-4664-ac38-778a156d4f1e (26.25) all outliers but not extreme

fuel_outs<-bind_rows(litter.out,standing.out,stand.height.out)
glimpse(fuel_outs)
write.csv(fuel_outs,"cleanup/int_data/su26_tx_fuel_outliers.csv",row.names=FALSE)

### KS =======
ks.biomass<-read.csv("shared_data/raw/su26_henn_biomass.csv")%>%
  rename("plot_number"="plot_id")%>%
  mutate("plot_id"=paste0(management_unit," ",plot_number))
ks.key<-read.csv("shared_data/raw/su26_henn_biomass_entry_key.csv")%>%
  mutate("plot_id"=paste0(management_unit," ",plot_number))

glimpse(ks.biomass)
glimpse(ks.key)

# check any missing plots from key/duplicates in biomass?
ks.check<-ks.key%>%
  distinct(plot_id)%>%
  left_join(ks.biomass%>%
              group_by(plot_id)%>%
              summarise(stand=any(sample_type=="stand"),
                        litter=any(sample_type=="litter"),
                        .groups="drop"),
            by="plot_id")%>%
  mutate(stand=coalesce(stand,FALSE),
         litter=coalesce(litter,FALSE))%>%
  filter(!stand|!litter)

ks.check

ks.biomass %>%
  group_by(site_name)%>%
  count(plot_id,sample_type)%>%
  filter(n>1)


ks.wide<-ks.biomass%>%
  pivot_wider(names_from=sample_type,values_from=c(dry_mass_g,Notes),
              values_fn=list(dry_mass_g=sum,
                             Notes=function(x) paste(unique(x[!is.na(x)&x!=""]),collapse="; ")))

str(ks.biomass)
str(ks.wide)
str(ks.key)

# 70 plots --> 69 -- something is assigned wrong plot #
ks.check<-ks.key%>%
  distinct(plot_id)%>%
  anti_join(ks.wide%>%distinct(plot_id),by="plot_id") # Spb 3
ks.check

ks.check<-ks.key%>%
  distinct(plot_id)%>%
  left_join(ks.wide%>%select(plot_id,dry_mass_g_stand,dry_mass_g_litter),by="plot_id")%>%
  filter(is.na(dry_mass_g_stand)|is.na(dry_mass_g_litter))
ks.check # N 43 missing standing, S 7 missing litter, Spb 3 missing both

## duplicated were Sub 3 litter, Sub 3 stand (so Spb probabaly are actually one of those) and 
## N45 stand (one of those is N43), and S 17 litter (one of those is probably S7)

## checks the rows again
ks.fix<-ks.biomass%>%
  filter(plot_id %in% c("Sub 3","Spb 3","N 45","N 43","S 17","S 7"))
ks.fix ## these are not intuitive, might need to go check bags

ks.temp<-ks.biomass%>%
  filter(!plot_id %in% c("Sub 3","Spb 3","N 45","N 43","S 17","S 7"))

ks.wide.temp<-ks.temp%>%
  pivot_wider(names_from=sample_type,values_from=c(dry_mass_g,Notes),
                          values_fn=list(Notes=function(x) paste(unique(x[!is.na(x)&x!=""]),collapse="; "))) # 64 rows

intersect(names(ks.wide.temp),names(ks.key))

ks.biomass.info<-merge(ks.wide.temp,ks.key,by=c("plot_number","management_unit","plot_id","site_name"))%>%
  mutate(sample_date_corrected=as.Date(sample_date,format="%d/%m/%Y"))%>%
  rename(mgmt_unit_name=management_unit) # 64 rows

glimpse(ks.biomass.info)
glimpse(epi.dat)
intersect(names(ks.biomass.info),names(epi.dat))

ks.dat<-merge(ks.biomass.info,epi.dat,by=c("plot_number","mgmt_unit_name","site_name","sample_date","sample_date_corrected"))

glimpse(ks.dat) # 64 rows 

# check any notes
view(ks.dat%>%
  filter(!is.na(plot_notes), plot_notes !="")) # some disturbance notes -- but disturbance column is noted, so fine to leave

# check any weighing notes
ks.dat%>%
  filter(!is.na(Notes_stand), Notes_stand !="") 
ks.dat%>%
  filter(!is.na(Notes_litter), Notes_litter !="") # all about rocks/sticks -- okay to leave

# reformat and export
ks.re<-ks.dat%>%
  mutate(sample_date_ymd=as.Date(sample_date_corrected,format="%Y-%m-%d"))%>%
  mutate(
    subplot=NA,
    year=year(sample_date_ymd),
    season=case_when(month(sample_date_ymd) %in% c(5:8) ~ "summer",
                     month(sample_date_ymd) %in% c(9:12) ~ "fall",
                     TRUE ~ "check_date"),
    plot_size_cm=50)%>%
  rename(standing_dry_g=dry_mass_g_stand,
         litter_dry_g=dry_mass_g_litter,prop_green=perc_standing_green,
         NDVI=ndvi,
         stand_av_cm=stand_av,
         litter_av_cm=litter_av)%>%
  select(!c(sample_date_corrected,site_name_common,site_name_other))
glimpse(ks.re)

write.csv(ks.re,"cleanup/int_data/su26_ks_epibio.csv",row.names=FALSE)

# check extreme values
ks_litter.out<-ks.dat%>%
  identify_outliers(dry_mass_g_litter)%>%
  mutate(outlier_var="litter_mass")
ks_litter.out # fbcd830c-4e79-42e5-beae-64ce3cf8c761 is outlier but not extreme (mass.litter = 157.45)

ks_standing.out<-ks.dat%>%
  identify_outliers(dry_mass_g_stand)%>%
  mutate(outlier_var="standing_mass")
ks_standing.out # none

ks_stand.height.out<-ks.dat%>%
  identify_outliers(stand_av)%>%
  mutate(outlier_var="stand_height")
ks_stand.height.out # e0fce843-2e8d-45af-8360-da9c8561a316 (8.5) and 1811182c-8e1e-435c-9dd7-83b4de388c26 (55.0) outliers but not extreme

ks_fuel_outs<-bind_rows(ks_litter.out,ks_standing.out,ks_stand.height.out)
glimpse(ks_fuel_outs)
write.csv(ks_fuel_outs,"cleanup/int_data/su26_ks_fuel_outliers.csv",row.names=FALSE)

############ Biomass Combining ##############
# This script is currently a placeholder for combining multiple biomass datasets to add onto existing cleaned biomass data

# When cleaned (but non-scaled or otherwise changed) biomass data combined w/ epicollect raw data is ready, insert data into CHECKS code to find potential missed problems -- return to epicollect or combining code to fix these errors, and repeat checks until all clear

### come back to this -- make this a function/script w/ stops to check formatting and common errors/make data compatiable with the rest of scripts downstream 


library(tidyverse)

## TX
tx<-read.csv("cleanup/int_data/su26_tx_epibio.csv")
glimpse(tx)

## KS
ks<-read.csv("cleanup/int_data/su26_ks_epibio.csv")
glimpse(ks)

# Run data checks =============
### set data to check
dat<-tx
study_shorthand<-""

### do check function

### export passed data
write.csv(dat,"shared_data/fuel/raw/XXX.csv")


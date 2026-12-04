############ Access and Download Epicollect Data ##############
# code for pulling epicollect data direct from online private project

# prereq: 
# # on LOCAL ONLY, "ec_credentials.R" should contain ec_client_id and ec_client_secret (access via online project > Details > Apps)
# # on LOCAL ONLY, "google_drive.R" should contain drive_email (this email must have EDIT access to the project Google Drive) and Google Drive folder ID's (name w/ folder name from Drive) 

# following Epicollect user guide (and source code: https://gist.github.com/mirko77/3f4a101cd4a77e2ae3e760d44d18d901)

library(httr) # need for both parts

# Part 1: csv file download ========================================================
if(!file.exists("setup_scripts/ec_credentials.R")){
  stop("ec_credentials.R not found\nec_credentials.R has not yet been made on local machine; create ec_credentials.R with ec_client_id and ec_client_secret\nAccess credentials through epiCollect project site > Details > Apps\n    *OR*\nec_credentials.R is not located in the project root")
}
source("setup_scripts/ec_credentials.R")

# set info from ec_credentials.R
cID<-ec_client_id  # client ID 
secret<- ec_client_secret # client secret 

# set info from epicollect project > Details > API
proj.slug<-"grassfire-fuel-survey-field-data" # project slug
form.ref<-"48164132cb5f46659b4a57b9b6fc6a4b_6a26ef6d11752" # form reference

# get access info for private project
proj <- POST("https://five.epicollect.net/api/oauth/token",
            body = list(grant_type = "client_credentials",
                        client_id = cID,
                        client_secret = secret))
http_status(proj)
token <- content(proj)$access_token # NOTE: access tokens expire after 2 hrs

# set up request info 
url.form <-paste("https://five.epicollect.net/api/export/entries/",
                proj.slug,
                "?map_index=1&form_ref=", # map_index=1 chooses the custom (cleaner) column headings (0 uses EC5_AUTO)
                form.ref,
                "&format=csv&headers=true",
                sep= "")

# make request w/ access token & read csv from that pull
per.page<-500 # set rows of data to download per page
dat_pages<-list() # set up empty list for pages to download

for (page in 1:50){
  # pull per.page # of rows from each page 1-50, one at a time (break below stops after last pg with data)
  pull <- GET(paste(url.form,
                    "&per_page=",per.page,
                    "&page=",page,sep=""), 
              add_headers("Authorization" = paste("Bearer", token)))
  stop_for_status(pull)
  
  # check data on page
  page_dat <- read.csv(text = content(pull, as = "text"))
  
  # if page has no data, stop the loop there
  if(nrow(page_dat)==0) break
  
  # continuing when there is data in the page, add those rows to data
  dat_pages[[page]]<-page_dat
  message("Epicollect page ",page," downloaded ",nrow(page_dat)," entries")
  
  # if that page had less than per.page # of entries, stop now that those have been saved before moving on to next page
  if(nrow(page_dat)<per.page) break
}

# combine multiple pages of data
ec_dat<-do.call(rbind,dat_pages)
rownames(ec_dat)<-NULL

message(nrow(ec_dat)," total entries download -- should match full epicollect entries over all time")
str(ec_dat)

# export to version control 
raw_file <- file.path("shared_data", "raw", "epicollect_raw.csv")
write.csv(ec_dat, raw_file, row.names = FALSE, na = "")

# Part 2: update photos each time new data is fetched ==============================
## get plot photos and landscape folders, each into their own folder
if(!file.exists("setup_scripts/google_drive.R")){
  stop("google_drive.R not found\ngoogle_drive.R has not yet been made on local machine; create google_drive.R with correct email and folder ID's\n    *OR*\ngoogle_drive.R is not located in ./setup_scripts")
}
source("setup_scripts/google_drive.R")

# set info from google_drive.R 
library(googledrive)
# drive_auth(email=drive_email) # run this line if you need to reconnect/switch google accounts (opens browser) or enter # if prompted for correct account
sub_folders<-drive_ls(as_id(epicollect_photos),type="folder") # main folder is epicollect_photos (using ID from google_drive.R)

# connect folder names with csv column names (folder = "column_in_csv")
photo_cols<-c(plot_photos="plot_photo",landscape_photos="landscape_photo")

for (f in names(photo_cols)){
  # one sub folder at a time
  sub_fold<-sub_folders[sub_folders$name == f,]
  if (nrow(sub_fold)!=1) stop("Folder ",f, " not found: Check Google Drive for duplicate or mis-named folders")
  
  # pull out corresponding data column (with photo names in it) from ec_dat
  photos<-ec_dat[[photo_cols[[f]]]]
  all_photos<-unique(photos[!is.na(photos) & photos !=""])
  new_photos<-setdiff(all_photos, drive_ls(sub_fold)$name)
  message(f,": ", length(new_photos)," new photos found")
  
  for (p in new_photos){
    # set up url and project info
    photo_form<-paste("https://five.epicollect.net/api/export/media/", proj.slug, "?type=photo&format=entry_original&name=",p,sep="")
    
    # setup temporary path for photo b/f drive upload
    tmp<-file.path(tempdir(),p)
    
    # pull photo (whichever `p` row in the csv we are on)
    photos_pull<-GET(photo_form,
                     add_headers(Authorization=paste("Bearer",token)),
                     write_disk(tmp,overwrite=TRUE))

    stop_for_status(photos_pull)
    
    # add photo to google drive
    drive_upload(tmp,path=sub_fold)
    unlink(tmp)
    Sys.sleep(5) # pause for 5 seconds between photos - Epicollect API only allows for 30 requests per minute for media files
  }
}

## put all unknown species into a folder together (inner loop above only)
# check new unknown species photos that have been uploaded
unk_cols<-unlist(c(ec_dat[c("unk_sp_1_photo","unk_sp_2_photo","unk_sp_3_photo","unk_sp_4_photo")]))
all_unknowns<-unique(unk_cols[!is.na(unk_cols) & unk_cols!=""])
unk_sub_folder<-drive_ls(as_id(epicollect_unk_sp_photos),type="folder")

new_unk_sps<-setdiff(all_unknowns, drive_ls(unk_sub_folder)$name)
message(length(new_unk_sps)," new unknown species photos found across all unk_sp... columns")

# run the loop to download any new unknown species photos
for (p in new_unk_sps){
  # set up url and project info
  unk_photo_form<-paste("https://five.epicollect.net/api/export/media/", proj.slug, "?type=photo&format=entry_original&name=",p,sep="")
  
  # setup temporary path for photo b/f drive upload
  unk_tmp<-file.path(tempdir(),p)
    
  # pull photo (whichever `p` row in the csv we are on)
  unk_photos_pull<-GET(unk_photo_form,
                   add_headers(Authorization=paste("Bearer",token)),
                   write_disk(unk_tmp,overwrite=TRUE))
  
  stop_for_status(unk_photos_pull)
  
  # add photo to google drive
  drive_upload(unk_tmp,path=unk_sub_folder)
  unlink(unk_tmp)
  Sys.sleep(5) # pause for 5 seconds between photos - Epicollect API only allows for 30 requests per minute for media files
}








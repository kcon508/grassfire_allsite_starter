### setup scripts infomation: ####
Credential and login scripts that are in the .gitignore should be stored in this file locally. 

**Create and save (locally with these exact names in this folder) the following scripts:**
1. ec_credentials.R 

Find these credentials on the webpage of our private epicollect project. From the project homepage got to Details > Apps.

In the ec_credentials.R file, fill in the following from the app info: 

```r
ec_client_id<-"PASTE_CLIENT_ID" # paste whole Client ID 
ec_client_secret<-"PASTE_CLIENT_SECRET" # paste whole Client Secret
```

2. google_drive.R

Set your Google Drive email address associated with this project's drive folders. You must use the email that has been given edit access to the Drive. 

Common data folder ID's can also be stored here and accessed via source("google_drive.R") -- using folder ID's will avoid duplicate folders (Drive allows folders/files with the same name) and if folders are moved, the ID will stay stable.

In the google_drive.R file, fill in the following:

```r
install.packages("googledrive") # commnet off after initial install
library("googledrive")
drive_email<-"PASTE YOUR EMAIL HERE @institution.edu" # email with edit access
drive_auth(email=drive_email) # authenticate w/ correct email (opens browser)

epicollect_photos<-"PASTE_ID_HERE" # ID of epicollect_photos drive folder (from URL )

# When looking at the folder in browser, https://drive.google.com/drive/u/1/folders/IDxxxxx
# part after folders/... is the folder ID
```

Note: You may keep drive_auth(email=drive_email) on or comment off after you initially authenticate. If you commonly switch between Google accounts or work on multiple computers, you will be prompted to re-authenticate reguarly. If you do not want the browser to open each time, you can comment this off and will be prompted ("type 1, 2, 3, etc.") in the console to re-authenticate as needed. 


**Other setup files:**
1. setup.R created initial project main folders including extra folders with .gitkeep when empty. This script also removes .gitkeep files after those main initial folders have had files added to them.



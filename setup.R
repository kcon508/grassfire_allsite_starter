####### Create project base directories for repo setup ####### 
### This script creates directories in Rproject folder location on machine, skipping any directories that already exist - this will not harm or override anything if run after directory is initially setup
# Contact: Kathleen Condon kcondon@illinois.edu
# Created 2 Dec 2026


### setup project and folder paths
local.path<-rstudioapi::getActiveProject()

# list folders
project.dirs<-c(
  "shared_data","shared_data/raw","shared_data/processed",
  "shared_scripts",
  "sp_interp_clustering","sp_interp_clustering/scripts","sp_interp_clustering/data","sp_interp_clustering/outputs",
  "temp_project","temp_project/scripts","temp_project/data","temp_project/outputs",
  "cleanup","cleanup/scripts","cleanup/int_data"
)

# loop through to create folders (if they don't already exist), add a .gitkeep to each so Git sees the folders for now (these can be deleted later)
for (d in project.dirs){
  # create folders -- keep warning off (warning will just say if the folder already exists - but nothing happens if it does)
  dir.path<-file.path(local.path,d)
  
  dir.create(dir.path, recursive=TRUE, showWarnings=FALSE)
  
  # add gitkeep in empty folders (check only what's in each folder including hidden files, but not files not their parent folders)
  if(length(list.files(dir.path,all.files=TRUE,no..=TRUE))==0){
    file.create(file.path(dir.path,".gitkeep"))
  }
  
}

# Then cleanup extra .gitkeep files from folders once they have anything else in them (can be run for cleanup at anytime, empty folders will keep their .gitkeeps, any other folders will drop the .gitkeeps) 
## (this just keeps it cleaner on github)
for (f in list.dirs(local.path,recursive=TRUE)){
  if(length(list.files(f,all.files=TRUE,no..=TRUE))>1 && file.exists(file.path(d,".gitkeep"))){
    file.remove(file.path(f,".gitkeep"))
    }
}



# grassfire_allsite_starter
Temporary GrassFire project cross-site analysis startup code to be cloned to new stable owner later

## Overview: 

## Repository structure
```text
Local Project Root (configure in proj_settings_XXX.R)
    README.md
    grassfire.Rproj
    setup.R
    proj_settings_template.R
    proj_settings_kvc.R
    .gitignore

    shared_data/
        fuel/
            raw/
            processed/
            
    cleanup/
        scripts/
        int_data/

    shared_scripts/
        01_epicollect_processing.R
        02_biomass_combine.R
        03_calc_fuel_properties.R
        04_ggplot_themes.R
        05...

    sp_interp_clustering/
        scripts/
        data/
        output/

    other_projects/
        scripts/
        data/
        output/
```
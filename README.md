# redlining-community-severance

This repository contains the code used to generate the results,
tables, and figures presented in the study
*The Association Between Redlining and Community Severance
in San Francisco*.

## Software and Package Citations

R software versions, installed package versions, and recommended
package citations are documented in the following files:

- [CSI_package_citations.md](CSI_package_citations.md):
  Community Severance Index (CSI) construction.
- [Redlining_package_citations.md](Redlining_package_citations.md):
  Association analysis.

## CSI Folder (Community Severance Index) Finals/CSI/
Creates the Community Severance Index (CSI) for San Francisco, using the methodology of Benavides et. al.  The original code can be found here: https://github.com/jaime-benavides/community_severance_us/tree/main. 

(Benavides, J., Usmani, S., Kumar, V., & Kioumourtzoglou, M.-A. (2024). Development of a community severance index for urban areas in the United States: A case study in New York City. Environment International, 185, 108526. https://doi.org/10.1016/j.envint.2024.108526)

To run the code, you need to download PCPhelpers (https://github.com/Columbia-PRIME/PCPhelpers) and pcpr (https://github.com/Columbia-PRIME/pcpr dev branch most updated March 2025) from github before running the models.
Functions and packages folders are from Benavides et. al. The R packages required for CSI construction are listed in packages_to_load.R, which installs missing packages and loads the packages for analysis.

### Code and data generated stored at CSI/Generated/ (file name - short description)
Data preparation (data_prep) list including tables/figures: (code can be found at CSI/CSI Code/)

#### a_01_preproc_smart_location_dta_sf.R - preprocess smart location database
smart_location_data_subset.rds - smart location data subset for each census block group
smart_location_data_subset_desc.rds - description of smart location data subset for use in this project

#### a_02_prep_osm_data_sf.R
osm_driving_network_california.rds - osm roads (also adaptable to other regions)

#### a_03_prep_traffic_sf.R - download to local machine traffic count data from esri
traffic_counts_esri.rds - object containing traffic counts from esri

#### a_04_road_infrastructure_dist_to_cbg_sf.R - estimate distance from each type of road infrastructure to census block group and estimate proximity metric
road_inf_dist_2_grid_sld_sf.rds - proximity to different type of road infrastructure for each census block group

#### a_05_traffic_co2_emissions_to_cbg_sf.R - estimate traffic co2 emissions for each census block group and estimate co2 emissions / area
traffic_co2_emis_sf.rds - traffic co2 emissions for each census block group

#### a_06_traffic_count_esri_to_cbg_sf.R - interpolate traffic count esri data to census block group centroids
traffic_count_2_grid_sld_sf.rds - object containing traffic count for each census block group centroids

#### a_07_traffic_segment_hpms_to_cbg_sf.R - interpolate traffic segment hpms data to census block group centroids
traffic_segment_2_grid_sld_sf.rds - object containing traffic segment for each census block group centroids

#### a_08_barrier_factor_prep_sf.R (time consuming: divided in 2 processes) - barrier factor for both osm and faf5 data
barrier_sp_units_sf.rds - barrier factor from both sources for each census block group

#### a_09_put_together_inputs_to_csi_sf.R - create dataframe containing all the necessary inputs to estimate community severance index
community_severance_sf_input_data.rds - input data for community severance index estimation

#### 10_grid_search_cv_new_sf.R -- Finds the best PCP solution by cross-validation
  (input saved data from a_09)
  Tests rank 1–6 × eta by Monte Carlo cross-validation; Round 1: eta 0.01–0.10; then zooms around the best eta (window ± 2 steps, 9 etas); Stops when error improves < 1% or after 8 rounds; Keeps solutions with S sparsity ≤ 0.99, takes the lowest CV error (rule A)

#### 11_ruleA_top10_table.R -- Ranks the solutions 
  Reads script 10's log, keeps the final round, sparsity ≤ cap; Orders solutions by CV relative error and writes the first 10 - Labels position 1; Labels the best next rank solution (rank 2 for the San Francisco CSI)

#### 12_ruleA_top10_table.R -- Ranks the solutions 
  Runs PCP for each rank and eta listed in SETTINGS; Conducts Factor analysis (varimax) on the low-rank matrix L; Sets the CSI to be the first factor, sign set so higher = more severance, rescaled 0–1; Saves scores, the .rds used by the redlining analysis, loadings and the loadings figure.



### Data (data) list (from Benavides et. al.)

#### The Smart Location Database 
A nationwide geographic data resource for measuring location efficiency - SmartLocationDatabase.gdb - https://www.epa.gov/smartgrowth/smart-location-mapping#SLD - data/raw/geometry/

(U.S. Environmental Protection Agency. (2021). Smart Location Database (Version 3.0). https://catalog.data.gov/dataset/smart-location-database)

#### SF geography
Defines spatial context. Produced by the Metropolitan Transportation Commission: https://www.arcgis.com/home/item.html?id=15e88533ab3c488a853ed32a438ad4c4#overview 
Uses San Francisco code 075

(Metropolitan Transportation Commission. (2021). Bay Area county boundaries. ArcGIS Online. https://www.arcgis.com/home/item.html?id=15e88533ab3c488a853ed32a438ad4c4)

#### road infrastructure

##### OSM data
california-190101.osm.pbf - downloaded from geofabrik (search california) (https://download.geofabrik.de/north-america/us/california.html) (1.4Gb). - (from the raw directory index -  January 2019)

(OpenStreetMap contributors. (2019). OpenStreetMap data: California (January 1, 2019 snapshot). Geofabrik. https://download.geofabrik.de/north-america/us/california.html)

##### FAF 5 Network
FAF5Network.gdb - downloaded from faf 5 model - Freight Analysis Framework 5.0 Model Network Database - https://geodata.bts.gov/datasets/9343414b46794fb8be9867db2d1ccb75/about - data/raw/geometry

(U.S. Department of Transportation, Bureau of Transportation Statistics (BTS), Federal Highway Administration (FHWA). (2017). Freight Analysis Framework, FAF5. https://doi.org/10.21949/1529116)

##### traffic activity
ESRI traffic counts
traffic intensity data from ESRI database - https://demographics5.arcgis.com/arcgis/rest/services/USA_Traffic_Counts/MapServer/0 - downloaded at a_03_prep_traffic.R and stored at data/generated/ as traffic_counts_esri.rds (can also find in Finals/pulledData/)

(Esri. (n.d.). USA Traffic Counts. ArcGIS REST Services. https://demographics5.arcgis.com/arcgis/rest/services/USA_Traffic_Counts/MapServer/0)

FHWA traffic intensity - https://geo.dot.gov/server/rest/services/Hosted/HPMS_FULL_NY_2019/FeatureServer/0 - downloaded at a_03_prep_traffic.R and stored at data/generated/ as aadt_ca_2019.rds (can also find in Finals/pulledData/)

(U.S. Department of Transportation, Federal Highway Administration. (2019). Highway Performance Monitoring System (HPMS): 2019 data. https://geo.dot.gov/server/rest/services/Hosted/HPMS_FULL_NY_2019/FeatureServer/0)

Traffic co2 emissions at census block group from darte - DARTE_v2.gdb - downloaded from https://daac.ornl.gov/CMS/guides/CMS_DARTE_V2.html - stored at data/generated/ 

(Gately, C., Hutyra, L. R., & Wing, I. S. (2019). DARTE Annual On-road CO₂ Emissions on a 1-km Grid, Conterminous USA, V2, 1980–2017. ORNL DAAC. https://doi.org/10.3334/ORNLDAAC/1735)

## CSI/ Redlining Comparison Code Folder - Finals/CSI/Redlining Comparison Code/
Used for combining the CSI with the HOLC and 1940 census data.

### Code and data generated stored at Finals/CSI/Redlining Comparison Code/ (file name - short description)
scripts 01-03 are meant to be run together in one session.

#### 01_Join_CSI_HOLC.grades.R - Assigns each 2019 block group with an HOLC grade and CSI

#### 02_1940_census_data_prep.R - Preps the 1940 census data

#### 03_Join_1940.census_w_CSI.HOLC.R - Assigns the 2019 block groups (with HOLC grades and CSI values) 1940 census demographics
HOLC.CSI.1940Census_dta_us.rds - should be in the generated folder

#### 04_Matching.IPTW_Analysis_Updated.R - Conducts main analysis (propensity score score analysis and matching) as well as the IPTW and Thin-Plate Regression Spline Basis of Coordinates (X, Y) sensitivity analysis
Uses HOLC.CSI.1940Census_dta_us.rds (in the generated folder) created in 03_Join... above

#### Sensitivity.Analysis_01_Join_CSI_HOLC.grades_Examines.01.R - Replaces 01_Join_CSI_HOLC.grades.R to create the dataset used in the HOLC grade adjustment sensitivity analysis (Replace 01 above to run)

#### Map.Script.R - Creates a map of the CSI and the 1940 socio-demographic variables - population density and "non-white" population.



### Data
Uses the CSI index created above - located in Finals/CSI/Generated/

#### SF geography
Defines spatial context. Produced by the Metropolitan Transportation Commission: (https://www.arcgis.com/home/item.html?id=15e88533ab3c488a853ed32a438ad4c4)
Uses San Francisco code 075

(Metropolitan Transportation Commission. (2021). Bay Area county boundaries. ArcGIS Online. https://www.arcgis.com/home/item.html?id=15e88533ab3c488a853ed32a438ad4c4)

#### 2019 block groups 
The U.S. Census files for 2019 (last updated according to website 2021) https://catalog.data.gov/dataset/tiger-line-shapefile-2019-state-california-current-block-group-state-based

(U.S. Census Bureau. (2019). TIGER/Line shapefile, 2019, state, California, current block group state-based. U.S. Department of Commerce. https://catalog.data.gov/dataset/tiger-line-shapefile-2019-state-california-current-block-group-state-based)

#### HOLC Redlining data 
The University of Richmond's data set: https://dsl.richmond.edu/panorama/redlining/data

(Nelson, R. K., & Winling, L. (2019). Mapping Inequality: Redlining in New Deal America. Retrieved
December 2019, from https://dsl.richmond.edu/panorama/redlining/)

#### 1940 Census Data 
IPUMS 1940 Census data from https://www.nhgis.org/

(Jonathan Schroeder, David Van Riper, Steven Manson, Grace Cooper, Zachary Krause, Tracy Kugler, Tsu Zhu, and Steven Ruggles. IPUMS National Historical Geographic Information System: Version 21.0 [dataset]. Minneapolis, MN: IPUMS. 2026. http://doi.org/10.18128/D050.V21.0)

For this code, download two datasets as follows.

First dataset: 1. Population by Race (Source code: NT2 - NHGIS code: BUQ), 2. Native Born White Population (Source code: NT3 - NHGIS code: BU5), 3. Negro Population (Source code: NT4 - NHGIS code: BVG), 4. Population per Occupied Dwelling Unit (Source code: NT6 - NHGIS code: BVQ), 5. Persons 25 Years and Over by Sex by Years of School Completed (Source code: NT15 - NHGIS code: BUH), 6. Occupied Dwelling Units by Number of Occupants (Source code: NT31 - NHGIS code: BU7), 7. Median Value of Homes for Which Value was Reported (Source code: NT36 - NHGIS code: BVC), 8. Occupied Dwelling Units by Radio Ownership (Source code: NT45 - NHGIS code: BVM).


Second dataset: 1. Population (Source code: NT1 - NHGIS code: BUB), 2. Employed Persons by Sex (Source code: NT11 - NHGIS code: BUD), 3. Total Occupied Dwelling Units (Source code: NT12 - NHGIS code: BUE), 4. Foreign Born White Population by Sex (Source code: NT13 - NHGIS code: BUF), 5. Total Dwelling Units (Source code: NT26 - NHGIS code: BU1), 6. Median Value of Homes for Which Value was Reported (Source code: NT36 - NHGIS code: BVC), 7. Median Gross Monthly Rent (Source code: NT42 - NHGIS code: BVJ), 8. Dwelling Units by State of Repair (Source code: NT43 - NHGIS code: BVK).


### Further Images (script located in the "Figures" folder)

#### No.Lined_All.Thresholds_Figures_Part.1.R
Prepares Love Plots and Propensity Score Overlap Figures for the sensitivity analysis regarding the evaluation of the association between HOLC grading and CSI, dependent on different "No-Lined" thresholds; Creates summary statistics for minimum, first quartile, and median thresholds)

#### NoLined.Thresholds_final.graphics_No.Lined_All.Thresholds_Figures_Part.2.R
Combines plots prepared in Part 1 above into publication-ready graphics (for the minimum, first quartile, and median thresholds)

#### Propensity.Score.Overlap_Covariate.Balance_Images.R

Conducts the main analysis 04_Matching.IPTW_Analysis_Updated.R (propensity score estimation, nearest-neighbor matching, covariate balance assessment, and outcome regression), as well as the sensitivity analyses of IPTW and thin-plate regression spline sensitivity analyses. Produces all corresponding tables and figures found in the manuscruipt, including matching diagnostics, propensity score distribution figures, Love plots, and IPTW weight distribution figures.






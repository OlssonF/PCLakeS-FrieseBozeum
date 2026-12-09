##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## Default PCLakeS+ R script
##
## This script was developed by Lilith Kramer
##
## Order of actions
##   1. Setting directories and sourcing helper scripts
##   2. Making folder structure for running the model
##   3. Load DATM file 
##   4. Optional: Make adjustments to the model 
##   5. Preparing the network
##   6. Optional: Plotting the network
##   7. Make and adjust cpp files
##   8. Compile model
##   9. Run model
##
## NB: you cannot use different combinations of forcings for different lakes. e.g. 
##      - in lake 1: mQInEpi & mQInHyp
##      - in lake 2: mPLoad
##     You'll have to add for both: mQInEpi, mQInHyp AND mPLoad, and adjust the forcing values accordingly 
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## This PCLakeS+ R script was adapted to the Friese Boezem. 
## This script was based on work from Johanna Reineke 2021. 
## Set up: 22 July 2024
##
## Remarks: 
## - I copied Johanna's excel file settings (control, param and initials) into the official github version of PCLake (22 July 2024)
## 
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
library(here)
library(tidyverse)
## Clean work environment (optional)
# rm(list=ls())

## Global settings (optional)
options(scipen = 999) ## turn off scientific notation for small or very large numbers


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 1. Setting directories and sourcing helper scripts -------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
project_location <- here()

## Set directories and names
dirHome <- str_split(project_location,  "(?=PCModel1350)", simplify = T)[1,1]	# location of the PCModel1350 folder
dirShell <- str_split(project_location,  "(?<=PCShell)", simplify = T)[1,1]	#  PCShell folder path
dirCpp_root <- list.dirs(dirHome)[which(str_detect(list.dirs(dirHome),"3.01/PCLake_plus"))] # location of C++ code
nameWorkCase <- basename(project_location)
fileDATM <- "PL613162PLUS_Network_FrieseBoezem_SEF.xls"
fileXls <- file.path(str_remove(dirShell, "/[^/]+$"), fileDATM)

folderInput <- file.path(dirShell, "work_cases", nameWorkCase, "input")
folderTxt <- file.path(folderInput, "Txt")
folderOutput <- file.path(dirShell, "work_cases", nameWorkCase, "output")
fileLakes <- file.path(folderInput, "Lake_dimensions.csv") ## This file was hand made by Lilith Kramer
fileConnections <- file.path(folderInput, "Nutrient sources network vs external_LK.xlsx") ## This file was made by Johanna Reineke based on information from Wetterskip Fryslan, and then manually adjusted by Lilith Kramer
fileMapFrac <- file.path(folderInput, "Mapping table incl dir FLOW_id_LK.xlsx") ## This file was provided by Wetterskip Fryslan, and then manually adjusted by Lilith Kramer
fileConnMeadowDelineation <- file.path(folderInput, "Excel", "mapDelineationMeadows.csv") ## This file was made in section E
fileConnExternalDelineation <- file.path(folderInput, "Excel", "mapDelineationExternals.csv") ## This file was made in section E
fileScenarios <- file.path(folderInput, "Scenariotabel_LK_06122024.xlsx") ## This file was hand made by Lilith Kramer
filePolders2045 <- file.path(folderInput, "Excel", "Nutrienten_polders_y2045.xlsx") ## This file contains information copied from a table provided by Wetterskip Fryslan, Harry Boonstra
fileShapeProvinces <- file.path(folderInput, "maps", "Provincies_Nederland.shp") ## This file comes from PDOK (I think)
fnShapeMeadowDelineation <- file.path(folderInput, "maps", "Boezem_polder_merged 3.shp") ## these maps were provided by Wetterskip Fryslan, Humphrey Paap, and are used in section E and create the connection between the lateral ID's and the meadow delineation for the future nutrient scenarios
fnShapeSobekNetwork <- file.path(folderInput, "maps", "NETWORK_l.shp") ## these maps were provided by Wetterskip Fryslan, Humphrey Paap, and are used in section E and create the connection between the lateral ID's and the meadow delineation for the future nutrient scenarios
fnShapeMeadows <- file.path(folderInput, "maps", "Bemalingsgebieden v2.shp") ## these maps were provided by Wetterskip Fryslan, Humphrey Paap, and are used in section E and create the connection between the lateral ID's and the meadow delineation for the future nutrient scenarios
fnShapeMPs <- file.path(folderInput, "maps", "Meetpunten_DAWACO.shp") ## these maps were provided by Wetterskip Fryslan, Humphrey Paap, and are used in section E and create the connection between the lateral ID's and the meadow delineation for the future nutrient scenarios
fnShapeFrisianLakes <- file.path(folderInput, "maps", "Boezemmeren_begrenzing.shp") ## This file was provided by Wetterskip Fryslan (I think), but I got it from the data from Johanna Reineke's Master thesis


## source helper scripts
source(file.path(dirShell, "scripts", "R_system", "functions.R"))
source(file.path(dirShell, "scripts", "R_system", "functions_PCLake.R")) 
source(file.path(dirShell, "scripts", "R_system", "functions_PCLakeS_generic.R")) 

## load additional libraries
loadPackage("igraph") ## for step 6. (optional)
loadPackage("data.table") ## for step 9 and 10 (saving data)

loadPackage("readxl")
loadPackage("ggpubr")
loadPackage("cowplot")
loadPackage("ggpattern")
loadPackage("grid")
loadPackage("gridExtra") 
#loadPackage("rgdal")      ## section F needs sp packages. NB: rgdal will be retired by the end of 2023. In the future this has to be changed to GDAL and PROJ. 
#loadPackage("maptools")   ## section F elide function
loadPackage("raster")     ## section F crs function
loadPackage("sf")         ## section F
loadPackage("sp")         ## section F 
loadPackage("openair")    ## section F to take a look at the wind data with a windrose
loadPackage("stringr")
#loadPackage("devtools")
#install_github("wstolte/DelwaqR")
loadPackage("DelwaqR")
loadPackage("reshape2")

## load prepping files

## General lake information (surface areas, depths, names, etc)
lakes <- fread(fileLakes)
lakes$volume_m3 <- as.numeric(lakes$volume_m3)
lakes$obs_name <- as.character(lakes$obs_name)
lakes$obs_name_2 <- as.character(lakes$obs_name_2)

## Mapping between external nutrient sources and SOBEK segment numbers 
conn_nutrients <- read_xlsx(fileConnections)
conn_nutrients2 <- read_xlsx(fileMapFrac)
conn_nutrients_merge <- full_join(conn_nutrients, conn_nutrients2, 
                                  by = join_by(Lake, Sobek_segment_ID_NEW == "Sobek_segment_ID",
                                               Channel_name))
rm("conn_nutrients", "conn_nutrients2")

## Connections between Sobek discharge channel names and Delwaq segment numbers
mapfrac <- openxlsx::read.xlsx(fileMapFrac)
recreateDelwaqNames <- function(segmentNbr){
  
  ncharSegmentNbr <- nchar(segmentNbr)
  spacesToAdd <- str_dup(" ", 7 - ncharSegmentNbr) ## 7 characters left after the word "Segment"
  fullName <- paste0("Segment", spacesToAdd, segmentNbr)
  return(fullName)
  
}
mapfrac$Delwaq_segment_outside_name <- recreateDelwaqNames(mapfrac$Delwaq_segment_outside)

segment_mapping_table <- mapfrac %>%
  dplyr::select(Channel_type, Channel_name, Sobek_segment_ID, Flow_towards_lake, Delwaq_segment_outside_name) %>% 
  separate(col = Channel_name, into = c("monloc_lake", "monloc_branchnr"), sep = "_", remove = F)

rm("mapfrac")

## scenario files (used in section E. and others)
scenarios <- openxlsx::read.xlsx(fileScenarios) %>%
  dplyr::select(ScenarioID, Naam, PCLake_inlaatbeheernaam, PCLake_belastingnaam_polder, PCLake_belastingnaam_wwtp, PCLake_klimaat) %>%
  filter(!is.na(PCLake_inlaatbeheernaam))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 2. Creating a work_case and making the work_case folder structure ----
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#PCModelWorkCaseSetup(dirSHELL = dirShell,
#                    dirCPP_ROOT = dirCpp_root,
#                    nameWORKCASE = nameWorkCase)



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 3. Load DATM file ----------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
folderTxtScen <- '~/RU_2025-/PCModel/Licence_agreement/I_accept/PCModel1350/PCModel/3.00/Models/PCLake+/6.13.16/PCShell/work_cases/PCLakeS-FrieseBozeum/input/Txt/_Scenarios_completeInput/scen_1'
lDATM_SETTINGS <- PCModelReadDATMFile_PCLakeSplus(fileXLS = fileXls,
                                                  locFORCING = 'txt',
                                                  folderTXT = folderTxtScen)


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 4. Adjust model settings------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## InitCalc should be zero if you're using a restart file
lDATM_SETTINGS$params['InitCalc', ]

## Use restart data
restart_baseline <- fread(file.path(dirShell, "work_cases", nameWorkCase, "output", "restart_y2017_50yearSpinUp.csv"))
col_restart <- colnames(restart_baseline)[grep("Set", colnames(restart_baseline))]
for(i in 1:length(col_restart)){
  # i <- 1
  col_sel <- col_restart[i]
  lDATM_SETTINGS$states[restart_baseline$variable_short, col_sel] <- restart_baseline[[col_sel]]
}

## Change the sediment settings of each lake
for(i in lakes$node_nr){
  #i <- lakes$node_nr[1]
  lDATM_SETTINGS$params[[paste0("sSet", i)]] <- adjustSedimentParamSettings_PCLakeSplus(lDATM_SETTINGS$params, paste0("sSet", i), sediment_type = unlist(lakes[lakes$node_nr %in% i, "sediment_type"]))
}
#lDATM_SETTINGS$params[c( 118, 119, 80, 86, 87),] ## check sediment settings


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 5. Preparing the network ---------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Define the network
dfNetwork <- data.frame(node_nr_from = c(rep(0, 14), rep(1, 14), rep(2, 14), rep(3, 14), rep(4, 14), rep(5, 14), rep(6, 14), rep(7, 14), rep(8, 14), rep(9, 14), rep(10, 14), rep(11, 14), rep(12, 14), rep(13, 14)), ## The node numbers are based on the iRuniD's in the Excel sheet of PCLakeS+
                        node_nr_to  =  c(rep(0:13, 14)), ## The node numbers are based on the iRuniD's in the Excel sheet of PCLakeS+
                        fraction   = c(0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set0
                                       0.000, 0.000, 0.001, 0.001, 0.001, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set1
                                       0.000, 0.840, 0.000, 0.000, 0.000, 0.005, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set2
                                       0.000, 0.035, 0.000, 0.000, 0.003, 0.006, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set3
                                       0.000, 0.678, 0.000, 0.149, 0.000, 0.073, 0.010, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set4
                                       0.000, 0.000, 0.233, 0.149, 0.011, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000,  # From Set5
                                       0.000, 0.000, 0.000, 0.000, 0.446, 0.000, 0.000, 0.000, 0.000, 0.006, 0.000, 0.000, 0.000, 0.000,  # From Set6
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.091, 0.001, 0.000, 0.000, 0.000, 0.000,  # From Set7
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.070, 0.000, 0.044, 0.000, 0.016, 0.000, 0.000,  # From Set8
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.272, 0.000, 0.153, 0.000, 0.201, 0.006, 0.006, 0.000,  # From Set9
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.435, 0.000, 0.000, 0.025, 0.000, 0.000, 0.000, 0.002,  # From Set10
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.357, 0.222, 0.000, 0.000, 0.030, 0.000,  # From Set11
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.547, 0.000, 0.034, 0.000, 0.076,  # From Set12
                                       0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.000, 0.335, 0.000, 0.172, 0.000)) %>% # From Set13
  mutate(param_names = paste0("mFracN", node_nr_from, "N", node_nr_to)) |> 
  filter(node_nr_from != node_nr_to)

## Define the lakes
dfNodes <- data.frame(node_nr = lakes$node_nr, ## The node numbers are based on the iRuniD's in the Excel sheet of PCLakeS+
                      node_name = lakes$node_name_Fries, ## This column is present for convenience, it is not used by the functions to run the model
                      surface_area = lakes$surfaceArea_m2, ## (relative) surface areas of each lake
                      lat = lakes$latitude_plot, ## This column is present for convenience, it is used to plot the nodes
                      lon = lakes$longitude_plot) ## This column is present for convenience, it is used to plot the nodes

## Build a forcing list from the fractions
# dfNetwork$value <- dfNetwork$fraction
# lFracForc_prep <- readRDS(fileFractions)
# 
# ## add missing fractions, we're working with a rectangular grid.. 
# dummyFractionForcing <- data.frame(time = seq(0, 2921, 1), value = 0)
# lFracForc <- list()
# for(fraction_name in dfNetwork$param_names){
#   #fraction_name <- dfNetwork$param_names[1]
#   if(fraction_name %in% names(lFracForc_prep)){lFracForc[[fraction_name]] <- lFracForc_prep[[fraction_name]]}
#   if(!fraction_name %in% names(lFracForc_prep)){lFracForc[[fraction_name]] <- dummyFractionForcing}
# }
# ## quick clean up
# rm(list = c("dummyFractionForcing", "lFracForc_prep"))


## Define the substances that will be transported
##  In normal runs the transportable substances should be all substances that are (passively) transportable by water
##  For regular use, this table should not be adjusted. 
##  This data frame contains three columns
##   - loads: the names of the substances when they enter the system as loads
##   - outflow: the names of the substances when they flow out of the system
##   - tran_subst: the names of the substances in the transport formulas
tran_subst <- data.frame(loads = c("uPLoadPO4Epi", "uPLoadAIMEpi", "uPLoadGrenEpi", "uPLoadDiatEpi", "uPLoadBlueEpi", "uPLoadDetEpi", "uPLoadZooEpi",
                                   "uNLoadNH4Epi", "uNLoadNO3Epi", "uNLoadGrenEpi", "uNLoadDiatEpi", "uNLoadBlueEpi", "uNLoadDetEpi", "uNLoadZooEpi",
                                   "uDLoadDetEpi", "uDLoadIMEpi", "uDLoadGrenEpi", "uDLoadDiatEpi", "uDLoadBlueEpi", "uDLoadZooEpi",
                                   "uSiLoadSiO2Epi", "uSiLoadDetEpi",
                                   "uO2LoadEpi",
                                   
                                   "uPLoadPO4Hyp", "uPLoadAIMHyp", "uPLoadGrenHyp", "uPLoadDiatHyp", "uPLoadBlueHyp", "uPLoadDetHyp", "uPLoadZooHyp",
                                   "uNLoadNH4Hyp", "uNLoadNO3Hyp", "uNLoadGrenHyp", "uNLoadDiatHyp", "uNLoadBlueHyp", "uNLoadDetHyp", "uNLoadZooHyp",
                                   "uDLoadDetHyp", "uDLoadIMHyp", "uDLoadGrenHyp", "uDLoadDiatHyp", "uDLoadBlueHyp", "uDLoadZooHyp",
                                   "uSiLoadSiO2Hyp", "uSiLoadDetHyp",
                                   "uO2LoadHyp"),
                         
                         outflow = c("wPDilPO4Epi", "wPDilAIMEpi", "wPDilGrenEpi", "wPDilDiatEpi", "wPDilBlueEpi", "wPDilDetEpi", "wPDilZooEpi",
                                     "wNDilNH4Epi", "wNDilNO3Epi", "wNDilGrenEpi", "wNDilDiatEpi", "wNDilBlueEpi", "wNDilDetEpi", "wNDilZooEpi",
                                     "wDDilDetEpi", "wDDilIMEpi", "wDDilGrenEpi", "wDDilDiatEpi", "wDDilBlueEpi", "wDDilZooEpi",
                                     "wSiDilSiO2Epi", "wSiDilDetEpi",
                                     "wO2OutflEpi",
                                     
                                     "wPDilPO4Hyp", "wPDilAIMHyp", "wPDilGrenHyp", "wPDilDiatHyp", "wPDilBlueHyp", "wPDilDetHyp", "wPDilZooHyp",
                                     "wNDilNH4Hyp", "wNDilNO3Hyp", "wNDilGrenHyp", "wNDilDiatHyp", "wNDilBlueHyp", "wNDilDetHyp", "wNDilZooHyp",
                                     "wDDilDetHyp", "wDDilIMHyp", "wDDilGrenHyp", "wDDilDiatHyp", "wDDilBlueHyp", "wDDilZooHyp",
                                     "wSiDilSiO2Hyp", "wSiDilDetHyp",
                                     "wO2OutflHyp"),
                         
                         tran_subst = c("wPTranPO4WEpi", "wPTranAIMWEpi", "wPTranGrenEpi", "wPTranDiatEpi", "wPTranBlueEpi", "wPTranDetWEpi", "wPTranZooEpi",
                                        "wNTranNH4WEpi", "wNTranNO3WEpi", "wNTranGrenEpi", "wNTranDiatEpi", "wNTranBlueEpi", "wNTranDetWEpi", "wNTranZooEpi",
                                        "wDTranDetWEpi", "wDTranIMWEpi", "wDTranGrenEpi", "wDTranDiatEpi", "wDTranBlueEpi", "wDTranZooEpi",
                                        "wSiTranSiO2Epi", "wSiTranDetWEpi",
                                        "wO2TranWEpi",
                                        
                                        "wPTranPO4WHyp", "wPTranAIMWHyp", "wPTranGrenHyp", "wPTranDiatHyp", "wPTranBlueHyp", "wPTranDetWHyp", "wPTranZooHyp",
                                        "wNTranNH4WHyp", "wNTranNO3WHyp", "wNTranGrenHyp", "wNTranDiatHyp", "wNTranBlueHyp", "wNTranDetWHyp", "wNTranZooHyp",
                                        "wDTranDetWHyp", "wDTranIMWHyp", "wDTranGrenHyp", "wDTranDiatHyp", "wDTranBlueHyp", "wDTranZooHyp",
                                        "wSiTranSiO2Hyp", "wSiTranDetWHyp",
                                        "wO2TranWHyp"))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 6. Optional: Plotting the network-------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ## SEE SECTION H.
# 
# ## This section can help you to check if you have defined your network as you intended.
# network_igraph <- graph_from_data_frame(d = dfNetwork,
#                                         vertices = dfNodes,
#                                         directed = T)
# 
# ## adjust elements of the network
# V(network_igraph)$size <- 150
# V(network_igraph)$latitude <- dfNodes$lat[match(V(network_igraph)$name, dfNodes$node_nr)]
# V(network_igraph)$longitude <- dfNodes$lon[match(V(network_igraph)$name, dfNodes$node_nr)]
# location <- matrix(c(V(network_igraph)$latitude, V(network_igraph)$longitude), ncol = 2)
# 
# # ## plot the network
# plot(network_igraph,
#      layout = location,
#      rescale = F,
#      xlim = range(V(network_igraph)$lat),
#      ylim = range(V(network_igraph)$lon),
#      vertex.color = dfNodes$colors,
#      vertex.frame.color="#ffffff",
#      vertex.label=V(network_igraph)$node_name,
#      vertex.label.color="black",
#      edge.curved = ifelse(E(network_igraph)$fraction > 0.01, TRUE, FALSE),
#      edge.width = ifelse(E(network_igraph)$fraction > 0, (E(network_igraph)$fraction + 0.001) * 20, NA),
#      edge.arrow.size = 0.001,
#      edge.color = "#6599FF")
# 

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 7.  Make and adjust cpp files + update lDATM -------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# PCModelAdjustlDATMandCPPfiles_PCLakeSplus(dirSHELL = dirShell,
#                                           nameWORKCASE = nameWorkCase,
#                                           dfNODES = dfNodes,
#                                           dfNETWORK = dfNetwork,
#                                           dfSUBST = tran_subst,
#                                           lDATM = lDATM_SETTINGS)


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 8.  Compile the model ------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Took Johanna ~ 8 min. 
## Took Lilith  ~ 89 sec. 

## During compilation the adjusted cpp files will be converted into a dll file. 
## Depending on the size of the model (>15 nodes) this step can require large amounts of computer memory (>15Gb).
# system.time({PCModelCompileModelWorkCase(dirSHELL = dirShell,
#                                          nameWORKCASE = nameWorkCase)})



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 7+8. prepare generic sources, compile once (cached), load once per session -------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## updates from Sven October 2026
info <- PCLakeSnet_Setup(dirSHELL = dirShell, nameWORKCASE = nameWorkCase,
                         lDATM = lDATM_SETTINGS, dfSUBST = tran_subst)



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 9.  Run the model ----------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Took Johanna ~ 3 min 1y, 16 min 7y
## Took Lilith  ~ 7 min voor 7 jaar met euler, loopt vast op rk45ck

## Build a forcing list from the fractions
dfNetwork$param_names <- paste0("mFracN", dfNetwork$node_nr_from, "N", dfNetwork$node_nr_to)
dfNetwork$value <- dfNetwork$fraction
lFracForc <- readRDS(file.path(folderInput, "RDS", "listFracties_q1721.RDS"))

## Note: Initialization happens inside the function
# results <- PCModelNetworkRun(lDATM = lDATM_SETTINGS,
#                              dfNETWORK = dfNetwork,
#                              lFRACFORC = lFracForc,
#                              dirSHELL = dirShell,
#                              dfSUBST = tran_subst,
#                              integrator_method = "euler", 
#                              nameWORKCASE = nameWorkCase)
## save the output                  

## 9. run (initialisation happens inside, as before)
results <- PCLakeSnet_Run(lDATM = lDATM_SETTINGS,
                          dfNETWORK = dfNetwork,
                          dfNODES = dfNodes,
                          lFRACFORC = lFracForc,          ## optional; otherwise dfNetwork$fraction (constant)
                          dfSUBST = tran_subst,
                          integrator_method = "lsodes",    ## "lsodes" for larger networks (sparse, ~linear in N)
                          hyp_inflow_fix = TRUE,          ## FALSE = original formulas
                          dirSHELL = dirShell,
                          nameWORKCASE = nameWorkCase,
                          info = info)



## .txt file
data.table::fwrite(results$output,
                   file = file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scen_1_noRestart.txt"))

## .RDS file
#saveRDS(results, file.path(dirShell, "work_cases", nameWorkCase, "output", "baseline_2013to2020_corrFractions_initCalcOff_inclClimate_corrFrac_withRestart.RDS"))
# results <- readRDS(file.path(dirShell, "work_cases", nameWorkCase, "output", "results.RDS"))




##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## SUPPLEMENTARY MATERIAL -----------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## A. Get observations for each lake -------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

observations <- fread(file.path(folderInput, "Measurements", "Dawaco_export_PCLake.csv"), skip = 9)
locations <- unique(na.omit(c(lakes$obs_name, lakes$obs_name_2)))
parameters <- c("CHLFa", "Ntot", "NO3", "NH4", "Ptot", "PO4", 
                "O2 - Veld", "T- Veld", "ZICHT - Veld")
obs <- observations %>%
  filter(Mp %in% locations) %>%
  mutate(datum = as.Date(Datum, format = "%d-%m-%Y")) %>%
  mutate(value = as.numeric(gsub(",", ".", WaardeN))) %>%
  dplyr::select(Mp, datum, Parameter, `Parameter (Afk.)`, Eenheid, value) %>%
  filter(`Parameter (Afk.)` %in% parameters) %>%
  left_join(., lakes[, c("obs_name", "node_name_Nederlands", "node_nr")], by = join_by("Mp" == "obs_name")) %>%
  #mutate(node_name_Nederlands = ifelse(Mp %in% '86',  "Fluessen/Heegermeer", node_name_Nederlands)) %>%
  #mutate(node_nr = ifelse(Mp %in% '86',  8, node_nr)) %>%
  mutate(days = as.numeric(unlist(datum - as.Date("2017-01-01")))) %>%
  filter(days >= 0) %>%
  mutate(locatie = paste0("N", node_nr)) %>%
  mutate(parameters_obs = forcats::fct_recode(`Parameter (Afk.)`, 
                                              !!!c(sCHLFa4 = "CHLFa",
                                                   Ntot = "Ntot",
                                                   #NO2 = "NO2", 
                                                   NO3 = "NO3", 
                                                   NH4 = "NH4", 
                                                   Ptot = "Ptot", 
                                                   PO4 = "PO4", 
                                                   O2 = "O2 - Veld", 
                                                   T = "T- Veld", 
                                                   ZICHT = "ZICHT - Veld"))) %>%
  distinct() %>%
  dplyr::select(days, locatie, parameters_obs, value) %>%
  pivot_wider(names_from = parameters_obs, values_from = value, values_fn = mean)

fwrite(obs, file = file.path(folderInput, "measurements", "Metingen_2017tot2021.txt"))

rm(list = c("obs", "observations"))

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## B. Climate ------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## The measured climate data comes from the KNMI website weather station leeuwarden
## Daily values, text file that I'm reading in here is exactly what I downloaded from their website
## See: https://www.knmi.nl/nederland-nu/klimatologie/daggegevens
etmgeg_270 <- fread(file.path(folderInput,"etmgeg_270.txt"), skip = 51, fill = T) ## station leeuwarden
etmgeg_270 <- etmgeg_270[-1,]
colnames(etmgeg_270)[colnames(etmgeg_270) %in% "# STN"] <- "STN"

etm_melt <- melt(etmgeg_270, id.vars = c("YYYYMMDD", "STN")) %>%
  mutate(datum = as.Date(as.character(YYYYMMDD), format = "%Y%m%d"),
         STN = as.character(STN))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## B.1 KNMI Measurements Wind + Light ------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#!# Run section B first

## Functions
radiation_Jcm2day_to_Wm2 <- function(Jcm2day){
  
  ## Watt = Joules / second
  seconds_per_day <- 60 * 60 * 24
  cm2_in_m2 <- 10000
  
  ## Conversion
  Jcm2sec <- Jcm2day / seconds_per_day
  Jm2sec  <- Jcm2sec * cm2_in_m2
  
  return(Jm2sec)  
}

## YYYYMMDD  = Date (YYYY=year MM=month DD=day)
## Q  = Global radiation (in J/cm2)
## TG = Daily mean temperature in (0.1 degrees Celsius) ## not using this
## FG = Daily mean windspeed (in 0.1 m/s) 

etm_sel <- etm_melt %>%
  filter(variable %in% c("Q", "FG")) %>%
  filter(YYYYMMDD > 20161231 & YYYYMMDD < 20220101) %>%
  mutate(time = as.numeric(datum - as.Date("2017-01-01"))) %>%
  dplyr::select(time, variable, value) %>%
  pivot_wider(id_cols = time, names_from = variable, values_from = value) %>%
  mutate(mLOut = radiation_Jcm2day_to_Wm2(Q)) %>%
  mutate(mVWind = FG/10) %>%
  dplyr::select(time, mLOut, mVWind) %>%
  pivot_longer(c(mLOut, mVWind))

dirOut <- file.path(folderInput, "Txt", "Wind_Licht", "windlicht1721")
for(i in c("mLOut", "mVWind")){
  # i <- "mLOut"
  dt <- etm_sel[etm_sel$name %in% (i), c("time", "value")]
  colnames(dt) <- c("dTime", "dValue")
  dt$`-1` <- -1
  sink(file.path(dirOut, paste(i, ".txt", sep = "")), append = T)
  write.table(dt, row.names = F, quote = FALSE, sep = "\t")
  writeLines("-1")
  sink()
}

plot_input <- ggplot(etm_sel[etm_sel$name %in% c("mLOut", "mVWind"),], aes(time, value)) +
  geom_point() +
  facet_wrap("name", scales = "free_y") +
  theme_bw() +
  xlab("") +
  ylab("")
plot_input


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## B.2 KNMI'23 scenarios Wind + Light -----------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Packages
# install.packages("ncdf4")
library(ncdf4)
library(tidyverse)
library(Rcpp)
# update.packages("Rcpp")
# install.packages('Rcpp')
library(sf) 
library(raster)
#install.packages("rasterVis")
library(rasterVis)
library(RColorBrewer)
library(data.table)

## location KNMI files
## The scenario files were downloaded from the KNMI data portal for the KNMI'23 scenarios
## 'Model output' from the KNMI'23 model: https://klimaatscenarios-data.knmi.nl/downloads
fnKNMI <- list.files(file.path(folderInput, "netcdf"))
KNMI <- data.frame(file = c("rsds_Hd_2050_interp.nc", "rsds_ref_interp.nc", "sfcwind_Hd_2050_interp.nc", "sfcwind_ref_interp.nc"),
                   var_name = c("rsds", "rsds", "sfcwind", "sfcwind"),
                   period = c("2050", "2010", "2050", "2010"),
                   scen = c("Hd", "ref", "Hd", "ref")) %>%
  mutate(id = paste0(var_name, "__", scen))

## location voor weather KNMI: weerstation Leeuwarden
## hier komen ook de meetgegevens vandaan (zie sectie B.1)
lat_fb <- 53.219943877591426
lon_fb <- 5.758304499309307
locWS <- data.frame(x = lon_fb, y = lat_fb, z1 =  "Weerstation Leeuwarden")
coordinates(locWS) <- ~x+y ## for plotting

## location map of the netherlands
## https://pjbartlein.github.io/REarthSysSci/raster_intro.html
nl_shp <- read_sf(fileShapeProvinces)
nl_outline <- as(st_geometry(nl_shp), Class="Spatial")
plot(nl_outline, col="gray80", lwd=1)
text(locWS, labels = "W.S.")


dataFB <- list()
for(i in 1:nrow(KNMI)){
  ## debug
  # i <- 1
  for(j in 1:8){
    # j <- 1
    
    file_source <- KNMI[i, "file"]
    variable_name <- KNMI[i, "var_name"]
    print(paste0("Working on: ", file_source, " ensemble ", j))
    
    prc_raster <- brick(file.path(folderInput, "netcdf", file_source), varname = variable_name, level = j) ## precip data is in kg m-2 s-1, to convert to mm/m2/day -> (x * 60 * 60 * 24). 1 mm = 1 l = 1 kg
    #prc_raster; 
    #class(prc_raster)
    
    cellnr <- cellFromXY(prc_raster, locWS) ## raster location, cellnumber 209
    dataFB[[paste0(KNMI[i, "id"], "__", "l", paste0(j))]] <- data.frame(datum = as.character(getZ(prc_raster)),
                                                                        value = getValues(prc_raster)[cellnr,], 
                                                                        unit = prc_raster@data@unit,
                                                                        full_name = prc_raster@title, 
                                                                        variable = KNMI[i, "var_name"],
                                                                        period = KNMI[i,  "period"],
                                                                        scenario = KNMI[i, "scen"],
                                                                        ensemble = j) ## get values
    
    # # PNG device
    # png(file.path(folderOutput, paste0(KNMI[i, "id"], "__", "l", paste0(j), ".png"))) # width = 480, height = 480, units = "px"
    # 
    # mapTheme <- rasterTheme(region = rev(brewer.pal(10, "RdBu")))
    # plt <- levelplot(raster::subset(prc_raster, 1), margin = F, pretty=TRUE, par.settings = mapTheme, cuts = 11,
    #                  main = paste0(KNMI[i, "id"], "__", "l", paste0(j)))
    # print(plt + latticeExtra::layer(sp.lines(nl_outline, col="black", lwd=1.0)) + 
    #         latticeExtra::layer(sp.points(locWS, pch = 1, cex=1, col=1, fill = 1)))
    # 
    # # Close device
    # dev.off()
  }
}

dfKNMI23 <- rbindlist(dataFB) %>%
  mutate(date = as.Date(as.character(datum), format = "%Y-%m-%d"),
         yearsplit = cut(date, breaks = "5 years", 
                         labels = c(paste0("r", c(1:6)), ## reference 1991 - 2020
                                    "blank","blank", "blank", ## intermediate set, not present
                                    paste0("s", c(1:6))))) ## scenario 2036 - 2065
#levels(dfKNMI23$yearsplit)
#saveRDS(dfFB_data, 
#        file.path(folderInput, "RDS", "KNMI23_wind_licht.rds"))
kolommen <- c("unit", "variable", "full_name", "period", "scenario", "ensemble")
dfKNMI23[, (kolommen):=lapply(.SD, as.factor),.SDcols = kolommen]
dfKNMI23_split <- split(dfKNMI23, list(dfKNMI23$period, dfKNMI23$scenario, dfKNMI23$ensemble, dfKNMI23$yearsplit), drop = T)
names(dfKNMI23_split)

# ## check if all data is present or not, and remove the dataframes that are incomplete
# check_colnames <- unique(dfKNMI23_split[[1]]$variable) ## this one is complete
# checkColnames <- function(df){
#   all(check_colnames %in% unique(df$variable))
# }
# test <- dfKNMI23_split[which(unlist(lapply(dfKNMI23_split, checkColnames)) == FALSE)]
# unique(test[[1]]$variable)
# complete_dfs <- which(unlist(lapply(dfKNMI23_split, checkColnames)) == TRUE)
# dfKNMI23_split2 <- dfKNMI23_split[complete_dfs]

## make an input file for each element in the list

## something strange happened to the dates, somehow we got 2 types while extracting
## formatting them to character fixes the issue

## [1] "Surface Downwelling Shortwave Radiation - W/m2"  
## [2] "Near-Surface Wind Speed - m/s"                          
unique(dfKNMI23_split$`2010.ref.1.r1`[, c("unit", "full_name", "variable")])
## J / s / m2 (PCLake instraling)
## m / s      (PCLake wind)

makeInputFiles <- function(dataframe){
  
  ## debug
  # dataframe <- dfKNMI23_split[[1]]
  
  df <- droplevels(dataframe) %>%
    mutate(min_date = min(date),
           time = as.numeric(date - min_date)) %>%
    dplyr::select(time, variable, value) %>%
    pivot_wider(id_cols = time, names_from = variable, values_from = value) %>%
    rename(dTime = time,
           mLOut = rsds,
           mVWind = sfcwind) %>%
    pivot_longer(c(mLOut, mVWind)) %>%
    mutate(value = round(value, 3))
  
  dirSaveKNMI23 <- file.path(folderInput, "Txt", "Wind_Licht", paste0("s", unique(dataframe$scenario), "_",
                                                                      "p", unique(dataframe$period), "_",
                                                                      "e", unique(dataframe$ensemble), "_",
                                                                      "ys", unique(dataframe$yearsplit)))
  
  ## PLEASE NOTE THAT THIS SECTION ONLY APPENDS INFORMATION TO EXISTING FORCING FILES!
  if(!dir.exists(dirSaveKNMI23)){dir.create(dirSaveKNMI23)}
  for(i in c("mLOut", "mVWind")){
    # i <- "mLOut"
    dt <- df[df$name %in% (i), c("dTime", "value")]
    colnames(dt) <- c("dTime", "dValue")
    dt$`-1` <- -1
    ## TO DO: if file exists remove file first (to avoid issues with appending)
    sink(file.path(dirSaveKNMI23, paste(i, ".txt", sep = "")), append = T)
    write.table(dt, row.names = F, quote = FALSE, sep = "\t")
    writeLines("-1")
    sink()
  }
  
  # plot_input <- ggplot(df[df$name %in% c("mLOut", "mVWind"),], aes(dTime, value)) +
  #   geom_point() +
  #   geom_line() + 
  #   facet_wrap("name", scales = "free_y") +
  #   theme_bw() +
  #   xlab("") +
  #   ylab("")
  # plot_input
  
}

lapply(dfKNMI23_split, makeInputFiles)




##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## C. Make QIn and depth forcing ---------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Get lateral data
## The lateral data that was used has been provided by Wetterskip Fryslan
## The source is the SOBEK model of the Friese Boezem
## This particular file format however is an input version that I created based on a file from Johanna Reineke (which was made based on Wetterskip Fryslan data)
laterals <- read_xlsx(file.path(folderInput, "Excel", "Laterals_HandmadeCombo_20132021.xlsx"))

## calculate lateral total per lake
## intermediate is calculated for use in the nutrient calculations (section E)
laterals_intermediate <- laterals %>%
  pivot_longer(!Date) %>%
  left_join(segment_mapping_table, by = join_by("name" == "Sobek_segment_ID")) %>%
  mutate(lateral_in_m3s = ifelse(value >= 0, value, 0),
         lateral_out_m3s = ifelse(value <= 0, value * -1, 0)) 
fwrite(laterals_intermediate, file = file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForLateralLoads.csv")))


laterals_total <- laterals_intermediate %>%
  group_by(Date, monloc_lake) %>%
  dplyr::summarise(lateral_in_m3s_total = sum(lateral_in_m3s),
                   lateral_out_m3s_total = sum(lateral_out_m3s)) %>%
  filter(Date > as.Date("2016-12-31")) %>%
  pivot_longer(!c("Date", "monloc_lake")) %>%
  pivot_wider(names_from = c(monloc_lake, name), names_sep = "__", values_from = value) %>%
  mutate(Pikmeer__lateral_in_m3s_total = 0.0,
         Pikmeer__lateral_out_m3s_total = 0.0) %>%
  pivot_longer(!Date, names_to = c("monloc_lake", "type"), names_sep = "__", values_to = "value") %>%
  pivot_wider(names_from = type, values_from = value)

laterals_total
rm("laterals", "laterals_intermediate")


## convert REACHFLW.HIS files to mQInEpi and mDepthW input files

## get the channel_segment_ID's so you know which data to select from the HIS file
channel_segments <- segment_mapping_table %>%
  filter(Channel_type == "discharge_channel") %>%
  distinct(Sobek_segment_ID) %>%
  unlist()

## get the filenames
## The REACHFLW.HIS files are output from the SOBEK model of the Friese Boezem
## These files were provided by Humphrey Paap from Wetterskip Fryslan
reachflwfiles <- grep("REACHFLW.HIS", list.files(file.path(folderInput, "HIS")), value = T)

for(filename_reachflwhis in reachflwfiles){
  
  # filename_reachflwhis <- reachflwfiles[1]
  print(filename_reachflwhis)
  
  ## get discharge data
  reachflwhis <- his2arr(file.path(folderInput, "HIS", filename_reachflwhis),
                         timestamp = T, begintime = "1900-01-01 00:00:00")
  #dimnames(reachflwhis)
  flowData <- arr2df(reachflwhis, locmod = channel_segments, submod = c("Discharge in (m\xb3/s)")) ## "Discharge in (m?/s)",  
  
  flowData_merge <- left_join(flowData, segment_mapping_table, by = join_by("location" == "Sobek_segment_ID"))
  
  flowData_calcFlows <- flowData_merge %>% 
    mutate(inflow_discharge = ifelse(Flow_towards_lake == "pos" & value >= 0, value,  
                                     ifelse(Flow_towards_lake == "neg" & (value <= 0), value * -1, 0)),
           outflow_discharge = ifelse(Flow_towards_lake == "pos" & value <= 0, value * -1, 
                                      ifelse(Flow_towards_lake == "neg" & value >= 0, value, 0)),
           flow_direction = ifelse(Flow_towards_lake == "pos" & value >= 0, "inflow",  
                                   ifelse(Flow_towards_lake == "neg" & (value <= 0), "inflow", "outflow"))) %>%
    mutate(Date = as.Date(time))
  
  rm(list = c("reachflwhis", "flowData", "flowData_merge"))
  
  ## saving the file that's needed for the wwtp joure and drachten calculations
  flowForFractions_wwtpJoureDrachten <- flowData_calcFlows %>%
    filter(Channel_name %in% c("Langweerder Wielen_3", "De Leien_1 ")) %>%
    dplyr::select(Date, Channel_name, flow_direction) %>%
    rename(flowDirectionToLake = "flow_direction")
  fwrite(flowForFractions_wwtpJoureDrachten, file = file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForWWTPLoads_", gsub("_REACHFLW.HIS", "", filename_reachflwhis), ".csv")))
  
  
  ## saving the file that's needed for the fraction calculations
  flowForFractions_sourceLake <- flowData_calcFlows %>%
    group_by(Date, monloc_lake) %>%
    dplyr::summarise(obs_lake_outflow_m3s = sum(outflow_discharge)) %>%
    rename(obs_lake = monloc_lake)
  
  flowForFractions_sinkLake <- flowData_calcFlows %>%
    mutate(inflow_present = ifelse(inflow_discharge > 0, 1, 0)) %>%
    dplyr::select(Date, Channel_name, Delwaq_segment_outside_name, inflow_discharge, inflow_present)
  
  flowForFractions <- left_join(flowForFractions_sinkLake, flowForFractions_sourceLake, 
                                by = join_by(Date),
                                relationship = "many-to-many")
  
  fwrite(flowForFractions, file = file.path(folderOutput, "forFractionCalculations", paste0("dtFlowForFractions_", gsub("_REACHFLW.HIS", "", filename_reachflwhis), ".csv")))
  rm(list = c("flowForFractions_sourceLake", "flowForFractions_sinkLake"))
  
  # ## saving a file that's needed for the nutrient load calculations
  flowForLoads <- flowData_calcFlows %>%
    dplyr::select(time, location, monloc_lake, inflow_discharge) %>%
    rename(inflow_discharge_m3s = inflow_discharge)
  fwrite(flowForLoads, file = file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForExternalLoads_", gsub("_REACHFLW.HIS", "", filename_reachflwhis), ".csv")))
  
  ## Calculate mQInEpi en mDepthW
  flowData_calcFlows_totals <- flowData_calcFlows %>%
    dplyr::select(Date, monloc_lake, monloc_branchnr, inflow_discharge, outflow_discharge) %>%
    group_by(Date, monloc_lake) %>%
    dplyr::summarise(channel_in_m3s = sum(inflow_discharge),
                     channel_out_m3s = sum(outflow_discharge)) %>%
    left_join(laterals_total, by = join_by(monloc_lake, Date)) %>%
    mutate(total_in = channel_in_m3s + lateral_in_m3s_total,
           total_out = channel_out_m3s + lateral_out_m3s_total,
           lake_area = as.numeric(plyr::mapvalues(monloc_lake, from = lakes$node_name_Johanna, to = lakes$surfaceArea_m2, warn_missing = F)),
           lake_depth = as.numeric(plyr::mapvalues(monloc_lake, from = lakes$node_name_Johanna, to = lakes$depth_m, warn_missing = F))) %>%
    
    ## Implement a cap on the minimum water residence time, so that the lakes don't flush too quickly
    ## cap daily water exchange at 80% of the lake volume (area * depth) => min residence time 1.25 d
    ## in and out are scaled with the same factor f, so the in/out balance (Qdiff) keeps its sign/ratio
    mutate(max_flow_m3s = 0.8 * lake_area * lake_depth / (60*60*24), 
           capped       = pmax(total_in, total_out, na.rm = TRUE) > max_flow_m3s,
           f            = pmin(1, max_flow_m3s / pmax(total_in, total_out, na.rm = TRUE)),
           f            = ifelse(is.finite(f), f, 1),
           total_in     = total_in  * f,
           total_out    = total_out * f) |> 
    
    mutate(QIn_mmday   = ((total_in  * (60*60*24)) / lake_area) * 1000,
           QOut_mmday  = ((total_out * (60*60*24)) / lake_area) * 1000,
           QIn_m3s     = (total_in   / lake_area) ,
           QOut_m3s    = (total_out / lake_area),
           Qdiff_m3s   = (QIn_m3s - QOut_m3s),
           Qdiff_mmday = QIn_mmday - QOut_mmday) %>%
    # add in a diagnostic, number of capped days per lake
    { cat("Days with capped in/outflow per lake:\n"); print(table(.$monloc_lake[which(.$capped)])); . } %>%
    arrange(monloc_lake, Date) %>%
    group_by(monloc_lake) %>%
    mutate(Qdiff_mmday_cumsum = cumsum(Qdiff_mmday),
           runningDepth_m = lake_depth + (Qdiff_mmday_cumsum / 1000)) %>%
    dplyr::select(monloc_lake, Date, QIn_mmday, runningDepth_m) %>%
    mutate(dTime = as.numeric(((Date - as.POSIXct("2017-01-01 00:00:00"))-1)/24),
           name = paste0("Set", plyr::mapvalues(monloc_lake, from = lakes$node_name_Johanna, to = lakes$node_nr, warn_missing = F)),
           mQInEpi = round(QIn_mmday, 3),
           mDepthW = round(runningDepth_m, 3)) %>%
    filter(!dTime < 0) %>%
    ungroup() %>%
    dplyr::select(dTime, name, mQInEpi, mDepthW)
  
  filename_reachflwhis
  dirOut <- file.path(folderInput, "Txt", "Q_Depth", gsub("_REACHFLW.HIS", "", filename_reachflwhis))
  if(!dir.exists(dirOut)){dir.create(dirOut)}
  for(i in c("mQInEpi", "mDepthW")){
    for(j in paste0("Set", seq(0, 13, 1))){
      
      # i <- "mQInEpi"
      # j <- "Set0"
      
      dt <- flowData_calcFlows_totals %>%
        filter(name %in% j) %>%
        dplyr::select(c(dTime, all_of(i))) %>%
        rename(dValue = i) %>%
        mutate(`-1` = -1)
      
      
      sink(file.path(dirOut, paste0(i, "_", j, ".txt", sep = "")), append = T)
      write.table(dt, row.names = F, quote = FALSE, sep = "\t")
      writeLines("-1")
      sink()
    }
  }
}

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## D. Get fractions from SOBEK model-------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## You need to run section C. to aquire the dtInflowPresence file needed to calculate the final fractions

## get the channel_segment_ID's so you know which data to select from the HIS file
delwaq_segments <- segment_mapping_table %>%
  filter(Channel_type == "discharge_channel") %>%
  distinct(Delwaq_segment_outside_name) %>%
  unlist()

## get the filenames of all the his files
## The DELWAQ.HIS files are output from the SOBEK model of the Friese Boezem
## These files were provided by Humphrey Paap from Wetterskip Fryslan
delwaqfiles <- grep("DELWAQ.HIS", list.files(file.path(folderInput, "HIS")), value = T)


## NB there are two spots still dependent on year numbers!! This might go wrong for pre 2016 runs!
## NB the fraction division does not incorporate the time lag present between outflow & inflow.. don't know how to solve this yet unfortunately

for(filename_delwaqwhis in delwaqfiles){
  
  # filename_delwaqwhis <- delwaqfiles[1]
  print(filename_delwaqwhis)
  
  ## Load fraction data
  ## - from scratch
  arr <- his2arr(filename = file.path(folderInput, "HIS", filename_delwaqwhis), timestamp = T) ## loading the array takes 2 min or so
  submod <- grep(c("Check|Volume"), dimnames(arr)[[3]], invert = T, value = T)
  # submod <- dimnames(arr)[[3]][39:101]
  dfFracties <- arr2df(arr, locmod = delwaq_segments, submod = submod)
  rm("arr")
  #fwrite(dfFracties, file = file.path(folderOutput, paste0("dtFracties_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), ".csv")))
  ## - from file
  #dfFracties <- fread(file.path(dirShell, "work_cases", nameWorkCase, "output", "dischargeChannelFracties_5dec2024.csv")) ## 770 Mb!
  
  ## subset to discharge channels only
  sobekChannels <- grep(c("Check|Volume|RWZI|IJsselmeer|De Linde|polder|Tjonger|low|Init|Inter|ried|diep|Vaart"), unique(dfFracties$variable), invert = T, value = T)  ## should have 63 entries!
  RWZI <- grep(c("RWZI"), unique(dfFracties$variable), value = T)  ## should have 63 entries!
  
  dfFrac_2 <- dfFracties %>%
    filter(variable %in% sobekChannels) %>%
    mutate(Date = as.Date(time)) %>%
    filter(Date >= as.Date("2017-01-01"))
  
  ## split the names of the variables
  dfFrac_3 <- dfFrac_2 %>%
    dplyr::select(variable) %>%
    distinct() %>%
    separate(col = variable, into = c("obs_lake", "obs_branchnr"), sep = "_", remove = F) %>%
    mutate(obs_lake = forcats::fct_recode(obs_lake, !!!c(`Oudegaaster Brekken` = "OudegaasterBrekken"))) %>%
    right_join(dfFrac_2, by = 'variable') 
  
  dfFrac_sum <- left_join(dfFrac_3, segment_mapping_table, by = c('location' = 'Delwaq_segment_outside_name')) %>%
    dplyr::select(Date, location, monloc_lake, monloc_branchnr, obs_lake, obs_branchnr, value) %>%
    group_by(Date, location, monloc_lake, monloc_branchnr, obs_lake) %>%
    dplyr::summarise(summed_frac = sum(value)) 
  
  rm(list = c("dfFracties", "dfFrac_3", "dfFrac_2")) 
  
  ## Filter based on discharge data
  ## the file dtInflowPresence has been made in section C.
  dtInflowPresence <- fread(file.path(folderOutput, "forFractionCalculations", paste0("dtFlowForFractions_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), ".csv")))
  dtInflowPresence$Date <- as.Date(dtInflowPresence$Date)
  
  dfFrac_joined <- left_join(dfFrac_sum, dtInflowPresence, by = join_by(Date, obs_lake, "location" == "Delwaq_segment_outside_name"))
  rm("dfFrac_sum", "dtInflowPresence")
  
  dfFrac_joined_2 <- dfFrac_joined %>%
    mutate(summed_frac_use = ifelse(inflow_present > 0 & monloc_lake != obs_lake, round(summed_frac, 10), 0),
           frac_m3s = summed_frac_use * inflow_discharge,
           frac_sinksource = ifelse(obs_lake_outflow_m3s > 0, round(frac_m3s / obs_lake_outflow_m3s, 10), 0),
           frac_sinksource_corr = ifelse(frac_sinksource > 1, 1, round(frac_sinksource, 3))) 
  rm("dfFrac_joined")  
  # fwrite(dfFrac_joined_2, file = file.path(folderOutput, "app_input", paste0("dtFracties_plotApp_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), ".csv")))
  #rm("flowForFractions")
  
  for(sel_lake in unique(dfFrac_joined_2$monloc_lake)){
    
    ## sel_lake <- unique(dfFrac_joined_2$monloc_lake)[1]
    dfFrac_plot <- dfFrac_joined_2 %>%
      filter(monloc_lake %in% c(sel_lake)) %>%
      group_by(Date, monloc_lake, obs_lake) %>%
      dplyr::summarise(frac_sinksource_corr2 = ifelse(first(obs_lake_outflow_m3s) > 0, pmin(sum(frac_m3s, na.rm = TRUE) / first(obs_lake_outflow_m3s), 1), 0))   
    # sum flows, divide once
    
    #n_height <- ifelse(length(unique(dfFrac_plot$Channel_name)) > 5, length(unique(dfFrac_plot$Channel_name)), 0)
    
    plotFrac <- ggplot(dfFrac_plot, aes(Date, frac_sinksource_corr2)) + 
      geom_area(aes(fill = obs_lake)) +
      scale_fill_manual(name = "Lake", values = c("blue", "cyan","forestgreen", "green", 
                                                  "yellow", "gold3", "darkorange", "red", 
                                                  "purple", "magenta", "pink", 
                                                  "black", "darkgrey", "ivory2")) + 
      # scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
      #scale_x_date(limits = c(as.Date(... ), as.Date(...)), expand = c(0, 0)) +
      ylab("Sum of source outflow shares") +
      xlab("") + 
      theme_bw() + 
      facet_grid("monloc_lake", drop = T)
    #facet_grid("Channel_name", drop = T)
    plotFrac
    ggsave(filename = file.path(folderOutput, "plots", paste0("plot_dtFracties_perLake_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), "_", sel_lake, ".png")),
           plot = plotFrac,
           height = 5, width = 10)
    #height = 5 + (1 * (n_height)), width = 6)
  }
  
  ## Now each lake connection needs to be converted to a PCLake connection 
  ## for that we connect the information from the lake connection file to the fractions file
  PCLake_fractions_prep <- left_join(dfFrac_joined_2, lakes[, c("node_name_Johanna", "node_nr")], 
                                     by = join_by("monloc_lake" == "node_name_Johanna")) %>%
    mutate(monloc_lake_nbr = paste0("N", node_nr),
           node_nr = NULL)
  PCLake_fractions_prep2 <- left_join(PCLake_fractions_prep, lakes[, c("node_name_Johanna", "node_nr", "sobek_branch_total")], 
                                      by = join_by("obs_lake" == "node_name_Johanna")) %>%
    mutate(obs_lake_nbr = paste0("N", node_nr),
           node_nr = NULL,
           PCLake_conn = paste0("mFrac", obs_lake_nbr, monloc_lake_nbr)) %>%
    ungroup()
  rm("PCLake_fractions_prep")
  
  
  ## check if anything is missing
  anything_missing = expand.grid(a = paste0("N", seq(0, 13)),
                                 b = paste0("N", seq(0, 13)),
                                 c = seq(as.Date("2017-01-01"), as.Date("2021-12-31"), by = 1))
  anything_missing$fraction_names <- paste0("mFrac", anything_missing$a, anything_missing$b)
  anything_missing$checker <- paste0("mFrac", anything_missing$a, anything_missing$b, "__", anything_missing$c)
  check_message <- length(which(!paste0(PCLake_fractions_prep2$PCLake_conn, "__", PCLake_fractions_prep2$Date) %in% anything_missing$checker))
  print(paste0("If all fractions are present this value should be 0: ", check_message))
  
  ## Save
  looping <- gtools::mixedsort(unique(anything_missing$fraction_names))
  
  ## FIX: Ensure there is one value per source-sink pair per day = (total flow source -> sink over ALL channels) / (total outflow source)
  min_Date <- min(PCLake_fractions_prep2$Date)
  max_Date <- max(PCLake_fractions_prep2$Date)
  
  pair_day <- PCLake_fractions_prep2 %>%
    group_by(Date, obs_lake_nbr, PCLake_conn) %>%
    dplyr::summarise(frac_m3s = sum(frac_m3s, na.rm = TRUE),
                     outflow  = first(obs_lake_outflow_m3s),
                     .groups = "drop") %>%
    mutate(value = ifelse(!is.na(outflow) & outflow > 0, frac_m3s / outflow, 0))
  
  ## FIX: the outgoing fractions of one source lake can not sum to more than 1 (rescale proportionally)
  n_rescaled <- pair_day %>% 
    group_by(Date, obs_lake_nbr) %>% 
    summarise(tot = sum(value), .groups = "drop") %>%
    filter(tot > 1) %>% 
    nrow()
  
  print(paste0("Source-days where outgoing fractions summed > 1 and were rescaled: ", n_rescaled))
  
  pair_day <- pair_day %>%
    group_by(Date, obs_lake_nbr) %>%
    mutate(tot_out = sum(value),
           value   = ifelse(tot_out > 1, value / tot_out, value)) %>%
    ungroup() %>%
    mutate(value = round(pmin(value, 1), 3),
           time  = as.numeric(Date - min_Date))
  
  # add in some plotting
  for(sel_src in unique(pair_day$obs_lake_nbr)){
    dfPlot <- pair_day %>%
      filter(obs_lake_nbr == sel_src) %>%
      mutate(sink = sub("^mFrac(N\\d+)(N\\d+)$", "\\2", PCLake_conn))
    p <- ggplot(dfPlot, aes(Date, value, fill = sink)) +
      geom_area() +
      scale_y_continuous(limits = c(0, 1.01), expand = c(0, 0)) +
      ylab("Share of outflow (-)") + xlab("") + ggtitle(paste("Outflow split of", sel_src)) +
      theme_bw()
    ggsave(file.path(folderOutput, "plots", paste0("plot_outflowSplit_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), "_", sel_src, ".png")),
           plot = p, height = 5, width = 10)
  }
  
  ## FIX: build the list; every series gets all days (missing days = 0)
  all_days <- data.frame(time = as.numeric(seq(min_Date, max_Date, by = 1) - min_Date))
  fraction_list <- list()
  for(pclakeconnsel in looping){
    
    df_to_df <- pair_day %>%
      filter(PCLake_conn %in% pclakeconnsel) %>%
      dplyr::select(time, value)
    df_to_df <- left_join(all_days, df_to_df, by = "time") |> 
      mutate(value = ifelse(is.na(value), 0, value))
    
    fraction_list[[pclakeconnsel]] <- as.data.frame(df_to_df)
    
  }
  
  saveRDS(fraction_list, file.path(folderInput, "RDS", paste0("listFracties_", gsub("_DELWAQ.HIS", "", filename_delwaqwhis), ".RDS")))
  
  rm("anything_missing", "df_to_df", "dfFrac_joined_2", "dfFrac_plot", 
     "fraction_list", "PCLake_fractions_prep2")
  
}


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## E. Make NTot and PTot forcing --------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## this file will be used as a interpolation template in the later sections of section E. 
datums <- data.frame(date = seq(as.Date('2017-01-01'), as.Date("2022-01-31"), 1))
datums$year <- lubridate::year(datums$date)
datums$month <- lubridate::month(datums$date)

## get delineation
meadowDelineation <- st_read(fnShapeMeadowDelineation) %>%
  st_zm(., "z") %>%
  st_transform(., crs =  "EPSG:28992")
#plot(meadowDelineation)

## meadow delineation doordrukken op polders voor de laterals
## polders koppelen aan laterals
meadows <- st_read(fnShapeMeadows)
colnames(meadows) <- gsub("\\.", "", colnames(meadows))
plot(meadows)
meadowCentroids <- st_centroid(meadows) ## get centroids of meadows
plot(meadowCentroids)

meadowsWithDelineation <- st_intersection(meadowCentroids, meadowDelineation[, "Naam"]) %>%
  dplyr::select(GPGIDENT, Naam)
fwrite(meadowsWithDelineation, file.path(folderInput, "Excel", "mapDelineationMeadows.csv"))

## meadow delineation doordrukken op meetpunten voor de externals
meetpuntco_sel <- conn_nutrients_merge %>%
  filter(Water_source_type %in% "External inflow") %>%
  mutate(Nutrient_source_sel = as.numeric(as.character(gsub("MP", "", Nutrient_source)))) %>%
  mutate(ncharNbr = nchar(Nutrient_source_sel),
         Nutrient_source_sel_adj = paste0(str_dup("0", 4 - ncharNbr), Nutrient_source_sel)) %>%
  distinct(Nutrient_source_sel_adj) %>%
  unlist()
mps <- st_read(fnShapeMPs) %>%
  filter(MEETPUNTCO %in% as.character(meetpuntco_sel))

mpsWithDelineation <- st_intersection(mps, meadowDelineation[, "Naam"])
fwrite(mpsWithDelineation, file.path(folderInput, "Excel", "mapDelineationExternals.csv"))
## IJsselmeer (MP127) drops from the set, because it's outside of the club

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## E.1 Meadow soil type (for laterals) --------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Get meadow soil type from Excel sheet
## This file was created by Wetterskip Fryslan and provided by Wouter Patberg
xlsheets <- excel_sheets(file.path(folderInput, "Excel", "Resultaten N en P per maand_per jaar.xlsx"))
xlsheets_sel <- grep("20", xlsheets, value = T)

lSoil <- list()
for(i in 1:length(xlsheets_sel)){
  
  # i <- 1
  sheet_name <- xlsheets_sel[i]
  
  type_sel <- substring(sheet_name, first = 0, last = nchar(sheet_name)-5)
  year_sel <- substring(sheet_name, first = nchar(sheet_name)-4, last = nchar(sheet_name))
  
  soil_tm <- read_excel(file.path(folderInput, "Excel", "Resultaten N en P per maand_per jaar.xlsx"),
                        sheet = sheet_name,
                        range = "C4:AB4", ## Mediaanwaarde! 
                        col_names = c("Jan_P", "Feb_P", "Mar_P", "Apr_P", "May_P", "Jun_P", "Jul_P", "Aug_P", "Sep_P", "Oct_P", "Nov_P", "Dec_P",
                                      "Rem1", "Rem2",
                                      "Jan_N", "Feb_N", "Mar_N", "Apr_N", "May_N", "Jun_N", "Jul_N", "Aug_N", "Sep_N", "Oct_N", "Nov_N", "Dec_N"))
  
  soil_long <- soil_tm %>%
    dplyr::select(matches("_P|_N")) %>%
    pivot_longer(everything()) %>%
    mutate(type = type_sel,
           year = as.numeric(as.character(year_sel)),
           unit = "mg/l") %>%
    separate(name, into = c("month_short", "nutrient"))
  
  lSoil[[paste0(sheet_name)]] <- soil_long
  
}

dfSoil <- rbindlist(lSoil)
fwrite(dfSoil, file.path(folderOutput, "meadowSoil_NP_mediaan.csv"))

dfSoil$month <- match(dfSoil$month_short, month.abb)
dfSoil_wide <- pivot_wider(dfSoil, names_from = c("type", "nutrient"), values_from = value)

dfSoil_int <- left_join(datums, dfSoil_wide, relationship = "many-to-one", by = join_by(year, month))
dfSoil_int_long <- pivot_longer(dfSoil_int, 6:13) %>%
  separate_wider_delim(name, names = c("type", "nutrient"), delim = "_") %>%
  dplyr::select(date, year, month, type, nutrient, value, unit) %>%
  filter(date < as.Date("2022-01-01"))


fwrite(dfSoil_int_long, file.path(folderOutput, "forNutrientCalculations", "NPLoad_MeadowSoil_mgl_median_scenHuidig_interpolated.csv"))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## E.2 WWTP data -------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## date year month type nutrient value unit

subsetWWTP <- c("rwzi Wolvega", "rwzi Lemmer", "rwzi Sloten", "rwzi Warns",
                "rwzi Workum", "rwzi Joure", "rwzi Grou", "rwzi Drachten",
                "rwzi Damwoude", "rwzi Burgum", "rwzi Kootstertille")

## This effluent file was originally provided by Wetterskip Fryslan, and then reworked by JohannaVanReineke for easy input into R
effluent <- fread(file = file.path(folderInput, "Excel", "Basisrapport_effluent_Rinput_JohannaVanReineke.csv"))
eff <- effluent %>%
  dplyr::select(Datum, RWZI, `N [mg/l]`, `P [mg/l]`, `Q-aselect [m3/d]`) %>%
  mutate(date = as.Date(Datum, format = "%d/%m/%Y")) %>%
  rename(type = RWZI,
         N_mgl_gemeten = `N [mg/l]`,
         P_mgl_gemeten = `P [mg/l]`,
         Q_m3d = `Q-aselect [m3/d]`) %>%
  filter(type %in% subsetWWTP) %>%
  mutate(type = gsub("rwzi ", "WWTP", type)) %>%
  mutate(Q_ld = Q_m3d * 1000,
         N_gd_gemeten = (N_mgl_gemeten * Q_ld) / 1000,
         P_gd_gemeten = (P_mgl_gemeten * Q_ld) / 1000,
         N_mgl_verlaagd = ifelse(N_mgl_gemeten >= 10, 10, N_mgl_gemeten),
         P_mgl_verlaagd = ifelse(P_mgl_gemeten >= 0.7, 0.7, P_mgl_gemeten),
         N_gd_verlaagd = (N_mgl_verlaagd * Q_ld) / 1000,
         P_gd_verlaagd = (P_mgl_verlaagd * Q_ld) / 1000)

## Plotjes maken

eff_plot <- eff %>%
  dplyr::select(type, date, N_gd_gemeten, P_gd_gemeten, N_gd_verlaagd, P_gd_verlaagd) %>%
  pivot_longer(cols = c(N_gd_gemeten, P_gd_gemeten, N_gd_verlaagd, P_gd_verlaagd), names_to = "nutrient") %>%
  separate_wider_delim(cols = nutrient, delim = "_", names = c("nut", "unit", "modification")) %>%
  mutate(value_kg = value / 1000) %>%
  filter(date > as.Date("2016-12-31"),
         date < as.Date("2022-01-01"))

plotEffluent <- ggplot(data = eff_plot, aes(x = date, y = value_kg, color = modification)) + 
  geom_line() + 
  facet_wrap(type ~ nut, scales = "free_y", ncol = 2) +
  theme_classic2() + 
  ylab("") +
  xlab("")
plotEffluent

ggsave(file.path(folderOutput, "Effluent_gemeten_gdag_verlaagd_20172021.png"),
       plotEffluent,
       height = 15,
       width = 5)

eff_plot_mgl <- eff %>%
  dplyr::select(type, date, N_mgl_gemeten, P_mgl_gemeten, N_mgl_verlaagd, P_mgl_verlaagd) %>%
  pivot_longer(cols = c(N_mgl_gemeten, P_mgl_gemeten, N_mgl_verlaagd, P_mgl_verlaagd), names_to = "nutrient") %>%
  separate_wider_delim(cols = nutrient, delim = "_", names = c("nut", "unit", "modification")) %>%
  mutate(plot_name_for_nutrient = paste0(nut, " (mg/l)")) %>%
  mutate(plot_name_for_RWZI = gsub("RWZI", "RWZI ", type)) %>%
  filter(date > as.Date("2016-12-31"),
         date < as.Date("2022-01-01"))

plotEffluentmgl <- ggplot(data = eff_plot_mgl, aes(x = date, y = value, color = modification)) + 
  geom_line() + 
  facet_wrap(plot_name_for_RWZI ~ plot_name_for_nutrient, 
             scales = "free_y", ncol = 2,
             strip.position = "left") +
  scale_y_continuous(limits = c(0, NA), expand = c(0.1,0)) + 
  theme_bw() + 
  theme(strip.placement = "outside",
        strip.background = element_rect(color = "white", fill = "white")) + 
  ylab("") +
  xlab("")
plotEffluentmgl

ggsave(file.path(folderOutput, "Effluent_mgl_gemetenVSverlaagd_20172021.png"),
       plotEffluentmgl,
       height = 13,
       width = 7)

## End plotjes maken

eff_select <- eff %>%
  dplyr::select(type, date, N_gd_gemeten, P_gd_gemeten, N_gd_verlaagd, P_gd_verlaagd) %>%
  pivot_longer(cols = c(N_gd_gemeten, P_gd_gemeten, N_gd_verlaagd, P_gd_verlaagd), names_to = "nutrient")

effInt <- left_join(datums, eff_select, by = join_by(date)) %>%
  pivot_wider(names_from = c(type, nutrient), values_from = "value", ) %>%
  mutate(NA_NA = NULL) 

## interpolate vrachten voor RWZI's
effInt[4:47] <- apply(effInt[4:47], 2, FUN = function(x) zoo::na.approx(x, na.rm = F, rule = 2:1))

effInt_long <- effInt %>%
  pivot_longer(WWTPLemmer_N_gd_gemeten:WWTPJoure_P_gd_verlaagd) %>%
  separate_wider_delim(cols = name, delim = "_", names = c("type", "nutrient", "unit", "scenario")) %>%
  dplyr::select(date, year, month, type, nutrient, scenario, value, unit) %>%
  filter(date < as.Date("2022-01-01"))

fwrite(effInt_long, file.path(folderOutput, "forNutrientCalculations", "NPLoad_WWTP_gday_scenHuidigVerlaagd_interpolated.csv"))



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## E.3 External canals -------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

mp_vector <- conn_nutrients_merge %>%
  filter(Water_source_type %in% "External inflow") %>%
  mutate(Nutrient_source_sel = as.numeric(as.character(gsub("MP", "", Nutrient_source)))) %>%
  distinct(Nutrient_source_sel) 

## Both measurement files were provided by Wetterskip Fryslan (as is)
MP20172021 <- fread(file = file.path(folderInput, "Excel", "SEF data 2017-2021.csv"), skip = 9) %>%
  mutate(value = as.numeric(as.character(gsub(",",".", WaardeN))),
         date = as.Date(Datum, format = "%d-%m-%Y")) %>%
  dplyr::select(Mp, date, Parameter, Eenheid, value) 
MP2022 <- read_excel(file.path(folderInput, "Excel", "SEF data Overzicht N P januari 2022.xlsx")) %>%
  mutate(Mp = as.numeric(`Meetpunt code`),
         date = as.Date(Datum)) %>%
  rename(Parameter = "Parameter naam",
         value = "Waarde") %>%
  dplyr::select(Mp, date, Parameter, Eenheid, value) 
MP <- rbind(MP20172021, MP2022)
rm(MP20172021, MP2022)

MP_sel <- MP %>%
  filter(Parameter %in% c("fosfor totaal", "stikstof totaal")) %>%
  filter(Mp %in% unlist(mp_vector)) %>%
  mutate(unit = gsub(" N| P", "", Eenheid),
         nutrient = gsub("mg |/l", "", Eenheid),
         type = "External inflow", 
         scenario = "metingen") %>%
  rename(name = Mp) %>%
  dplyr::select(date, name, nutrient, value)

MP_int <- left_join(datums, MP_sel, by = join_by(date)) %>%
  pivot_wider(names_from = c(name, nutrient), values_from = "value", ) %>%
  mutate(NA_NA = NULL) 

## interpolate vrachten 
MP_int[4:19] <- apply(MP_int[4:19], 2, FUN = function(x) zoo::na.approx(x, na.rm = F, rule = 2:1)) ## 1 = NA, 2 = nearest number extrapolate

MP_int_long <- MP_int %>%
  pivot_longer(`779_P`:`214_N`) %>%
  separate_wider_delim(cols = name, delim = "_", names = c("type", "nutrient")) %>%
  mutate(type = paste0("MP", type),
         unit = "mg/l",
         scenario = "metingen") %>%
  dplyr::select(date, year, month, type, nutrient, scenario, value, unit) %>%
  filter(date < as.Date("2022-01-01"))

fwrite(MP_int_long, file.path(folderOutput, "forNutrientCalculations", "NPLoad_External_mgl_scenHuidig_interpolated.csv"))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## E.4 Total load calculation -------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## ~~~~~~~~~~~~~~~~~~~~~~~~~
## get files
## ~~~~~~~~~~~~~~~~~~~~~~~~~

## get nutrients
## you need to run E.1 - E.3 to create the files with the nutrients (present on the next 3 lines) 
externalNutrients <- fread(file.path(folderOutput, "forNutrientCalculations", "NPLoad_External_mgl_scenHuidig_interpolated.csv"))
externalNutrients$date <- as.Date(externalNutrients$date)
meadowNutrients <- fread(file.path(folderOutput, "forNutrientCalculations", "NPLoad_MeadowSoil_mgl_median_scenHuidig_interpolated.csv"))
WWTPNutrients <- fread(file.path(folderOutput, "forNutrientCalculations", "NPLoad_WWTP_gday_scenHuidigVerlaagd_interpolated.csv"))

## get lateral flows 
## you need to run section C. to acquire the lateralFlowForLoads file
lateralFlowForLoads <- fread(file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForLateralLoads.csv")))

## get mapping (loaded in Section 1.)
# conn_nutrients_merge

## Get connections between laterals & externals and 2045 nutrient changes
nutrients2045 <- openxlsx::read.xlsx(filePolders2045)
meadows2045 <- fread(fileConnMeadowDelineation) %>%
  left_join(., nutrients2045, by = join_by("Naam" == "Deelgebied_PCLake")) %>%
  pivot_longer(cols = c(N__perc_2045, P__perc_2045)) %>%
  separate(name, into = c("nutrient", "unit"), sep = "__") %>%
  mutate(unit = NULL,
         Deelgebied = NULL) %>% ## deelgebied has longer names for some areas
  rename(perc_2045 = "value") %>%
  mutate(lateral_name = gsub("GPG_", "Lat_", GPGIDENT))

externals2045 <- fread(fileConnExternalDelineation) %>%
  dplyr::select(MEETPUNTCO, Naam) %>%
  left_join(., nutrients2045, by = join_by("Naam" == "Deelgebied_PCLake")) %>%
  pivot_longer(cols = c(N__perc_2045, P__perc_2045)) %>%
  separate(name, into = c("nutrient", "unit"), sep = "__") %>%
  mutate(unit = NULL,
         Deelgebied = NULL) %>% ## deelgebied has longer names for some areas
  rename(perc_2045 = "value") %>%
  mutate(MEETPUNTCO_2 = paste0("MP", MEETPUNTCO))
externals2045_ijsselmeer <- data.frame(MEETPUNTCO = c("127", "127"),
                                       Naam = c("IJsselmeer", "IJsselmeer"),
                                       nutrient = c("N", "P"),
                                       perc_2045 = c(0, 0),
                                       MEETPUNTCO_2 = c("MP127", "MP127"))
externals2045 <- rbind(externals2045, externals2045_ijsselmeer)


## ~~~~~~~~~~~~~~~~~~~~~~~~~
## prepare loads for meadows
## ~~~~~~~~~~~~~~~~~~~~~~~~~

## laterals m3/s always remain the same, no influence from sobek
conn_nutrients_meadows <- conn_nutrients_merge %>%
  filter(Water_source_type %in% c("Polder meadow")) #%>%
#mutate(Sobek_segment_name_short = gsub("(.+)(Lat*.+)", "\\2", Sobek_segment_name, perl = T))
# which(!lateralFlowForLoads$name %in% conn_nutrients_meadows$Sobek_segment_name_short)
# conn_nutrients_meadows$Sobek_segment_ID_NEW %in% unique(meadows2045$lateral_name)

meadowNutrients <- meadowNutrients %>%
  mutate(Nutrient_source = forcats::fct_recode(type, !!!c(Sand = "Zand",
                                                          Peat = "Veen",
                                                          Clay_south = "Klei zuid",
                                                          Clay_north = "Klei noord"))) %>%
  mutate(Date = as.Date(date))

nutrientMeadows_gemetenToekomst <- lateralFlowForLoads %>%
  filter(name %in% conn_nutrients_meadows$Sobek_segment_ID_NEW) %>%
  filter(Date >= as.Date("2017-01-01")) %>%
  rename(discharge_m3s = "value") %>%
  left_join(., conn_nutrients_meadows, by = join_by(name == "Sobek_segment_ID_NEW")) %>%
  left_join(., meadowNutrients, by = join_by(Date, Nutrient_source), relationship = "many-to-many") %>%
  mutate(nutrient_load_gd = ((value) * lateral_in_m3s) * (60 * 60 * 24),
         date = as.Date(Date)) %>%
  dplyr::select(date, Lake, name, nutrient, nutrient_load_gd) %>%
  left_join(., meadows2045, by = join_by("name" == "lateral_name", nutrient)) %>%
  mutate(nutrient_load_gd_2045 = nutrient_load_gd + (nutrient_load_gd * (perc_2045 / 100))) %>%
  group_by(Lake, date, nutrient) %>%
  dplyr::summarise(metingen__lake_nutrient_load_gd = sum(nutrient_load_gd),
                   toekomst__lake_nutrient_load_gd = sum(nutrient_load_gd_2045)) %>%
  pivot_longer(cols = c("metingen__lake_nutrient_load_gd", "toekomst__lake_nutrient_load_gd"), 
               names_to = "scenario",
               values_to = "lake_nutrient_load_gd") %>%
  mutate(scenario = gsub("__lake_nutrient_load_gd", "", scenario)) %>%
  mutate(source = "lateral") %>%
  arrange(Lake, date, nutrient, source, scenario, lake_nutrient_load_gd) %>%
  ungroup() %>%
  dplyr::select(Lake, date, nutrient, source, scenario, lake_nutrient_load_gd) ## sorteren van de gegevens

rm(list = c("lateralFlowForLoads", "meadowNutrients", "conn_nutrients_meadows"))


## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## prepare loads for external discharges
## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## select the right mapping sections
conn_nutrients_external <- conn_nutrients_merge %>%
  filter(Water_source_type %in% "External inflow")


## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## prepare loads for WWTPs
## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

conn_nutrients_wwtp <- conn_nutrients_merge %>%
  filter(Water_source_type %in% "WWTP") %>%
  dplyr::select(Lake, Channel_name, Nutrient_source)
#filter(!Lake %in% c("Langweerder Wielen", "Wijde Ee")) ## remove dubbele Joure & Drachten WWTP, should fix this later on, with flow direction for example
## some moments in winter do show that Sneekermeerwater ends up in Langweerder Wielen, and therefore the WWTP will also end up there.
## furthermore, I could check the WWTP fractions as well! Then I could scale it, according to their presence
## but for now, lets get things running

## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## start loop
## ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## opties loadings:
## metingen, wwtp_toekomst, polder_toekomst, beide_toekomst

## loop over scenarios

#scen_loop <- scenarios$ScenarioID[1:109]
scen_loop <- scenarios$ScenarioID[1:6]

for(selected_scen in scen_loop){
  
  ## selected_scen = "scen_3"
  wwtp   <- scenarios[scenarios$ScenarioID %in% selected_scen, "PCLake_belastingnaam_wwtp"]
  polder <- scenarios[scenarios$ScenarioID %in% selected_scen, "PCLake_belastingnaam_polder"]
  hydrod <- scenarios[scenarios$ScenarioID %in% selected_scen, "PCLake_inlaatbeheernaam"]
  
  print(paste0("Working on: ", selected_scen, "."))
  
  ## get Sobek channel discharges
  ## you need to run section C. to acquire the channelFlowForLoads file
  ## - includes external flows
  channelFlowForLoads <- fread(file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForExternalLoads_", hydrod, ".csv")))
  
  ## verbinden aan meetpunten middels conn_nutrient_external file
  ## meetpunten verbinden aan nutrientconcentraties middels externalNutrients df
  nutrientExternal_gemetenToekomst <- channelFlowForLoads %>%
    left_join(., conn_nutrients_external, by = join_by(location == Sobek_segment_ID_NEW)) %>%
    filter(Water_source_type %in% c("External inflow")) %>%
    mutate(date = as.Date(time)) %>%
    left_join(., externalNutrients, by = join_by(date, Nutrient_source == type), relationship = "many-to-many") %>%
    mutate(unit2 = "g/m3",
           nutrient_load_gd = (value * inflow_discharge_m3s) * (60 * 60 * 24) ) %>% ## omrekenen naar gm3d
    dplyr::select(Lake, date, Lake_inflow_branch, Nutrient_source, nutrient, nutrient_load_gd) %>%
    left_join(., externals2045, by = join_by(Nutrient_source == MEETPUNTCO_2, nutrient)) %>%
    mutate(nutrient_load_gd_2045 = nutrient_load_gd + (nutrient_load_gd * (perc_2045 / 100))) %>%
    group_by(Lake, date, nutrient) %>%
    dplyr::summarise(metingen__lake_nutrient_load_gd = sum(nutrient_load_gd),
                     toekomst__lake_nutrient_load_gd = sum(nutrient_load_gd_2045)) %>%
    pivot_longer(cols = c("metingen__lake_nutrient_load_gd", "toekomst__lake_nutrient_load_gd"), 
                 names_to = "scenario",
                 values_to = "lake_nutrient_load_gd") %>%
    mutate(scenario = gsub("__lake_nutrient_load_gd", "", scenario)) %>%
    mutate(source = "external") %>%
    arrange(Lake, date, nutrient, source, scenario, lake_nutrient_load_gd) %>%
    ungroup() %>%
    dplyr::select(Lake, date, nutrient, source, scenario, lake_nutrient_load_gd) ## sorteren van de gegevens
  
  rm("channelFlowForLoads")
  
  ## ## Langweerderwielen 3 indien daar stroom richting langweerderwielen, dan aandeel RWZI Joure in LWW3 naar LWW
  ## De Leien 1 stroom richting de leien dan RWZI Drachten naar DL 
  streamflow <- fread(file.path(folderOutput, "forNutrientCalculations", paste0("dtFlowForWWTPLoads_", hydrod, ".csv")))
  streamflow2 <- streamflow %>%
    mutate(date = as.Date(Date)) %>%
    mutate(rwzi = ifelse(Channel_name == "Langweerder Wielen_3", "WWTP_Joure", "WWTP_Drachten"),
           lake = ifelse(rwzi == "WWTP_Joure" & flowDirectionToLake == "inflow", "Langweerder Wielen",
                         ifelse(rwzi == "WWTP_Joure" & flowDirectionToLake == "outflow", "Sneekermeer",
                                ifelse(rwzi == "WWTP_Drachten" & flowDirectionToLake == "inflow", "De Leien", "Wijde Ee")))) %>%
    dplyr::select(date, rwzi, lake)
  
  
  nutrientWWTP_gemetenToekomst <- WWTPNutrients %>%
    mutate(type_rename = gsub("WWTP", "WWTP_", type)) %>%
    mutate(date = as.Date(date)) %>%
    dplyr:: select(date, type_rename, nutrient, scenario, value, unit) %>%
    filter(type_rename %in% unlist(unique(conn_nutrients_wwtp$Nutrient_source))) %>%
    right_join(., conn_nutrients_wwtp, by = join_by(type_rename == "Nutrient_source"), relationship = "many-to-many") %>%
    pivot_wider(names_from = c("Lake", "Channel_name"), names_sep = "__", values_from = value) %>%
    left_join(., streamflow2, by = join_by(date, type_rename == "rwzi")) %>%
    mutate(`De Leien__De Leien_1adj` = ifelse(lake == "De Leien", `De Leien__De Leien_1`, 0),
           `Wijde Ee__Wijde Ee_3adj` = ifelse(lake == "Wijde Ee", `Wijde Ee__Wijde Ee_3`, 0),
           `Langweerder Wielen__Langweerder Wielen_3adj` = ifelse(lake == "Langweerder Wielen", `Langweerder Wielen__Langweerder Wielen_3`, 0),
           `Sneekermeer__Sneekermeer_4adj` = ifelse(lake == "Sneekermeer", `Sneekermeer__Sneekermeer_4`, 0)) %>%
    mutate(lake = NULL,
           `De Leien__De Leien_1` = NULL,
           `Wijde Ee__Wijde Ee_3` = NULL,
           `Langweerder Wielen__Langweerder Wielen_3` = NULL,
           `Sneekermeer__Sneekermeer_4` = NULL) %>%
    rename(`De Leien__De Leien_1` = "De Leien__De Leien_1adj",
           `Wijde Ee__Wijde Ee_3` = "Wijde Ee__Wijde Ee_3adj",
           `Langweerder Wielen__Langweerder Wielen_3` = "Langweerder Wielen__Langweerder Wielen_3adj",
           `Sneekermeer__Sneekermeer_4` = "Sneekermeer__Sneekermeer_4adj") %>%
    mutate(type_rename = NULL) %>%
    pivot_longer(cols = !c(date, nutrient, scenario, unit),
                 names_to = c("Lake", "Channel_name"), names_sep = "__",
                 values_drop_na = T) %>%
    group_by(Lake, date, nutrient, scenario) %>%
    dplyr::summarise(lake_nutrient_load_gd = sum(value)) %>%
    mutate(source = "wwtp") %>% 
    dplyr::select(Lake, date, nutrient, source, scenario, lake_nutrient_load_gd) %>%
    mutate(scenario = forcats::fct_recode(scenario, !!!c(toekomst = "verlaagd",
                                                         metingen = "gemeten"))) #%>%
  #mutate(check = paste0(date, Lake, nutrient, scenario))
  
  ## check if all instances are there
  # test <- expand.grid(date = unique(nutrientWWTP_gemetenToekomst$date),
  #             Lake = unique(nutrientWWTP_gemetenToekomst$Lake),
  #             nutrient = c("N", "P"),
  #             scenario = c("metingen", "toekomst")) %>%
  #   mutate(check = paste0(date, Lake, nutrient, scenario))
  # 
  # test$check[which(!test$check %in% nutrientWWTP_gemetenToekomst$check)]
  
  ## nutrientWWTP_gemetenToekomst
  ## nutrientMeadows_gemetenToekomst
  
  ## combine the loadings for the meadows, wwtp and externals (via the lakes)
  loading <- rbind(nutrientExternal_gemetenToekomst, 
                   nutrientMeadows_gemetenToekomst, 
                   nutrientWWTP_gemetenToekomst) %>%
    mutate(lake_area = as.numeric(plyr::mapvalues(Lake, ## meren koppelen aan oppervlakken
                                                  from = lakes$node_name_Johanna, 
                                                  to = lakes$surfaceArea_m2,
                                                  warn_missing = F)),
           nutrient_load_gm2d = lake_nutrient_load_gd / lake_area ) %>%
    ## filter on the scenarios!!
    filter((source %in% "wwtp" & scenario %in% wwtp) | 
             (source %in% c("external", "lateral") & scenario %in% polder)) %>%
    group_by(Lake, date, nutrient) %>%
    dplyr::summarise(nutrient_load_lake_sum_gm2d = sum(nutrient_load_gm2d)) %>%
    pivot_wider(names_from = nutrient, values_from = nutrient_load_lake_sum_gm2d) %>%
    mutate(dTime = as.numeric(date - as.Date("2017-01-01")),
           name = paste0("Set", plyr::mapvalues(Lake, from = lakes$node_name_Johanna, to = lakes$node_nr, warn_missing = F)),
           mPLoadEpi = round(P, 10),
           mNLoadEpi = round(N, 10)) %>%
    filter(!dTime < 0) %>%
    ungroup() %>%
    dplyr::select(dTime, name, mPLoadEpi, mNLoadEpi)
  
  rm("nutrientExternal_gemetenToekomst")
  
  
  dirOut <- file.path(folderInput, "Txt", "NLoad_PLoad", paste0(selected_scen, "_h", hydrod, "_p", polder, "_wwtp", wwtp)) 
  if(!dir.exists(dirOut)){dir.create(dirOut)}
  for(i in c("mPLoadEpi", "mNLoadEpi")){
    for(j in paste0("Set", seq(0, 13, 1))){
      
      # i <- "mPLoadEpi"
      # j <- "Set0"
      
      dt <- loading %>%
        filter(name %in% j) %>%
        dplyr::select(c(dTime, all_of(i))) %>%
        rename(dValue = i) %>%
        mutate(`-1` = -1)
      
      sink(file.path(dirOut, paste0(i, "_", j, ".txt", sep = "")), append = T)
      write.table(dt, row.names = F, quote = FALSE, sep = "\t")
      writeLines("-1")
      sink()
    }
  }
}

rm(wwtp, polder, scen_loop, selected_scen, i, j, hydrod, externalNutrients, 
   dt, conn_nutrients_external, loading, nutrientMeadows_gemetenToekomst, nutrientWWTP_gemetenToekomst)



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## F. Calculate fetch -------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Run section B first for etm_melt!

##~~~~~~~~~~~~~~~~~~
## Wind section
##~~~~~~~~~~~~~~~~~~

## direction from which the wind blows
## 360 degrees = north
##  90 degrees = east 
## 180 degrees = south
## 270 degrees = west

## wind speed and wind direction are measured 10m above ground level. Wind speed at ground level can be different, but is not available. 
## there are two options for wind speed available via the KNMI --> FG and FHVEC, daily mean and vector mean. I took the daily mean as this is more representative of the wind during the whole day. 

## load and format wind data
dtWind <- etm_melt %>%
  filter(variable %in% c("FG", "DDVEC")) %>%
  filter(YYYYMMDD > 20161231 &  YYYYMMDD < 20220101) %>%
  mutate(year = as.numeric(substr(YYYYMMDD, 1, 4)),
         month = as.numeric(substr(YYYYMMDD, 5, 6))) %>%
  dplyr::select(YYYYMMDD, year, month, variable, value) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(FG_ms = FG / 10) ## there is no zero wind value after 1964. 

dtWind_meanDDVEC <- dtWind %>%
  group_by(year, month) %>%
  summarise(meanMonthly_DDVEC = mean(DDVEC))

dtWind$jaar <- as.factor(dtWind$year) ## for plotting

## (visual) inspection of wind data
windRose(dtWind, type = "jaar", ws = "FG_ms", wd = "DDVEC", angle = 20, width = 0.5, grid.line = 2.5)
## wind komt hoofdzakelijk uit het zuidwesten en gemiddeld zo'n 4.5 m/s. 
## Meeste jaren lijken op elkaar, alleen 2021 ziet er wat anders uit, met ook wind uit het noorden
windRose(dtWind, ws = "FG_ms", wd = "DDVEC", angle = 20, width = 0.5, grid.line = 2.5)

rm(list = c("dfWind")) ## clean up environment


##~~~~~~~~~~~~~~~~~
## Map section ~~~~
##~~~~~~~~~~~~~~~~~

## NB: Please make sure that you are using a cartesian coordinate projection in meters for your shapefile!
##     A cartesian projection assumes a flat surface, while for a geographic projection, the sphere of the earth is also part of the equation. 
##     e.g. Amersfoort / RD New projection is a cartesian projection in meters, while the WGS84 is a geographic projection with latitudes and longitudes. 
##     This is why Amersfoort / RD New works well with my script: you can put a shapefile with this projection type onto a grid with a resolution of 1 and then you'll immediately get the right distances in meters. 
##
##     The CRS defines the projection of the shapefile. (http://wiki.bk.tudelft.nl/toi-pedia/Coordinate_reference_systems)
##     There are different types of projection and you can transform one into another in QGIS if you wanted to (see: https://docs.qgis.org/2.8/en/docs/training_manual/vector_analysis/reproject_transform.html). 
##     But you can also use R (there's an example of a reprojection starting from line 106). 

NLplus <- rnaturalearth::ne_countries(country = c("Netherlands", "Germany", "Belgium", "France"), scale = 10, returnclass = "sf")
frisian_lakes <- st_read(fnShapeFrisianLakes)
frisian_lakes$Naam <- seq(1, nrow(frisian_lakes), 1)
frisian_lakes[frisian_lakes$Naam %in% c(120, 111, 119, 110), "Label_numb"] <- "13" ## Tjeukemeer
frisian_lakes[frisian_lakes$Naam %in% c(59, 63, 66, 51, 65, 60, 61, 58, 62, 64, 43), "Label_numb"] <- "8" ## Fluessen / Hegemeer
frisian_lakes[frisian_lakes$Naam %in% c(84, 85), "Label_numb"] <- "7" ##  Oudegaasterbrekken
frisian_lakes[frisian_lakes$Naam %in% c(127, 126, 56), "Label_numb"] <- NA ##  Not part of PCLake
#frisian_lakes[frisian_lakes$label %in% "N8", "Label_numb"] <- NA
frisian_lakes$label_numb_full <- ifelse(!is.na(frisian_lakes$Label_numb), paste0("N", frisian_lakes$Label_numb), NA)
frisian_lakes_v2 <- frisian_lakes[!is.na(frisian_lakes$label_numb_full), ]

frisian_lakes_v3 <- frisian_lakes %>%
  group_by(label_numb_full) %>% 
  summarize(geometry = st_union(geometry)) %>%
  filter(!is.na(label_numb_full))

ggplot() +
  geom_sf(data = NLplus, color = "darkgrey", fill = "snow2", size = 0.2) + 
  geom_sf(data = frisian_lakes, color = "black", fill = "darkgrey") + 
  geom_sf(data = frisian_lakes_v3, color = "#6599FF", fill = "#6599FF") + 
  #geom_sf(data = df_union_cast, fill = "red") + 
  #geom_sf_label(data = frisian_lakes, aes(label = Naam), size = 2, position = position_dodge2(width = 0.001)) + 
  coord_sf(xlim = c(5.3, 6.15), ylim = c(52.78, 53.25), expand = FALSE) +
  #coord_sf(xlim = c(5.45, 5.65), ylim = c(52.90, 53.0), expand = FALSE) ## Tjeukemeer
  #coord_sf(xlim = c(5.7, 5.9), ylim = c(52.85, 52.92), expand = FALSE) ## Tjeukemeer
  theme(panel.grid.major = element_blank(), 
        panel.background = element_rect(fill ="aliceblue"),
        axis.ticks = element_blank(),
        axis.text = element_blank(),
        axis.title = element_blank())


##~~~~~~~~~~~~~~~~~~~~~~~
## Fetch calculation ~~~~ 
##~~~~~~~~~~~~~~~~~~~~~~~

## In my example the lake contains small island, I do not take their presence into account
## as I do a simple cumulative summation (every part of the grid that is water is included)
## a (probably slight) overestimation of the value is the result in this case

# Rotate an sf geom around a center point. If no center is
# specified then it rotates around the center of the geom.
# This is technically an affine transformation: https://r-spatial.github.io/sf/articles/sf3.html#affine-transformations-1
# https://stackoverflow.com/questions/31873151/how-rotate-map-in-r
st_ellide_rotate = function(x, degrees, center_coords=NULL){
  if(degrees < -360 | degrees > 360) stop('Degrees must be in the range -360 to 360')
  x = sf::st_combine(x)
  if(is.null(center_coords)){
    center_coords = sf::st_centroid(x)
  }
  radians = degrees * pi/180
  transform_matrix = matrix(c(cos(radians), sin(radians), -sin(radians), cos(radians)), 2, 2)
  return((x-center_coords) * transform_matrix + center_coords)
}

## this function rotates the polygon of the lake according to the wind direction. 
## if you plot the polygon including its rotation, it should seem as if the wind blows from left to right over the plot window
## the rotation_function is manipulation so the initial position is as if the wind blows from the north. 
rotation_function <- function(rotation, polyChosen){
  if(!is.numeric(rotation)) {stop("Rotation value is not numeric.")}
  
  ## debug
  # rotation <- 90
  # polyChosen <- frisian_lakes_v3[13,]
  
  polyRotated <- st_ellide_rotate(polyChosen, degrees = rotation - 90, center_coords = NULL)
  st_crs(polyRotated) <- st_crs(polyChosen) ## comes from: raster package
  # plot(polyRotated)
  
  return(polyRotated)
}

## this function converts polygons to rasters and then to matrices
## the resulting matrix contains the shape of the polygon as 0's and 1's (the 1's present the lake). 
## as we convert the polygon from an Amersfoort projection in meters with a resolution of one, each matrix cell
## represents 1 meter of the lake
polygon2raster2matrix2df <- function(polyChosen, resolution, selected_data_to_rasterize, background_value){
  
  # resolution <- 1
  # background_value <- 0
  # polyChosen <- st_cast(lWind[[1]], "POLYGON")
  
  x_ext <- ceiling(abs(st_bbox(polyChosen)[3] - st_bbox(polyChosen)[1]))
  y_ext <- ceiling(abs(st_bbox(polyChosen)[4] - st_bbox(polyChosen)[2]))
  
  polyEmpty <- raster(ncol = x_ext, nrow = y_ext)
  extent(polyEmpty) <- st_bbox(polyChosen)
  res(polyEmpty) <- resolution
  raster::crs(polyEmpty) <- st_crs(polyChosen)$wkt
  
  polyChosen2 <- as_Spatial(polyChosen)
  
  ## field = 1, stands for absence / presence with a value of 1 if present. 
  ## If you want to be more specific and chose a column name, you have to convert the data to a spatial*DataFrame, see lines 106+. 
  rasterChosen <- rasterize(polyChosen2, polyEmpty, field = 1, background = background_value)
  #plot(rasterChosen)
  #polyChosen$area_ha
  
  matrixChosen <- as.matrix(rasterChosen)
  
  matrixCumSumLength <- apply(matrixChosen, 2, FUN = function(x) max(cumsum(x))) ## adding up over each row and taking the maxes. 
  
  max_matrix <- max(matrixCumSumLength)
  mean_matrix <- mean(matrixCumSumLength)
  
  df <- data.frame(max = max_matrix, mean = mean_matrix)
  
  return(df)
  
}


## Further prep the data for the fetch calculation
frisian_lakes2matrix <- frisian_lakes_v3
frisian_lakes2matrix[6, ] <-  st_cast(frisian_lakes2matrix[6, ], "POLYGON")[2,] 
## Tjeukemeer consists of 2 parts, 
# however you cannot merge these parts as they're completely separate. I'm keeping the large part as for fetch this would be the pars that counts
# plot(frisian_lakes_v3[6, ])


## Start calculating the fetches 
## This is a loooong calculation (20 - 30 min?)
## I haven't looked into speeding it up as I need to do it only once

lFetch <- list()
lWind <- list()
lWind_matrix <- list()
for(i in 1:nrow(frisian_lakes2matrix)){
  # i <- 14
  
  name_lake <- frisian_lakes2matrix$label_numb_full[i]
  print(name_lake)
  lake <- frisian_lakes2matrix[i, ]
  
  ## here we apply the rotation function of the mean wind directions
  ## we end up with a list of polygons that have been rotated according to the wind directions
  lWind <- lapply(dtWind_meanDDVEC$meanMonthly_DDVEC, rotation_function, polyChosen = lake)
  
  ## here we apply the polygon2raster2matrix function to the list of rotated polygons
  ## we end up with a list of matrices with zero's and ones. 
  lWind_df <- lapply(lWind, polygon2raster2matrix2df, resolution = 1, background_value = 0)
  
  dfWind_check <- rbindlist(lWind_df)
  
  lFetch[[paste0(name_lake)]] <- cbind(dtWind_meanDDVEC, dfWind_check, Node = name_lake) ## creating an overview of max and mean fetches
  #saveRDS(lFetch, file.path(dirShell, "work_cases", nameWorkCase, "input", "lFetch.RDS"))
  
  rm(list = c("lWind", "lWind_matrix", "lWind_matrix_cumsum", "lWind_matrix_cumsum_lengths"))
}

vA <- rbindlist(lFetch[1:12])
vB <- rbindlist(lFetch[13:14])
colnames(vB) <- colnames(vA)
Fetch <- rbind(vA, vB)

fwrite(Fetch, file.path(folderOutput, "dfFetch.csv"))

Fetch %>% 
  group_by(Node) %>%
  summarise(round(mean(Fetch_max), 0))



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## G. Combine forcing files for scenario runs----------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comb_scen <- scenarios$ScenarioID[1:6] # 109
dirOutScenFiles <- file.path(folderInput, "Txt")

for(comb_scen_sel in comb_scen){
  
  # comb_scen_sel <- "scen_1"
  
  print(comb_scen_sel)
  
  ## copy from
  hydrodyn_folder  <- list.files(file.path(dirOutScenFiles, "Q_Depth", scenarios[scenarios$ScenarioID %in% comb_scen_sel, "PCLake_inlaatbeheernaam"]), full.names = T)
  windlicht_folder <- list.files(file.path(dirOutScenFiles, "Wind_Licht", scenarios[scenarios$ScenarioID %in% comb_scen_sel, "PCLake_klimaat"]), full.names = T)
  nutrient_folder  <- list.files(file.path(dirOutScenFiles, "NLoad_PLoad",  paste0(comb_scen_sel, 
                                                                                   "_h", scenarios[scenarios$ScenarioID %in% comb_scen_sel, "PCLake_inlaatbeheernaam"], 
                                                                                   "_p", scenarios[scenarios$ScenarioID %in% comb_scen_sel, "PCLake_belastingnaam_polder"], 
                                                                                   "_wwtp", scenarios[scenarios$ScenarioID %in% comb_scen_sel, "PCLake_belastingnaam_wwtp"])), full.names = T)
  
  ## copy to
  dirOutScenSub <- file.path(folderInput, "Txt", "_Scenarios_completeInput", comb_scen_sel)
  if(!dir.exists(dirOutScenSub)){dir.create(dirOutScenSub)}
  file.copy(from = hydrodyn_folder, to = dirOutScenSub)
  file.copy(from = windlicht_folder, to = dirOutScenSub)
  file.copy(from = nutrient_folder, to = dirOutScenSub)
  
}

rm(dirOutScenSub, dirOutScenFiles, comb_scen, comb_scen_sel,
   hydrodyn_folder, windlicht_folder, nutrient_folder)

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## H. Create initial conditions -----------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Run section 5 first. 

## Open file and ensure that InitCalc is set at 1
folderTxtScen1 <- file.path(folderTxt, "_Scenarios_completeInput", "scen_1")

lDATM_SETTINGS <- PCModelReadDATMFile_PCLakeSplus(fileXLS = fileXls,
                                                  locFORCING = 'txt',
                                                  folderTXT = folderTxtScen1)


## Change the sediment settings of each lake
for(i in lakes$node_nr){
  #i <- lakes$node_nr[1]
  lDATM_SETTINGS$params[[paste0("sSet", i)]] <- adjustSedimentParamSettings_PCLakeSplus(lDATM_SETTINGS$params, paste0("sSet", i), sediment_type = unlist(lakes[lakes$node_nr %in% i, "sediment_type"]))
}

## set the run on one year (this will be year 2017 for this particular run)
lDATM_SETTINGS$run_settings['dReady', 'Set0'] <- 1

## InitCalc should be one if you're starting afresh (no restart file in use)
lDATM_SETTINGS$params['InitCalc', ]

## Run section 5 to get the dfNodes, dfNetwork and tran_subst
## Load the fraction list here. 
##    - If you don't have this file yet, run section D to get the fractions list. 
lFracForc <- readRDS(file.path(folderInput, "RDS", "listFracties_q1721.RDS"))

## get all initial values from the fraction list and merge with the network list
dfFracForc <- rbindlist(lFracForc, idcol = "param_names") %>%
  filter(time == 0) %>%
  dplyr::select(param_names, value)
dfNetwork2 <- left_join(dfNetwork, dfFracForc, by = join_by(param_names)) %>%
  mutate(fraction = value)

## create the CPP files with dfNetwork2 and dfNodes
PCModelAdjustlDATMandCPPfiles_PCLakeSplus(dirSHELL = dirShell,
                                          nameWORKCASE = nameWorkCase,
                                          dfNODES = dfNodes,
                                          dfNETWORK = dfNetwork2,
                                          dfSUBST = tran_subst,
                                          lDATM = lDATM_SETTINGS)

## ~103 sec to compile
system.time({PCModelCompileModelWorkCase(dirSHELL = dirShell,
                                         nameWORKCASE = nameWorkCase)})

## ~50 sec to run the model
system.time({PCModel_run01 <- PCModelNetworkRun(lDATM = lDATM_SETTINGS,
                                                dfNETWORK = dfNetwork2,
                                                lFRACFORC = lFracForc,
                                                dirSHELL = dirShell,
                                                dfSUBST = tran_subst,
                                                integrator_method = "euler", 
                                                nameWORKCASE = nameWorkCase,
                                                initializeModel = T)})

fwrite(PCModel_run01$output, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", paste0("Run", "0", ".csv")))
## run one is done

## get restart for next run
restart_01 <- PCModelRestartConditions(PCModel_run01, day = 365, network = T, dfNODES = dfNodes)
fwrite(restart_01, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", paste0("Run0_restart.csv")))

## NOW OUTSIDE THE R SCRIPT: Set initCalc on 0 in excelfile

lDATM_SETTINGS <- PCModelReadDATMFile_PCLakeSplus(fileXLS = fileXls,
                                                  locFORCING = 'txt',
                                                  folderTXT = folderTxtScen1)

## Change the sediment settings of each lake
for(i in lakes$node_nr){
  #i <- lakes$node_nr[1]
  lDATM_SETTINGS$params[[paste0("sSet", i)]] <- adjustSedimentParamSettings_PCLakeSplus(lDATM_SETTINGS$params, paste0("sSet", i), sediment_type = unlist(lakes[lakes$node_nr %in% i, "sediment_type"]))
}

## run for one year
lDATM_SETTINGS$run_settings['dReady', 'Set0'] <- 1

col_restart <- colnames(restart_01)[grep("Set", colnames(restart_01))]
for(i in 1:length(col_restart)){
  # i <- 1
  col_sel <- col_restart[i]
  lDATM_SETTINGS$states[restart_01$variable_short, col_sel] <- restart_01[[col_sel]]
}


PCModelAdjustlDATMandCPPfiles_PCLakeSplus(dirSHELL = dirShell,
                                          nameWORKCASE = nameWorkCase,
                                          dfNODES = dfNodes,
                                          dfNETWORK = dfNetwork2,
                                          dfSUBST = tran_subst,
                                          lDATM = lDATM_SETTINGS)

system.time({PCModelCompileModelWorkCase(dirSHELL = dirShell,
                                         nameWORKCASE = nameWorkCase)})

system.time({PCModel_run02 <- PCModelNetworkRun(lDATM = lDATM_SETTINGS,
                                                dfNETWORK = dfNetwork2,
                                                lFRACFORC = lFracForc,
                                                dirSHELL = dirShell,
                                                dfSUBST = tran_subst,
                                                integrator_method = "euler", 
                                                nameWORKCASE = nameWorkCase,
                                                initializeModel = T)})

#fwrite(PCModel_run02$output, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", paste0("Run", 1, ".csv")))

## run 2 is done, all settings are loop ready
## but run the first loop manually with PCModel_run02 as input!!

## loop the run for 49 extra times to reach new restart conditions
for(i in 4:50){
  
  # i <- 3
  print(i)
  
  ## !!!! check if you use the right restart (PCModel_run02 vs PCModel_run03)
  #restart_02 <- PCModelRestartConditions(PCModel_run02, day = 365, network = T, dfNODES = dfNodes)
  restart_02 <- PCModelRestartConditions(PCModel_run03, day = 365, network = T, dfNODES = dfNodes)
  fwrite(restart_02, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", paste0("Run", i, "_restart.csv")))
  
  
  col_restart <- colnames(restart_02)[grep("Set", colnames(restart_02))]
  for(j in 1:length(col_restart)){
    # j <- 1
    col_sel <- col_restart[j]
    lDATM_SETTINGS$states[restart_02$variable_short, col_sel] <- restart_02[[col_sel]]
  }
  
  PCModelAdjustlDATMandCPPfiles_PCLakeSplus(dirSHELL = dirShell,
                                            nameWORKCASE = nameWorkCase,
                                            dfNODES = dfNodes,
                                            dfNETWORK = dfNetwork2,
                                            dfSUBST = tran_subst,
                                            lDATM = lDATM_SETTINGS)
  
  PCModel_run03 <- PCModelNetworkRun(lDATM = lDATM_SETTINGS,
                                     dfNETWORK = dfNetwork2,
                                     #dfINITIAL_STATES = lDATM_SETTINGS$states,
                                     lFRACFORC = lFracForc,
                                     dirSHELL = dirShell,
                                     dfSUBST = tran_subst,
                                     integrator_method = "euler", 
                                     nameWORKCASE = nameWorkCase,
                                     initializeModel = T)
  
  if(i >= 48){fwrite(PCModel_run03$output, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", paste0("Run", i, ".csv")))}
  # fwrite(restart, file.path(dirShell, "work_cases", nameWorkCase, "output", paste0("VM_1519_klots0p16_Fe40_s.csv")))
  
  i <- i + 1
  
}

## Check restart loop
sel_cols <- c("time", paste0(PCModelRestartConditions(provideRestartCol = T), rep(paste0("N", seq(0, 13, 1)), each = 134)))
restart_files <- grep("49.csv|50.csv", list.files(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization")), value = T)
loaded_restart_files <- lapply(restart_files, function(x){y <- fread(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", x))})
dfRestart <- rbindlist(loaded_restart_files, idcol = "name")
dfRestart$time2 <- seq(0, nrow(dfRestart)-1, 1)
# dfRestart2 <- dfRestart[, ..sel_cols]
dfRestart_check <- dfRestart[dfRestart$name %in% c(1, 2) &
                               dfRestart$time %in% 365,]
dfRestart_check$uNTotInEpiN13 <- as.numeric(dfRestart_check$uNTotInEpiN13)

dfR_long <- pivot_longer(dfRestart_check, cols = -c(name, time, int), names_to = "var")
dfR_wide <- pivot_wider(dfR_long, names_from = "name", values_from = "value")
dfR_wide$check_percentage <- ((dfR_wide$`1` - dfR_wide$`2`) / dfR_wide$`1`) * 100
## everything except for the error terms < 1% change from end of one run to end of the next. 

## save restart file from saved output (this is a bit different than a regular save) 
#output_run49 <- fread(file.path(dirShell, "work_cases", nameWorkCase, "output", "Run49.csv"))
#results_run49 <- list(a = data.frame(c = 1), output = as.data.frame(output_run49))
#restart_49 <- PCModelRestartConditions(results_run49, day = 365, network = T, dfNODES = dfNodes)
#fwrite(restart_49, file.path(dirShell, "work_cases", nameWorkCase, "output", paste0("restart_y2013_50yearSpinUp.csv")))


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## I. Run all scenarios -------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## First: 
##
## - Run section 1.
##   this will get you the scenario file, amongst others
##
## - Run section 5.
##   this will get you the dfNetwork and dfNodes files, plus the tran_subst file

## load restart file
restart_baseline <- fread(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "initialization", "Run50_restart.csv"))
col_restart <- colnames(restart_baseline)[grep("Set", colnames(restart_baseline))]

## 7 uur om 109 scenario's te draaien
## 7 * 60 / 109 = net geen 4 min per scenario
for(loop in scenarios$ScenarioID[1:6]){ ## 109
  
  ## debug
  # loop <- scenarios$ScenarioID[1:109][1]
  
  hydrodynamics <- scenarios[scenarios$ScenarioID %in% loop, "PCLake_inlaatbeheernaam"]
  
  ## 
  folderTxtScen <- file.path(folderTxt, "_Scenarios_completeInput", loop)
  
  lDATM_SETTINGS <- PCModelReadDATMFile_PCLakeSplus(fileXLS = fileXls,
                                                    locFORCING = 'txt',
                                                    folderTXT = folderTxtScen)
  
  ## Set average temp to 13.5 degrees Celcius for the future climate scenarios
  if(!(loop %in% c(paste0("scen_", c(1:13)), paste0("scen_14_", c(49:96))))){lDATM_SETTINGS$params['cTmAveEpi', c(4:17)] <- 13.5}
  
  ## InitCalc should be zero if you're using a restart file
  # lDATM_SETTINGS$params['InitCalc', ]
  
  ## Use restart data 
  ## (to save time, the restart file itself is loaded outside of the loop)
  for(i in 1:length(col_restart)){
    # i <- 1
    col_sel <- col_restart[i]
    lDATM_SETTINGS$states[restart_baseline$variable_short, col_sel] <- restart_baseline[[col_sel]]
  }
  
  ## Change the sediment settings of each lake
  for(i in lakes$node_nr){
    #i <- lakes$node_nr[1]
    lDATM_SETTINGS$params[[paste0("sSet", i)]] <- adjustSedimentParamSettings_PCLakeSplus(lDATM_SETTINGS$params, paste0("sSet", i), sediment_type = unlist(lakes[lakes$node_nr %in% i, "sediment_type"]))
  }
  #lDATM_SETTINGS$params[c( 118, 119, 80, 86, 87),] ## check sediment settings
  
  ## load the transport fraction list
  ##  - If you don't have the right files yet, run section D to get the fractions list. 
  lFracForc <- readRDS(file.path(folderInput, "RDS", paste0("listFracties_", hydrodynamics, ".RDS")))
  
  ## get all initial values from the fraction list and merge with the network list
  dfFracForc <- rbindlist(lFracForc, idcol = "param_names") %>%
    filter(time == 0) %>%
    dplyr::select(param_names, value)
  dfNetwork2 <- left_join(dfNetwork, dfFracForc, by = join_by(param_names)) %>%
    mutate(fraction = value)
  
  
  ## create the CPP files with dfNetwork2 and dfNodes
  PCModelAdjustlDATMandCPPfiles_PCLakeSplus(dirSHELL = dirShell,
                                            nameWORKCASE = nameWorkCase,
                                            dfNODES = dfNodes,
                                            dfNETWORK = dfNetwork2,
                                            dfSUBST = tran_subst,
                                            lDATM = lDATM_SETTINGS)
  
  ## ~103 sec to compile
  #system.time({PCModelCompileModelWorkCase(dirSHELL = dirShell,
  #                                         nameWORKCASE = nameWorkCase)})
  
  ## ~50 sec to run the model
  ## Scen 1 - 225.80 sec? 
  system.time({PCModel_run01 <- PCModelNetworkRun(lDATM = lDATM_SETTINGS,
                                                  dfNETWORK = dfNetwork2,
                                                  lFRACFORC = lFracForc,
                                                  dirSHELL = dirShell,
                                                  dfSUBST = tran_subst,
                                                  integrator_method = "euler", 
                                                  nameWORKCASE = nameWorkCase,
                                                  initializeModel = T)})
  
  fwrite(PCModel_run01$output, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios", paste0("Run_", loop, ".csv")))
  
}

## ~4 min per loop: ong 7 uur voor alle runs. 



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## J. Subset files (for app) --------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

fnScenFiles <- list.files(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios"), 
                          pattern = "Run_scen",
                          full.names = T)


## Select columns of interest
library(tidyr)
for(selScenFile in c(1, 102:106)){ #1:length(fnScenFiles)){
  ## selScenFile <- 1
  
  export_name <- gsub("C:/Users/LilithK/Documents/PCModel/PCModel - work version/Licence_agreement/I_accept/PCModel1350/PCModel/3.00/Models/PCLake+/6.13.16/PCShell/work_cases/FrieseBoezem_SEF/output/runs/scenarios/Run_scen_",
                      "", fnScenFiles[[selScenFile]], fixed = T) %>%
    gsub(".csv", "", .)
  
  dtScen <- fread(fnScenFiles[[selScenFile]]) %>%
    dplyr::select(grep("Surf|Hyp|WMN|SMN|BlueS|GrenS|CyanS|DiatS|NH4S|NO3S|PO4S|DetS", colnames(.), value = T, invert = T)) %>%
    dplyr::select(grep("time|uDepthW|uLOut|uVWind|uQ|aTm|uPLoad|uNLoad|oPO4|oPTot|oNTot|oNO3|oNH4|PTranWEpiUpstTot|NTranWEpiUpstTot|Dif|oO2|oSiO2|oChla|oDDiat|oDGren|oDBlue|oNDet|oDDet|oPDet|sDVeg|ExtCoef|aSecchiT|aDPisc|aDFiJv|aDFiA|Error", colnames(.), value = T))
  #grep("uQ", colnames(dtScen), value = T)
  colnames(dtScen)
  
  fwrite(dtScen, file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios", paste0("RunColSel_", export_name, ".csv")))
  
}


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## K. Plots -------------------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## adj scenario table
scenarios$Naam
scenarios$connect <- gsub("scen_", "", scenarios$ScenarioID)

## Load data 
fileNamesSelCols <- list.files(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios"), 
                               pattern = "RunColSel_", full.names = T)

## Functions
my_quantile <- function(x, probs) {
  tibble(quant = quantile(x, probs), probs = probs)
}

## connect pars
parameters <- data.frame(obs = c("sCHLFa4", "Ntot", "NO3", "NH4", 
                                 "Ptot", "PO4", 
                                 "O2", 
                                 "T", 
                                 "ZICHT",
                                 "Fish adult",
                                 "Fish juvenile",
                                 "Fish piscivorous"),
                         mod = c("oChlaEpi", "oNTotWEpi", "oNO3WEpi", "oNH4WEpi",
                                 "oPTotWEpi", "oPO4WEpi",
                                 "oO2WEpi", "aTmEpi", "aSecchiT",
                                 "aDFiAd", "aDFiJv", "aDPisc"),
                         full_params2 = c("'Chl-a'~~~('mgChl' %.% 'm'^-3)", 
                                          "'Tot. N'~~~('gN' %.% 'm'^-3)", "NO[3]~~~('gN' %.% 'm'^-3)", "NH[4]~~~('gN' %.% 'm'^-3)",
                                          "'Tot. P'~~~('gP' %.% 'm'^-3)", "PO[4]~~~('gP' %.% 'm'^-3)",
                                          "O[2]~~~( gO[2] %.% 'm'^-3)", "'Temperature'~~~( degree ~'C')", "'Secchi'~~~'depth'~('m')",
                                          "'Fish ad.'~~~('gDW' %.% 'm'^-2)", "'Fish juv.'~~~('gDW' %.% 'm'^-2)", "'Fish pisc.'~~~('gDW' %.% 'm'^-2)"),
                         full_params = c("Chl-a (mgl x m-3)", 
                                         "Ntot (gN x m-3)", "NO3 (gN x m-3)", "NH4 (gN x m-3)",
                                         "Ptot (gP x m-3)", "PO4 (gP x m-3)",
                                         "O2", "T (C)", "Secchi depth (m)",
                                         "Fish ad. (gDW x m-2)", "Fish juv. (gDW x m-2)", "Fish pisc. (gDW x m-2)"))

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## K.1 Validation plots -------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Load measurements
meting <- fread(file.path(folderInput, "measurements", "Metingen_2017tot2021.txt")) %>%
  mutate(ZICHT = ZICHT/100) %>%
  pivot_longer(cols = -c(days, locatie)) %>%
  rename(node = locatie,
         variable = name) %>%
  mutate(date = as.Date("2017-01-01") + days,
         lake_names = plyr::mapvalues(node, 
                                      from = paste0("N", lakes$node_nr),
                                      to = paste0(paste0("N", lakes$node_nr), ": ", lakes$node_name_Nederlands),
                                      warn_missing = F),
         plot_variable = plyr::mapvalues(variable, 
                                         from = parameters$obs,
                                         to = parameters$full_params,
                                         warn_missing = F)) %>%
  filter(node %in% paste0("N", seq(0, 13))) %>%
  mutate(lake_names_factor = factor(lake_names, levels = gtools::mixedsort(unique(lake_names))))


## Load model results
baseline <- fread(fileNamesSelCols[grep("RunColSel_1.csv", fileNamesSelCols)]) %>%
  #dplyr::select(grep("uPTotInEpi|uNTotInEpi", colnames(.), value = T, invert = T)) %>%
  dplyr::select(grep("oChlaEpiN|oPTotWEpi|oNTotWEpi|oNO3WEpi|oNH4WEpi|oPO4WEpi|oO2WEpi|aSecch|aTm|time", colnames(.), value = T)) %>%
  pivot_longer(cols = !c(time)) %>%
  mutate(node = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\2", name, perl = T),
         variable = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\1", name, perl = T),
         name = NULL,
         node = factor(node, levels = paste0("N", seq(0, 13, 1))),
         year = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "year"),
         month = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "month"),
         date = as.Date("2017-01-01") + time,
         lake_names = plyr::mapvalues(node, 
                                      from = paste0("N", lakes$node_nr),
                                      to = paste0(paste0("N", lakes$node_nr), ": ", lakes$node_name_Nederlands),
                                      warn_missing = F),
         plot_variable = plyr::mapvalues(variable, 
                                         from = parameters$mod,
                                         to = parameters$full_params,
                                         warn_missing = F)) %>%
  mutate(lake_names_factor = factor(lake_names, levels = gtools::mixedsort(unique(lake_names))),
         ylab_variables = plyr::mapvalues(variable, 
                                          from = parameters$mod,
                                          to = parameters$full_params2,
                                          warn_missing = F))

plot_variable_sep <- parameters$full_params2
names(plot_variable_sep) <- parameters$full_params

## Plot results all in one big plot
paper_val_plot <- ggplot() +
  geom_line(data = baseline, aes(date, value), linewidth = 0.3) +
  geom_point(data = meting, aes(date, value), color = "red", cex = 0.2) + 
  #scale_color_manual(values = colors, name = "Lake") +
  scale_y_continuous(expand = c(0, 0), 
                     limits = c(0, NA)) +
  scale_x_date(expand = c(0, 0), date_labels = "'%y") + 
  theme_bw() +
  #labs(y = eval(parse(text = paste0(parameters[parameters$mod %in% i, "full_params"])))) + 
  xlab("") + 
  ylab("") +
  facet_grid(plot_variable ~ lake_names_factor, 
             scales = "free_y", 
             switch = "y",
             labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + # node = as_labeller(lake_names),
  theme(strip.background.x = element_rect(fill = "white", colour = "black"),
        strip.background.y = element_rect(fill = "white", colour = NA),
        strip.placement = "outside",
        panel.spacing = unit(0.5, "lines"))
paper_val_plot

## save the plot
ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots",  paste0("validation_plot.png")),
       #width = 9.9, height = 6.6, 
       width = 25, height = 12,
       paper_val_plot)


## Plot subset of results all in one big plot
unique(baseline$lake_names_factor)
baseline_lakesub <- baseline %>%
  filter(lake_names_factor %in% c("N1: Bergumermeer", "N4: Pikmeer", "N8: Fluessen/Heegermeer",
                                  "N12: Groote Brekken", "N11: Slotermeer"))
meting_lakesub <- meting %>%
  filter(lake_names_factor %in% unique(baseline_lakesub$lake_names))

paper_val_lakesub_plot <- ggplot() +
  geom_line(data = baseline_lakesub, aes(date, value), linewidth = 0.3) +
  geom_point(data = meting_lakesub, aes(date, value), color = "red", cex = 0.2) + 
  #scale_color_manual(values = colors, name = "Lake") +
  scale_y_continuous(expand = c(0, 0), 
                     limits = c(0, NA)) +
  scale_x_date(expand = c(0, 0), date_labels = "'%y") + 
  theme_bw() +
  #labs(y = eval(parse(text = paste0(parameters[parameters$mod %in% i, "full_params"])))) + 
  xlab("") + 
  ylab("") +
  facet_grid(plot_variable ~ lake_names_factor, 
             scales = "free_y", 
             switch = "y",
             labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + # node = as_labeller(lake_names),
  theme(strip.background.x = element_rect(fill = "white", colour = "black"),
        strip.background.y = element_rect(fill = "white", colour = NA),
        strip.placement = "outside",
        panel.spacing = unit(0.5, "lines"))
paper_val_lakesub_plot

## save the plot
ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots", paste0("validation_plot_notitie.png")),
       #width = 9.9, height = 6.6, 
       width = 210, height = 297, units = "mm",
       paper_val_lakesub_plot)

## Plot results per substance
for(subst in unique(baseline$variable)){
  
  ## subst <- unique(baseline$variable)[1]
  
  baseline_subst <- baseline %>%
    filter(variable %in% subst)
  ylab_text <- unique(baseline_subst$ylab_variables)
  
  meting_subst <- meting %>%
    filter(plot_variable %in% unique(baseline_subst$plot_variable))
  
  paper_val_subst_plot <- ggplot() +
    geom_line(data = baseline_subst, aes(date, value), linewidth = 0.3) +
    geom_point(data = meting_subst, aes(date, value), color = "red", cex = 0.2) + 
    #scale_color_manual(values = colors, name = "Lake") +
    scale_y_continuous(expand = c(0, 0), 
                       limits = c(0, NA)) +
    scale_x_date(expand = c(0, 0), date_labels = "'%y") + 
    theme_bw() +
    #labs(y = eval(parse(text = paste0(parameters[parameters$mod %in% i, "full_params"])))) + 
    xlab("") + 
    ylab(eval(parse(text = ylab_text))) + 
    facet_wrap("lake_names_factor", 
               scales = "fixed", 
               #switch = "y",
               ncol = 3, 
               labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + # node = as_labeller(lake_names),
    theme(strip.background.x = element_rect(fill = "white", colour = "black"),
          strip.background.y = element_rect(fill = "white", colour = NA),
          strip.placement = "outside",
          panel.spacing = unit(0.5, "lines"))
  paper_val_subst_plot
  
  ## save the plot
  ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots", paste0("validation_plot_", subst, ".png")),
         #width = 9.9, height = 6.6, 
         width = 6, height = 8,
         paper_val_subst_plot)
  
  
}



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## K.2 Calculate means for climate scenarios & build climate plots ------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Run section K first

## Because the subset of variables is too big for my laptop to handle 96 cases at the same time
## I'm splitting the dataset in two groups here
## This requires some manual fiddling and running the following section twice
## To create the two averages datasets for the climate scenarios

## Load data 
fileNamesSelCols_climScen_future <- grep(paste(paste0("RunColSel_14_", c(1:48), ".csv"), collapse = "|"), fileNamesSelCols, value = T)
fileNamesSelCols_climScen_present <- grep(paste(paste0("RunColSel_14_", c(49:96), ".csv"), collapse = "|"), fileNamesSelCols, value = T)


## Climate data 
plotList_clim <- list()
for(i in 1:length(fileNamesSelCols_climScen_present)){
  
  ## i <- 1
  print(i)
  scen_name <- gsub("C:/Users/LilithK/Documents/PCModel/PCModel - work version/Licence_agreement/I_accept/PCModel1350/PCModel/3.00/Models/PCLake+/6.13.16/PCShell/work_cases/FrieseBoezem_SEF/output/runs/scenarios/RunColSel_", 
                    "", 
                    fileNamesSelCols_climScen_present[[i]],
                    fixed = T) %>%
    gsub(".csv", "", ., fixed = T)
  
  plotList_clim[[scen_name]] <- fread(fileNamesSelCols_climScen_present[[i]]) %>%
    #dplyr::select(grep("uPTotInEpi|uNTotInEpi", colnames(.), value = T, invert = T)) %>%
    #dplyr::select(grep("oChlaEpiN|oPTotWEpi|oNTotWEpi|oNO3WEpi|oNH4WEpi|oPO4WEpi|oO2WEpi|aSecch|aTm|aDPisc|aDFiJv|aDFiAd|Dif|time", colnames(.), value = T)) %>%
    mutate_if(is.character, as.numeric) %>%
    pivot_longer(cols = !c(time)) %>%
    mutate(node = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\2", name, perl = T),
           variable = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\1", name, perl = T),
           name = NULL,
           node = factor(node, levels = paste0("N", seq(0, 13, 1))),
           year = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "year"),
           month = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "month"),
           date = as.Date("2017-01-01") + time,
           lake_names = plyr::mapvalues(node, 
                                        from = paste0("N", lakes$node_nr),
                                        to = paste0(paste0("N", lakes$node_nr), ": ", lakes$node_name_Nederlands),
                                        warn_missing = F),
           plot_variable = plyr::mapvalues(variable, 
                                           from = parameters$mod,
                                           to = parameters$full_params,
                                           warn_missing = F)) %>%
    mutate(scenario_number = scen_name, 
           scenario_name = plyr::mapvalues(scen_name, from = scenarios$connect, to = scenarios$Naam, warn_missing = F))
  
  
}

## calculate bandwidths
dtClim <- rbindlist(plotList_clim)
rm(plotList_clim)

dtClim2 <- dtClim %>%
  mutate(timeperiod = ifelse(scenario_number %in% paste0("14_", seq(1, 48, 1)),
                             "future", "present")) %>%
  group_by(timeperiod, node, variable, year, month, time, date, lake_names, plot_variable) %>%
  filter(time < 1825) %>% ## I probably miss the final day sometimes in my forcings, a limited number of values goes to inifinity
  dplyr::summarise(mean = mean(value), 
                   sd = sd(value), 
                   my_quantile(value, probs = c(0.05, .95)), 
                   n = n()) %>%
  pivot_wider(names_from = probs, names_prefix = "quant_", values_from = quant) %>%
  mutate(lake_names_factor = factor(lake_names, levels = gtools::mixedsort(unique(lake_names))),
         ylab_variables = plyr::mapvalues(variable, 
                                          from = parameters$mod,
                                          to = parameters$full_params2, 
                                          warn_missing = F))
rm(dtClim)
## last day something goes wrong for 14_30 and 14_?   
#x <- dtClim[dtClim$node %in% c("N0") & dtClim$variable %in% c("oChlaEpi") &
#         dtClim$year == 4 & dtClim$month == 12 & dtClim$time == 1825, ]
#y14_30 <- dtClim[dtClim$scenario_number %in% c("14_30"),]


## Save the average data as a set that can be plotted together with the rest of the scenarios
## format = time, all variables wide (with Nxx attached to the ends) 
dtClim_save <- dtClim2 %>%
  ungroup() %>%
  dplyr::select(time, node, variable, mean, timeperiod) %>%
  mutate(variable_new = paste0(variable, node),
         variable = NULL,
         node = NULL) %>%
  pivot_wider(id_cols = c(timeperiod, time), names_from = variable_new, values_from = mean) 

fwrite(dtClim_save %>%
         filter(timeperiod %in% "present") %>%
         mutate(timeperiod = NULL),
       file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios", "RunColSel_14present.csv"))
fwrite(dtClim_save %>%
         filter(timeperiod %in% "future") %>%
         mutate(timeperiod = NULL), 
       file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios", "RunColSel_14future.csv"))


## Make one series of plots with the bandwidth of the climate scenarios baseline vs future
for(vars in unique(dtClim2$variable)){
  
  # vars <- unique(dtClim2$variable)[1]
  
  dtClim_sub <- dtClim2 %>%
    filter(variable %in% vars)
  
  ylab_text <- unique(dtClim_sub$ylab_variables)
  #ylab_text <- "'Fish ad.'~~~('gDW' %.% 'm'^-2)" 
  plot_variable_sep <- plyr::mapvalues(unique(dtClim_sub$plot_variable),
                                       from = parameters$full_params,
                                       to = parameters$full_params2,
                                       warn_missing = F)
  
  clim_plot <- ggplot() +
    geom_ribbon(data = dtClim_sub, aes(x = date, ymin = `quant_0.05`, ymax = `quant_0.95`, fill = timeperiod), alpha = 0.5) + 
    geom_line(data = dtClim_sub, aes(date, mean, linetype = timeperiod), linewidth = 0.3) +
    scale_y_continuous(expand = c(0, 0), 
                       limits = c(0, NA)) +
    scale_x_date(expand = c(0, 0), date_labels = "'%y") + 
    theme_bw() +
    xlab("") + 
    ylab(eval(parse(text = ylab_text))) + 
    facet_wrap("lake_names_factor", 
               scales = "fixed", 
               ncol = 3, 
               labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + 
    theme(strip.background.x = element_rect(fill = "white", colour = "black"),
          strip.background.y = element_rect(fill = "white", colour = NA),
          strip.placement = "outside",
          panel.spacing = unit(0.5, "lines"))
  clim_plot
  
  #actualClimPlots[[vars]] <- clim_plot
  
  ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", paste0("scenario_clim_plot_", vars, ".png")),
         width = 7, height = 8, 
         clim_plot)
  
}



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## K.3 Plot means & time series for all scenarios -----------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Run section K.2 first to get the average values for the climate scenarios

## Calculate summer averages for chl-a, po4, ptot, no3, ntot
fileNamesSelCols <- list.files(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios"), pattern = "RunColSel_", full.names = T)
fileNamesSelCols_all <- fileNamesSelCols[grep("RunColSel_14_", fileNamesSelCols, invert = T)]

scenario_data <- list()
for(i in 1:length(fileNamesSelCols_all)){
  
  ## i <- 1
  print(i)
  scen_name <- gsub("C:/Users/LilithK/Documents/PCModel/PCModel - work version/Licence_agreement/I_accept/PCModel1350/PCModel/3.00/Models/PCLake+/6.13.16/PCShell/work_cases/FrieseBoezem_SEF/output/runs/scenarios/RunColSel_", 
                    "", 
                    fileNamesSelCols_all[[i]],
                    fixed = T) %>%
    gsub(".csv", "", ., fixed = T)
  
  scenario_data[[i]] <- fread(fileNamesSelCols_all[[i]]) %>%
    #dplyr::select(grep("uPTotInEpi|uNTotInEpi", colnames(.), value = T, invert = T)) %>%
    dplyr::select(grep("oChlaEpiN|oPTotWEpi|oNTotWEpi|oNO3WEpi|oNH4WEpi|oPO4WEpi|oO2WEpi|aSecch|aTm|aDPisc|aDFiJv|aDFiAd|time", colnames(.), value = T)) %>%
    mutate_if(is.character, as.numeric) %>%
    pivot_longer(cols = !c(time)) %>%
    mutate(node = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\2", name, perl = T),
           variable = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\1", name, perl = T),
           name = NULL,
           node = factor(node, levels = paste0("N", seq(0, 13, 1))),
           year = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "year"),
           month = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "month"),
           date = as.Date("2017-01-01") + time,
           lake_names = plyr::mapvalues(node, 
                                        from = paste0("N", lakes$node_nr),
                                        to = paste0(paste0("N", lakes$node_nr), ": ", lakes$node_name_Nederlands),
                                        warn_missing = F),
           plot_variable = plyr::mapvalues(variable, 
                                           from = parameters$mod,
                                           to = parameters$full_params,
                                           warn_missing = F)) %>%
    mutate(scenario_number = scen_name, 
           scenario_name = plyr::mapvalues(scen_name, 
                                           from = scenarios$connect, 
                                           to = scenarios$Naam, warn_missing = F)) %>%
    mutate(lake_names_factor = factor(lake_names, levels = gtools::mixedsort(unique(lake_names))),
           ylab_variables = plyr::mapvalues(variable, 
                                            from = parameters$mod,
                                            to = parameters$full_params2, 
                                            warn_missing = F))
  
}

dtScenario <- rbindlist(scenario_data)
rm(scenario_data)


## PLOTTING

## scenarios

listScenarioPlots <- list()
for(j in unique(dtScenario$variable)){
  
  # j <- unique(dtScenario$variable)[1]
  
  dfScenario_sub <- dtScenario %>%
    filter(variable %in% j)
  
  ylab_text <- unique(dfScenario_sub$ylab_variables)
  plot_variable_sep <- plyr::mapvalues(unique(dfScenario_sub$plot_variable),
                                       from = parameters$full_params,
                                       to = parameters$full_params2,
                                       warn_missing = F)
  
  scen_plot <- ggplot() +
    geom_line(data = dfScenario_sub, aes(date, value, color = scenario_name), linewidth = 0.3) +
    scale_y_continuous(expand = c(0, 0), 
                       limits = c(0, NA)) +
    scale_x_date(expand = c(0, 0), date_labels = "'%y") +
    scale_color_discrete(name = "Scenario") +
    theme_bw() +
    xlab("") + 
    ylab(eval(parse(text = ylab_text))) + 
    facet_wrap("lake_names_factor", 
               scales = "fixed",
               ncol = 3,               
               labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + 
    theme(strip.background.x = element_rect(fill = "white", colour = "black"),
          strip.background.y = element_rect(fill = "white", colour = NA),
          strip.placement = "outside",
          panel.spacing = unit(0.5, "lines"))
  scen_plot
  
  listScenarioPlots[[j]] <- scen_plot
  
  ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots", paste0("scenario_plot_", j, ".png")),
         width = 10, height = 8, 
         scen_plot)
  
}

unique(dtScenario$variable)
listScenarioPlots[[7]]


## means

dfMeans <- dtScenario %>%
  mutate(season = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "season")) %>%
  group_by(scenario_number, scenario_name, lake_names, lake_names_factor, plot_variable, ylab_variables, variable, year, season) %>%
  dplyr::summarise(seasonal_mean = mean(value)) %>%
  mutate(year_real = 2017 + year)


listScenarioMeanPlots <- list()
for(j in unique(dfMeans$variable)){
  
  # j <- unique(dfMeans$variable)[1]
  
  dfMean_sub <- dfMeans %>%
    filter(variable %in% j,
           season %in% "summer")
  
  ylab_text <- unique(dfMean_sub$ylab_variables)
  plot_variable_sep <- plyr::mapvalues(unique(dfMean_sub$plot_variable),
                                       from = parameters$full_params,
                                       to = parameters$full_params2,
                                       warn_missing = F)
  
  scen_mean_plot <- ggplot() +
    geom_line(data = dfMean_sub, aes(year_real, seasonal_mean, color = scenario_name), linewidth = 0.3) +
    geom_point(data = dfMean_sub, aes(year_real, seasonal_mean, color = scenario_name)) +
    scale_y_continuous(expand = c(0, 0), 
                       limits = c(0, NA)) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_color_discrete(name = "Scenario") +
    theme_bw() +
    xlab("") + 
    ylab(eval(parse(text = ylab_text))) + 
    facet_wrap("lake_names_factor", 
               scales = "fixed",
               ncol = 3,               
               labeller = labeller(plot_variable = as_labeller(plot_variable_sep, label_parsed))) + 
    theme(strip.background.x = element_rect(fill = "white", colour = "black"),
          strip.background.y = element_rect(fill = "white", colour = NA),
          strip.placement = "outside",
          panel.spacing = unit(0.5, "lines"))
  scen_mean_plot
  
  listScenarioMeanPlots[[j]] <- scen_plot
  
  ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots",  paste0("scenario_summermean_plot_", j, ".png")),
         width = 10, height = 8, 
         scen_mean_plot)
  
}


##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## K.4 Technical check plots -------------------------------------------------
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


## Calculate summer averages for chl-a, po4, ptot, no3, ntot
fileNamesSelCols <- list.files(file.path(dirShell, "work_cases", nameWorkCase, "output", "runs", "scenarios"), pattern = "RunColSel_", full.names = T)
fileNamesSelCols_all <- fileNamesSelCols[grep("RunColSel_14_", fileNamesSelCols, invert = T)]

check_data <- list()
for(i in 1:length(fileNamesSelCols_all)){
  
  ## i <- 1
  print(i)
  scen_name <- gsub("C:/Users/LilithK/Documents/PCModel/PCModel - work version/Licence_agreement/I_accept/PCModel1350/PCModel/3.00/Models/PCLake+/6.13.16/PCShell/work_cases/FrieseBoezem_SEF/output/runs/scenarios/RunColSel_", 
                    "", 
                    fileNamesSelCols_all[[i]],
                    fixed = T) %>%
    gsub(".csv", "", ., fixed = T)
  
  test <- fread(fileNamesSelCols_all[[i]])
  colnames(test)
  
  check_data[[i]] <- fread(fileNamesSelCols_all[[i]]) %>%
    #dplyr::select(grep("uPTotInEpi|uNTotInEpi", colnames(.), value = T, invert = T)) %>%
    dplyr::select(grep("uPLoad|uNLoad|aTm|uLOut|UpstTot|uDepth|uVWind|uQ|time|Error", colnames(.), value = T)) %>%
    mutate_if(is.character, as.numeric) %>%
    pivot_longer(cols = !c(time)) %>%
    mutate(node = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\2", name, perl = T),
           variable = gsub("^([[:alnum:]]+)(N[[:digit:]]+$)", "\\1", name, perl = T),
           name = NULL,
           node = factor(node, levels = paste0("N", seq(0, 13, 1))),
           year = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "year"),
           month = PCModelTimeCuts(time, minyear = 0, maxyear = 5, type = "month"),
           date = as.Date("2017-01-01") + time,
           year = NULL,
           month = NULL,
           lake_names = plyr::mapvalues(node, 
                                        from = paste0("N", lakes$node_nr),
                                        to = paste0(paste0("N", lakes$node_nr), ": ", lakes$node_name_Nederlands),
                                        warn_missing = F)) %>%
    mutate(scenario_number = scen_name, 
           scenario_name = plyr::mapvalues(scen_name, from = scenarios$connect, to = scenarios$Naam, warn_missing = F)) %>%
    mutate(lake_names_factor = factor(lake_names, levels = gtools::mixedsort(unique(lake_names))))
  
}

dtCheck <- rbindlist(check_data)

listCheckPlots <- list()
for(j in unique(dtCheck$variable)){
  
  # j <- unique(dtCheck$variable)[1]
  
  dfCheck_sub <- dtCheck %>%
    filter(variable %in% j)
  
  check_plot <- ggplot() +
    geom_line(data = dfCheck_sub, aes(date, value, color = scenario_name), linewidth = 0.3) +
    scale_y_continuous(expand = c(0, 0), 
                       limits = c(0, NA)) +
    scale_x_date(expand = c(0, 0), date_labels = "'%y") +
    scale_color_discrete(name = "Scenario") +
    theme_bw() +
    xlab("") + 
    ylab(paste0(j)) + 
    facet_wrap("lake_names_factor", 
               scales = "free_y",
               ncol = 3) + 
    theme(strip.background.x = element_rect(fill = "white", colour = "black"),
          strip.background.y = element_rect(fill = "white", colour = NA),
          strip.placement = "outside",
          panel.spacing = unit(0.5, "lines"))
  check_plot
  
  listCheckPlots[[j]] <- check_plot
  
  ggsave(file.path(dirShell, "work_cases", nameWorkCase, "output", "plots", paste0("technicalCheck_plot_", j, ".png")),
         width = 10, height = 8, 
         check_plot)
  
}

library(plotly)
names(listCheckPlots)
ggplotly(listCheckPlots[[9]])


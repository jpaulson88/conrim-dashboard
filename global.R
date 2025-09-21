# ------------------------------------------------
# Load Libraries
# ------------------------------------------------
library(dplyr)
library(leaflet)
library(leaflet.extras)
library(leaflet.extras2)
library(leaflegend)
library(geojsonsf)
library(lubridate)
library(stringr)
library(shiny)
library(htmlwidgets)
library(sf)
library(shinymanager)
library(config)
library(shinyWidgets)
# ------------------------------------------------
# Load  source files
# ------------------------------------------------
source("utils.R")

# Load credentials list
conf <- config::get("credentials", file = "config.yml")
# Convert list of lists -> data.frame
credentials <- do.call(rbind, lapply(conf, as.data.frame, stringsAsFactors = FALSE))

# ------------------------------------------------
# Source Data Load
# ------------------------------------------------

#************ Read from local csv ***************# 
# New form data from local csv
#vht_data_new <- read.csv("./Data/CONRIM101_newform.csv")

#************ Read from Live API ***************# 
# New form data from server live api call.
 vht_data_new <- fetch_live_data()

# ------------------------------------------------
# Source Data Prep
# ------------------------------------------------

source("Data/getODK.R")   # This prepares vht_data_old, vht_data_new, vht_data_geo_* datasets

# ------------------------------------------------
# Source Modules
# ------------------------------------------------
source("modules/new_form_subcounty_paris_level.R")
source("modules/new_form_village_level.R")

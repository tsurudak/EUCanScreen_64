# This script is the main script for the EUCanScreen project. 
#
# It needs to be run before any other scripts and currently:
#   - load necessary packages/set up environment for project (Renv)
#   - define vectors containing
#        - EUCS colour codes (EUCS_colours, EUCS_mono)
#        - Screening age groups for all screening programs (screening_age_list,
#          NB: this also covers the screening ages for cervical screening),
#          breast (screening_age_list_breast) and colorectal (screening_age_list_crc) 
#        - countries of interest (EUCS_country_list) 
#   - define a data frame containing 
#        - country data including name, ISO A2 and A3 abbreviations, population 
#          data for the countries in EUCS_country_list (EUCS_countries)


# Install necessary packages ---------------------------------------------------

#uncomment if you need to install packages (should not be needed with Renv?)
list.of.packages <- c("countrycode",
                      "eurostat",
                      "ggplot2",
                      "giscoR",
                      "knitr",
                      "openxlsx",
                      "pivottabler",
                      "renv",
                      "rnaturalearthdata",
                      "rnaturalearth",
                      "sessioninfo",
                      "sf",
                      "tidyverse")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)>0) install.packages(new.packages)
rm(list=ls())
cat("All packages installed.")


# Load packages ----------------------------------------------------------------

library(countrycode)
library(eurostat)
library(ggplot2)
library(giscoR)
library(knitr)
library(openxlsx)
library(pivottabler)
library(renv)
library(rnaturalearthdata)
library(rnaturalearth)
library(sessioninfo)
library(sf)
library(tidyverse)



# Set up reproducible environment for project ----------------------------------

#renv::init()
#renv::update()


# Define EUCanScreen colour palette --------------------------------------------

#includes a few additional colours for improved contrast
EUCS_colours <- c("#e5e2ea", "#d5ceca", "#c4b7cc", "#aa80d6", 
                 "#a17bb6", "#75608C","#472b65")

EUCS_mono <- c("#d2c1e5", "#b99ed6", "#956dc1", "#6f439f", "#472b65")


# Define screening ages --------------------------------------------

screening_age_list <- c(                   "From 25 to 29 years",
                    "From 30 to 34 years", "From 35 to 39 years",
                    "From 40 to 44 years", "From 45 to 49 years",
                    "From 50 to 54 years", "From 55 to 59 years",
                    "From 60 to 64 years", "From 65 to 69 years",
                    "From 70 to 74 years")

screening_age_list_breast <- c(                "From 45 to 49 years",
                        "From 50 to 54 years", "From 55 to 59 years",
                        "From 60 to 64 years", "From 65 to 69 years",
                        "From 70 to 74 years")

screening_age_list_crc <- c("From 50 to 54 years", "From 55 to 59 years",
                            "From 60 to 64 years", "From 65 to 69 years",
                            "From 70 to 74 years")


# Define countries of interest --------------------------------------------

EUCS_country_list <- c("Austria",
                       "Belgium",
                       "Bulgaria",
                       "Croatia",
                       "Cyprus",
                       "Czechia",
                       "Denmark",
                       "Estonia",
                       "Finland",
                       "France",
                       "Germany",
                       "Greece",
                       "Hungary",
                       "Iceland",
                       "Ireland",
                       "Italy",
                       "Latvia",
                       "Liechtenstein",
                       "Lithuania",
                       "Luxembourg",
                       "Malta",
                       "Moldova",
                       "Montenegro",
                       "Netherlands",
                       "North Macedonia",
                       "Norway",
                       "Poland",
                       "Portugal",
                       "Romania",
                       "Slovakia",
                       "Slovenia",
                       "Spain",
                       "Sweden",
                       "Switzerland",
                       "Ukraine",
                       "United Kingdom"
                       )
  

#read in country data for EUCS country list 
EUCS_countries <- ne_countries(continent = c("Europe", "Asia"),
                          returnclass = "sf",
                          scale = 50, 
                          country = EUCS_country_list) 
EUCS_countries <- EUCS_countries |> 
      select(iso_a2_eh, iso_a3_eh, 
             name, name_long,
             geounit, formal_en, pop_est, pop_year, woe_note)
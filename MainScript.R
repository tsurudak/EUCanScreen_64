
# Install necessary packages ---------------------------------------------------

list.of.packages <- c("eurostat", 
                      "ggplot2",
                      "giscoR",
                      "knitr", 
                      "renv",
                      "rnaturalearthdata",
                      "rnaturalearth",
                      "sessioninfo",
                      "sf",
                      "tidyverse",
                      "countrycode")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)>0) install.packages(new.packages)
rm(list=ls())
cat("All packages installed.")


# Load packages ----------------------------------------------------------------

library(eurostat)
library(ggplot2)
library(giscoR)
library(knitr)
library(renv)
library(rnaturalearthdata)
library(rnaturalearth)
library(sessioninfo)
library(sf)
library(tidyverse)
library(countrycode)


# Set up reproducible environment for project ----------------------------------

renv::init()
renv::update()


# Define EUCanScreen colour palette --------------------------------------------

#includes a few additional colours for improved contrast
EUCS_colours = c("#e5e2ea", "#d5ceca", "#c4b7cc", "#aa80d6", 
                 "#a17bb6", "#75608C","#472b65")

EUCS_mono = c("#d2c1e5", "#b99ed6", "#956dc1", "#6f439f", "#472b65")

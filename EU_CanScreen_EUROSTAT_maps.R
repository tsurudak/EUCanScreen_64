
# Install necessary packages ---------------------------------------------------

list.of.packages <- c("eurostat", 
                      "ggplot2",
                      "giscoR",
                      "knitr", 
                      "rworldmap",
                      "session.info",
                      "sf",
                      "tidyverse",
                      "countrycode")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)>0) install.packages(new.packages)
rm(list=ls())
cat("All packages installed. ")


# Load packages ----------------------------------------------------------------

library(eurostat)
library(knitr)
library(ggplot2)
library(giscoR)
library(rnaturalearthdata)
library(rnaturalearth)
library(sessioninfo)
library(sf)
library(tidyverse)
library(countrycode)

# Define EUCanScreen colour palette --------------------------------------------

#includes a few additional colours for improved contrast
EUCS_colours = c("#e5e2ea", "#d5ceca", "#c4b7cc", "#aa80d6", 
                 "#a17bb6", "#75608C","#472b65")

EUCS_mono = c("#d2c1e5", "#b99ed6", "#956dc1", "#6f439f", "#472b65")

# Read in data -----------------------------------------------------------------

# Search for dataset
search_results <- search_eurostat("Immigration by age group, sex and country of birth",
                                  type = "dataset")

# We should only have one hit
kable(head(search_results))

# Get id from the search results table
id <- search_results$code[1]

# Check id
print(id)

# Get the corresponding table
# The table contains annual data, so we use a numeric time variable
# (if we use the default date format, yearly data would be coerced to be on the 
# first day of the year (e.g. 2000-01-01))
# we also use labels option to get human-readable labels with our data
migr_imm3ctb <- get_eurostat(id, 
                    time_format = "num", 
                    stringsAsFactors = TRUE,
                    type = "label")


#The structure of the data set can be investigated by using the str()
str(migr_imm3ctb)
#We can also look at the data variables with human readable names
print(label_eurostat_vars(id = id, names(migr_imm3ctb)))


#let's look at some of the data
kable(head(migr_imm3ctb))


#we are going to need population counts as well
population_data <- get_eurostat("demo_pjangroup", 
                                time_format = "num", 
                                stringsAsFactors = TRUE,
                                type = "label")
#get country codes for population data
population_data <- population_data %>% 
  mutate(country_code = countryname(geo, "iso2c")) 

# #get country codes (two letter) from eurostat
# country_codes <- rbind(eu_countries, ea_countries, 
#                        efta_countries, eu_candidate_countries)
# country_codes <- unique(country_codes)

# #and NUTS0 data with geographic information on country boundaries
# NUTS0_data <- get_eurostat_geospatial(year = "2021", 
#                                 resolution = 60,
#                                 nuts_level = "0",
#                                 output_class = "sf",
#                                 update_cache = TRUE, 
#                                 cache_dir = NULL, 
#                                 spatialtype = "RG"
#                                 )

#read in country data for mapping based on world map
countries <- ne_countries(continent = c("Europe", "Asia", "Africa"),
                          returnclass = "sf",
                          scale = 50)

countries <- countries %>%
  #drop population data (unknown source)
  select(c(iso_a2_eh))


# Data filtering/cleaning ------------------------------------------------------

screening_ages <- c("From 20 to 24 years", "From 25 to 29 years",
                   "From 30 to 34 years", "From 35 to 39 years",
                   "From 40 to 44 years", "From 45 to 49 years",
                   "From 50 to 54 years", "From 55 to 59 years",
                   "From 60 to 64 years", "From 65 to 69 years",
                   "From 70 to 74 years", "From 75 to 79 years")


#First: let's restrict the data set to only those who are around screening-age
#based on age reached during the year
migr_imm3ctb_screening2023_a <- migr_imm3ctb %>% 
  filter(agedef == "Age reached during the year",
         age %in% screening_ages,
         TIME_PERIOD == 2023,
         values > 0) %>% 
  #now let's aggregate the immigration counts up to "host" country
  #removing NA values from the calculation, then drops the grouping structure 
  #to return an ungrouped tibble/dataframe.
  group_by(geo, sex, age, agedef) %>%
  summarise(values = sum(values, na.rm = TRUE), .groups = 'drop') %>%
  filter(geo != "EU27_2020") %>% 
  #now we will rename values to immigrants
  rename(immigrants = values)

#That leaves out some countries where age is only given as "Age in completed years". 
#Let's include those as well
migr_imm3ctb_screening2023_b <- migr_imm3ctb %>% 
  filter(agedef == "Age in completed years",
         age %in% screening_ages,
         TIME_PERIOD == 2023,
         values > 0) %>% 
  #now let's aggregate the immigration counts up to "host" country
  #removing NA values from the calculation, then drops the grouping structure 
  #to return an ungrouped tibble/dataframe.
  group_by(geo, sex, age, agedef) %>%
  summarise(values = sum(values, na.rm = TRUE), .groups = 'drop') %>%
  filter(geo != "EU27_2020") %>% 
  #now we will rename values to immigrants
  rename(immigrants = values) %>% 
  #filter out countries given in migr_imm3ctb_screening2023_b
  filter(!geo %in% migr_imm3ctb_screening2023_a$geo)

#combine the two datasets 
migr_imm3ctb_screening2023 <- rbind(migr_imm3ctb_screening2023_a, migr_imm3ctb_screening2023_b)


population_data_screening2024 <- population_data %>%
  #First: let's restrict the data set to only those who are around screening-age
  #based on age in 2023
  filter(age %in% screening_ages,
         TIME_PERIOD == 2024,
         values > 0) %>% 
  #now let's aggregate the immigration counts up to "host" country
  #and drop the european area summary groups
  group_by(geo, country_code, sex, age) %>%
  summarise(values = sum(values, na.rm = TRUE), .groups = 'drop') %>%
  filter(geo != "European Union - 27 countries (from 2020)",
         geo != "Euro area - 19 countries  (2015-2022)",
         geo != "Euro area – 20 countries (2023-2025)") %>% 
  #now we will rename values to population
  rename(population = values) 


# Descriptve statistics --------------------------------------------------------

#merging population_data_screening2023 with migr_imm3ctb_screening2023
merged_dat <- migr_imm3ctb_screening2023 %>% 
  left_join(population_data_screening2024, by = c("geo", "sex", "age")) %>% 
  mutate(geo = as.character(geo))

# make separate datasets for different cancer types
breast_ages <- c("From 45 to 49 years",
                "From 50 to 54 years", "From 55 to 59 years",
                "From 60 to 64 years", "From 65 to 69 years",
                "From 70 to 74 years")
cervical_ages <- c("From 25 to 29 years",
                    "From 30 to 34 years", "From 35 to 39 years",
                    "From 40 to 44 years", "From 45 to 49 years",
                    "From 50 to 54 years", "From 55 to 59 years",
                    "From 60 to 64 years")
crc_ages <- c( "From 50 to 54 years", "From 55 to 59 years",
               "From 60 to 64 years", "From 65 to 69 years")

#breast cancer
merged_breast <- merged_dat %>% 
  filter(sex == "Females",
         age %in% breast_ages) %>% 
  #by iso_a2, calculate sum immigrants and population for the relevant age groups, then drop the grouping structure
  group_by(geo, country_code) %>% 
  summarise(immigrants = sum(immigrants, na.rm = TRUE),
            population = sum(population, na.rm = TRUE), .groups = 'drop') %>% 
  #now we can calculate the proportion of immigrants per country
    mutate(imm_prop = immigrants/population*100,
           imm_prop_int = round(imm_prop, 0),
           imm_prop_cat = cut(imm_prop, breaks = c(0, 5.0, 10.0, 15.0, 20.0, 25.0, 100.0))) 

#merge geometry data w/ merge(); full_join does not preserve data structure
merged_breast <- merge(countries, merged_breast, 
                     by.x = "iso_a2_eh", by.y= "country_code",
                     all = TRUE) 
class(merged_breast)


#cervical cancer
merged_cervical <- merged_dat %>% 
    filter(sex == "Females",
           age %in% cervical_ages) %>% 
  #by iso_a2, calculate sum immigrants and population for the relevant age groups, then drop the grouping structure
  group_by(geo, country_code) %>% 
  summarise(immigrants = sum(immigrants, na.rm = TRUE),
            population = sum(population, na.rm = TRUE), .groups = 'drop') %>% 
  #now we can calculate the proportion of immigrants per country
  mutate(imm_prop = immigrants/population*100,
         imm_prop_int = round(imm_prop, 0),
         imm_prop_cat = cut(imm_prop, breaks = c(0, 5.0, 10.0, 15.0, 20.0, 25.0, 100.0))) 

#merge geometry data w/ merge(); full_join does not preserve data structure
merged_cervical <- merge(countries, merged_cervical, 
                       by.x = "iso_a2_eh", by.y= "country_code",
                       all = TRUE) 
class(merged_cervical)


#colorectal
merged_crc <- merged_dat %>% 
  filter(sex == "Total",
         age %in% crc_ages) %>% 
  #by iso_a2, calculate sum immigrants and population for the relevant age groups, then drop the grouping structure
  group_by(geo, country_code) %>% 
  #replace missing with -999 to avoid NA values in the sum, then replace back with NA after the sum
  mutate(immigrants = ifelse(is.na(immigrants), -999, immigrants),
         population = ifelse(is.na(population), -999, population)) %>%
  summarise(immigrants = sum(immigrants, na.rm = TRUE),
            population = sum(population, na.rm = TRUE), .groups = 'drop') %>% 
  #now we can calculate the proportion of immigrants per country
  mutate(imm_prop = immigrants/population*100,
         imm_prop_int = round(imm_prop, 0),
         imm_prop_cat = cut(imm_prop, breaks = c(0, 5.0, 10.0, 15.0, 20.0, 25.0, 100.0)))

#merge geometry data w/ merge(); full_join does not preserve data structure
merged_crc <- merge(countries, merged_crc, 
                         by.x = "iso_a2_eh", by.y= "country_code",
                         all = TRUE) 
class(merged_crc)


# Plot results------------------------------------------------------------------

#breast: % immigrants per country
ggplot(data = merged_breast) +
  geom_sf(aes(fill = imm_prop_cat), color = "grey30", linewidth = 0.4) +
  #don't display tiny areas, but include iceland
  coord_sf(xlim = c(-23, 37), ylim = c(36, 70)) +
  scale_fill_manual(values = c(hcl.colors(n = 5, palette = "RdPu", rev = TRUE)),
                    na.value = "grey90",
                    name = "",
                    labels = c("\u22645%", ">5 to \u226410%", "NA*"))+
  labs(title = "% Immigrants among females aged 45-74") +
  theme_void() +
  theme(text=element_text(family="sans"))
     #   panel.background = element_rect(fill = "lightblue", color = NA))


#cervical: % immigrants per country
ggplot(data = merged_cervical) +
  geom_sf(aes(fill = imm_prop_cat), color = "grey30", linewidth = 0.4) +
  #don't display tiny areas, but include iceland
  coord_sf(xlim = c(-23, 37), ylim = c(36, 70)) +
  scale_fill_manual(values = c(hcl.colors(n = 5, palette = "RdPu", rev = TRUE)),
                    na.value = "grey90",
                    name = "",
                    labels = c("\u22645%", ">5 to \u226410%",
                               ">10 to \u226415%",">15 to \u226420%",
                               ">20 to \u226425%",
                               "NA*"))+
  labs(title = "% Immigrants among females aged 25-64") +
  theme_void() +
  theme(text=element_text(family="sans"))



#CRC: % immigrants per country 
ggplot(data = merged_crc) +
  geom_sf(aes(fill = imm_prop_cat), color = "grey30", linewidth = 0.4) +
  #don't display tiny areas, but include iceland
  coord_sf(xlim = c(-23, 37), ylim = c(36, 70)) +
  scale_fill_manual(values = c(hcl.colors(n = 5, palette = "RdPu", rev = TRUE)),
                    na.value = "grey90",
                    name = "",
                    labels = c("\u22645%", ">5 to \u226410%", "NA*"))+
  labs(title = "% Immigrants among males and females aged 50-69") +
  theme_void() +
  theme(text=element_text(family="sans"))




# Citation information
citation("eurostat")
citation("rnaturalearth")
citation("rnaturalearthdata")


sessioninfo::session_info()

# Install necessary packages ---------------------------------------------------

list.of.packages <- c("eurostat", 
                      "ggplot2",
                      "giscoR",
                      "knitr", 
                      "rworldmap",
                      "session.info",
                      "sf",
                      "tidyverse")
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

# Define EUCanScreen colour palette --------------------------------------------

EUCS_colours = c("#472b65", "#a17bb6", "#aa80d6", "#c4b7cc", "#d5ceca", "#e5e2ea")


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

#get country codes (two letter) from eurostat
country_codes <- rbind(eu_countries, ea_countries, 
                       efta_countries, eu_candidate_countries)
country_codes <- unique(country_codes)

#and NUTS0 data with geographic information on country boundaries
NUTS0_data <- get_eurostat_geospatial(year = "2021", 
                                resolution = 10,
                                nuts_level = "0",
                                output_class = "sf",
                                update_cache = TRUE, 
                                cache_dir = NULL, 
                                spatialtype = "RG"
                                )

#read in country data for mapping based on world map
countries <- ne_countries(continent = c("Europe", "Asia", "Africa"),, 
                          returnclass = "sf")
countries <- countries %>% 
  #drop population data (unknown source) 
  select(-c(pop_est, pop_year, pop_rank, economy, income_grp))
  
# Data filtering/cleaning ------------------------------------------------------

screening_ages <- c("From 20 to 24 years", "From 25 to 29 years",
                   "From 30 to 34 years", "From 35 to 39 years",
                   "From 40 to 44 years", "From 45 to 49 years",
                   "From 50 to 54 years", "From 55 to 59 years",
                   "From 60 to 64 years", "From 65 to 69 years")


migr_imm3ctb_screening2023 <- migr_imm3ctb %>% 
  #First: let's restrict the data set to only those who are around screening-age
  #based on age reached during the year
  filter(agedef == "Age reached during the year",
         age %in% screening_ages,
         TIME_PERIOD == 2023,
         values > 0) %>% 
  #now let's aggregate the immigration counts up to "host" country
  #removing NA values from the calculation, then drops the grouping structure 
  #to return an ungrouped tibble/dataframe.
  group_by(geo) %>%
  summarise(values = sum(values, na.rm = TRUE), .groups = 'drop') %>%
  filter(geo != "EU27_2020") %>% 
  #now we will rename values to immigrants
  rename(immigrants = values)




population_data_screening2024 <- population_data %>%
  #First: let's restrict the data set to only those who are around screening-age
  #based on age in 2023
  filter(age %in% screening_ages,
         TIME_PERIOD == 2024,
         values > 0) %>% 
  #now let's aggregate the immigration counts up to "host" country
  #and drop the european area summary groups
  group_by(geo) %>%
  summarise(values = sum(values, na.rm = TRUE), .groups = 'drop') %>%
  filter(geo != "European Union - 27 countries (from 2020)",
         geo != "Euro area - 19 countries  (2015-2022)",
         geo != "Euro area – 20 countries (2023-2025)") %>% 
  #now we will rename values to population
  rename(population = values) 


# Descriptve statistics --------------------------------------------------------

#merging population_data_screening2023 with migr_imm3ctb_screening2023
#will let us calculate the proportion of immigrants in each country
#that were roughly of screening age in 2023
merged_dat <- migr_imm3ctb_screening2023 %>% 
  left_join(population_data_screening2024, by = c("geo")) %>% 
  #now we can calculate the proportion of immigrants per country
  mutate(imm_prop = immigrants/population*100,
         imm_prop_int = round(imm_prop, 0) ) %>% 
  #make the geo variable a character
  mutate(geo = as.character(geo))



#we want to colour in each country according to imm_prop. But first we will 
#need geospacial data.
# https://beselufri.github.io/RforISG/dataviz_map.html
# https://ropengov.github.io/eurostat/articles/maps.html
# https://ec.europa.eu/eurostat/statistics-explained/index.php?oldid=436114 

merged_dat2 <- merged_dat %>% 
  left_join(country_codes, join_by("geo" == "name") ) 


merged_dat3 <- merge(countries, merged_dat2, 
                     by.x = "iso_a2", by.y= "code",
                     all = TRUE) 
class(merged_dat3)

#merged_dat3<- merged_dat3 %>%
#  #replace NA values as 0 for purposes of graphing
#  mutate(imm_prop_int = ifelse(is.na(imm_prop_int), 
#                               0, 
#                               imm_prop_int))

#check that id, NUTS_ID, CNTR_CODE and geo.y have the same value
#table(merged_dat3$id == merged_dat3$NUTS_ID)
#table(merged_dat3$NUTS_ID == merged_dat3$CNTR_CODE)
#table(merged_dat3$CNTR_CODE == merged_dat3$geo.x)
  
#and then drop the duplicated data
#merged_dat3 <- merged_dat3 %>% 
#  select(!c(geo.x, CNTR_CODE, id))


#now we can plot merged_dat2
#we want to colour in each country according to imm_prop
ggplot(data = merged_dat3) +
  geom_sf(aes(fill = imm_prop_int), color = "white", size = 0.5) +
  #don't display tiny areas, but include iceland
  coord_sf(xlim = c(-23, 30), ylim = c(37, 70)) +
  #  scale_fill_viridis_c(option = "plasma", name = "% immigrants") +
  scale_fill_gradient(high = EUCS_colours[1],
                         low = EUCS_colours[6],
                         na.value = "grey",
                      name = "") +
  labs(title = "Proportion of immigrants among adults aged 20-69") +
  theme_void() 


# Citation information
citation("eurostat")
citation("rnaturalearth")
citation("rnaturalearthdata")


sessioninfo::session_info()
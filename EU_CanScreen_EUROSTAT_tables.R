
# Install necessary packages 
list.of.packages <- c("eurostat", 
                      "ggplot2"
                      "knitr", 
                      "rworldmap",
                      "session.info",
                      "tidyverse")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)>0) install.packages(new.packages)
rm(list=ls())
cat("All packages installed. ")

# Load packages
library(eurostat)
library(knitr)
library(ggplot2)
library(rworldmap)
library(sessioninfo)
library(tidyverse)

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


#We are interested in performing some descriptive statistics to get familiar 
#with this data set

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


#at this point we notice that we are going to need population counts as well
population_data <- get_eurostat("tps00001", 
                                time_format = "num", 
                                stringsAsFactors = TRUE,
                                type = "label")

population_data_screening2023 <- population_data %>%
  #First: let's restrict the data set to only 2023
  filter(TIME_PERIOD == 2023,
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

#merging population_data_screening2023 with migr_imm3ctb_screening2023
#will let us calculate the proportion of immigrants in each country
#that were roughly of screening age in 2023
merged_dat <- migr_imm3ctb_screening2023 %>% 
  left_join(population_data_screening2023, by = "geo") %>% 
  #now we can calculate the proportion of immigrants per country
  mutate(imm_prop = immigrants/population)

#we want to colour in each country according to imm_prop. But first we will 
#need geospacial data. we will follow the tutorial here tomorrow:
https://beselufri.github.io/RforISG/dataviz_map.html

# Citation information
citation("eurostat")


sessioninfo::session_info()
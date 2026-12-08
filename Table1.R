# Table 1 description ----------------------------------------------------------
#
# Number of resident women in select European countries eligible for breast
# cancer screening according to the EU-recommended and suggested age range,
# stratified by:
#   -Screening program 
#   - Age group and sex
#     - Breast (females): 45-74, 50-69, 70-74
#     - Cervical (females): 25-39, 40-54, 55-69
#     - Colorectal (males only): 50-69, 70-74
#   - Immigrant/non-immigrant  
#   - Year
#     - 2015
#     - 2020
#     - 2025


# Read in immigration data from EUROSTAT ---------------------------------------

# Search for dataset
search_results <- search_eurostat("Immigration by age group, sex and country of birth",
                                  type = "dataset")

# We should only have one hit
kable(head(search_results))

# Get id from the search results table
id <- search_results$code[1]

# Check id
print(id)


# Retrieve the corresponding table
# NB: our table will contain annual data, so we use a numeric time variable
# (if we use the default date format, yearly data would be coerced to be on the 
# first day of the year (e.g. 2000-01-01))
# we also use the labels option to get human-readable labels with our data
migr_imm3ctb <- get_eurostat(id, 
                             time_format = "num", 
                             stringsAsFactors = TRUE,
                             type = "label")


#The structure of the data set can be investigated by using str()
str(migr_imm3ctb)

#We can also look at the data variables with human readable names
print(label_eurostat_vars(id = id, names(migr_imm3ctb)))


#let's look at some of the data
kable(head(migr_imm3ctb))


#Note that there is almost no detailed data about Ukraine in this
#dataset
View(migr_imm3ctb[migr_imm3ctb$geo == "Ukraine",])



# Data minimization - immigration statistics -----------------------------------

# limit data to 
#   - Only years of interest (2015, 2020, 2024-2026 (to see what is available))
#   - Only Female or Male statistics (no totals)
#   - Only age groups of interest
#     - No males for ages < 50
#   - Only countries of interest (geo)
#   - All countries of birth (c_birth = total)
#   - Drop variables with no variable (freq, c_birth, unit)

stopifnot(migr_imm3ctb$freq == "Annual") #ensure we are looking at annual statistics

table1imm <- migr_imm3ctb |> 
  filter(TIME_PERIOD == 2015 |
         TIME_PERIOD == 2020 |
         TIME_PERIOD %in% c(2024, 2026) ) |> 
  filter(sex %in% c("Females", "Males")) |> 
    mutate(sex = fct_drop(sex)) |> 
  filter(age %in% screening_age_list ) |> 
    mutate(age = fct_drop(age)) |> 
  filter(!(sex == "Males" & age %in% c("From 20 to 24 years",
                                       "From 25 to 29 years",
                                       "From 30 to 34 years",
                                       "From 35 to 39 years",
                                       "From 40 to 44 years",
                                       "From 45 to 49 years"))) |>
  filter(geo %in% EUCS_country_list) |> 
    mutate(geo = fct_drop(geo),
           geo = as.character(geo)) |> 
  filter(c_birth == "Total") |> 
    mutate(c_birth = fct_drop(c_birth)) |> 
  select(-c(freq, c_birth, unit)) |> 
  rename(NumImmigrants = values)


#check age and sex distributions
table(table1imm$age, table1imm$sex)

#check age definitions for each country
table(table1imm$geo, table1imm$agedef)


# prioritize age at the end of the year over age in completed years for all 
# countries unless it is not available (then keep completed age)
table1imm <- table1imm |> 
  mutate(agedef_priority = case_when(
              agedef == "Age reached during the year" ~ 1,
              agedef == "Age in completed years" ~ 2,
              .default = NA)) |> 
  arrange(geo, TIME_PERIOD, sex, age, agedef_priority) |> 
  group_by(geo, TIME_PERIOD, sex, age) |>
  slice(1) |> 
  ungroup() |> 
  select(-agedef_priority)

table(table1imm$geo, table1imm$agedef)


# Write table describing age definitions used for each country -----------------

age_def_table <- table1imm |>
  select(geo, agedef, TIME_PERIOD) |>
  unique() |>
  arrange(geo, TIME_PERIOD) |>
  pivot_wider(names_from = TIME_PERIOD, values_from = agedef) |>
  rename(AgeDef_2015 = `2015`,
         AgeDef_2020 = `2020`,
         AgeDef_2024 = `2024`)



# Read in population data from EUROSTAT ----------------------------------------


#TODO: obtain metadata about  population data file: demo_pjangroup
population_data <- get_eurostat("demo_pjangroup", 
                                time_format = "num", 
                                stringsAsFactors = TRUE,
                                type = "label")

stopifnot(population_data$freq == "Annual") #ensure we are looking at annual statistics


# Data minimization - population statistics ------------------------------------


#apply same filter to population data as was used for immigration data

table1pop <- population_data |> 
  filter(TIME_PERIOD == 2015 |
         TIME_PERIOD == 2020 |
         TIME_PERIOD %in% c(2024, 2026) ) |> 
  filter(sex %in% c("Females", "Males")) |> 
  mutate(sex = fct_drop(sex)) |> 
  filter(age %in% screening_age_list ) |> 
  mutate(age = fct_drop(age)) |> 
  filter(!(sex == "Males" & age %in% c("From 20 to 24 years",
                                       "From 25 to 29 years",
                                       "From 30 to 34 years",
                                       "From 35 to 39 years",
                                       "From 40 to 44 years",
                                       "From 45 to 49 years"))) |>
  filter(geo %in% EUCS_country_list) |> 
  mutate(geo = fct_drop(geo),
         geo = as.character(geo)) |> 
  select(-c(freq, unit)) |> 
  rename(Population = values)



# Create general dataset for Table 1: merge immigration and pop data -----------

table1dat <- table1imm |> 
  full_join(table1pop, by = c("geo", "TIME_PERIOD", "sex", "age")) |> 
  select(-agedef) #don't need age definition info now that it is documented



# Create breast dataset for Table 1 --------------------------------------------

#select population of interest
table1dat_breast <- table1dat |> 
  filter(sex %in% "Females") |> #change to males for CRC
    mutate(sex = fct_drop(sex)) |> 
  select(-sex) |> 
  filter(age %in% screening_age_list_breast ) |> #change to all or crc
  mutate(age = fct_drop(age),
         agecat = case_when(
           age == "From 45 to 49 years" ~ "40-49",
           age %in% c("From 50 to 54 years", 
                      "From 55 to 59 years",
                      "From 60 to 64 years", 
                      "From 65 to 69 years") ~ "50-69",
           age == "From 70 to 74 years" ~ "70-74",
           .default = NA)
         ) |> 
  arrange(geo, TIME_PERIOD, agecat) 

table(table1dat_breast$age, table1dat_breast$agecat) 


#aggregate NumImmigrants and Population by agecat
table1dat_breast <- table1dat_breast |>
  select(-age) |> 
  group_by(geo, TIME_PERIOD, agecat) |>
  mutate(Number_of_immigrants = sum(NumImmigrants, na.rm = FALSE),
         Population = sum(Population, na.rm = FALSE),
         Percent_immigrants = round((Number_of_immigrants/Population * 100), digits = 1)) |> 
  ungroup() |> 
  select(-NumImmigrants) |>
  unique() |> 
  pivot_longer(cols = c(Number_of_immigrants, Population, Percent_immigrants))


# Table 1 for breast cancer ----------------------------------------------------


table1breast <- PivotTable$new()
  table1breast$addData(table1dat_breast)
  table1breast$addColumnDataGroups("agecat", addTotal = FALSE)
  table1breast$addColumnDataGroups("name", addTotal = FALSE) 
  table1breast$addColumnDataGroups("TIME_PERIOD", addTotal = FALSE) 
  table1breast$addRowDataGroups("geo")
  table1breast$defineCalculation(calculationName ="Totals", 
                                 summariseExpression ="sum(value, na.rm = FALSE)")
  table1breast$renderPivot()
  
  #output result to dataframe
  #table1breast_result <- table1breast$asDataFrame()


  table1_workbook <- createWorkbook()
    addWorksheet(table1_workbook, "Table1-Breast")
    table1breast$writeToExcelWorksheet(wb = table1_workbook, 
                             wsName = "Table1-Breast", 
                             topRowNumber = 1, 
                             leftMostColumnNumber = 1,
                             applyStyles = FALSE)
    saveWorkbook(table1_workbook, "Table1.xlsx", overwrite = TRUE)
  
  # # Save pivot table as LaTeX file
  # latex_code <- pt$asDataFrame() %>% 
  #   xtable::xtable() %>% 
  #   print(include.rownames = FALSE, print.results = FALSE)
  # 
  # writeLines(latex_code, "pivot_table.tex")

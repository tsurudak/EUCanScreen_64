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
search_results <- search_eurostat("Population on 1 January by age group, sex and country of birth",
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
migr_pop3ctb <- get_eurostat(id, 
                             time_format = "num", 
                             stringsAsFactors = TRUE,
                             type = "label")


#The structure of the data set can be investigated by using str()
str(migr_pop3ctb)

#We can also look at the data variables with human readable names
print(label_eurostat_vars(id = id, names(migr_pop3ctb)))


#let's look at some of the data
kable(head(migr_pop3ctb))



# Data minimization - populaton statistics -------------------------------------

# limit data to 
#   - Only years of interest (2015, 2020, 2024-2026 (to see what is available))
#   - Only Female or Male statistics (no totals)
#   - Only age groups of interest
#     - No males for ages < 50
#   - Only countries of interest (geo)
#   - All countries of birth (c_birth = Reporting country, Foreign country)
#   - Drop variables with no variability (freq, unit)

stopifnot(migr_pop3ctb$freq == "Annual") #ensure we are looking at annual statistics

table1dat <- migr_pop3ctb |> 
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
  filter(c_birth %in% c("Foreign country", "Total")) |> 
    mutate(c_birth = fct_drop(c_birth)) |> 
  select(-c(freq, unit)) |> 
  rename(Population = values)


#check age and sex distributions
table(table1dat$age, table1dat$sex)



# Create breast dataset for Table 1 --------------------------------------------

#select population of interest
table1dat_breast <- table1dat |> #change table1dat_breast to _cervix or _crc for the other cancer types
  filter(sex %in% "Females") |> #change for other cancer types
    mutate(sex = fct_drop(sex)) |> 
  select(-sex) |> 
  filter(age %in% screening_age_list_breast ) |> #change to screening_age_list for cervical or screening_age_list_crc for crc
  mutate(age = fct_drop(age),
         agecat = case_when(
           age == "From 45 to 49 years" ~ "40-49", #these need to be manually defined for each cancer type
           age %in% c("From 50 to 54 years", 
                      "From 55 to 59 years",
                      "From 60 to 64 years", 
                      "From 65 to 69 years") ~ "50-69",
           age == "From 70 to 74 years" ~ "70-74",
           .default = NA)
         ) |> 
  arrange(geo, TIME_PERIOD, agecat) 

table(table1dat_breast$age, table1dat_breast$agecat) 

#can now drop age from dataset
table1dat_breast <- table1dat_breast |>
  select(-age)


#calcualte % immigrants and aggregate statistics by age categories
#should be ok to leave as-is for all cancer types if you just change the
#dataframe name on the first line
table1dat_breast <- table1dat_breast |>
  group_by(geo, TIME_PERIOD, agecat, c_birth) |>
  mutate(Population = sum(Population, na.rm = FALSE)) |> 
  ungroup() |> 
  unique() |> 
  pivot_wider(names_from = c_birth, 
              values_from = Population) |>  
  rename_all(list(~make.names(.))) |> 
  rename(Total_population = Total, 
         Foreign_country = Foreign.country) |> 
  mutate(Percent_foreignborn = round((Foreign_country/Total_population * 100), digits = 0)) |> 
  pivot_longer(cols = c(Total_population, Foreign_country, Percent_foreignborn)) 
#NB: TODO after vacation: add in totals here. 
#Need to discuss how these will be calculated in the presence of missing data

# Table 1 for breast cancer ----------------------------------------------------

#make sure to make a new object for new cancer types
table1breast <- PivotTable$new()
  table1breast$addData(table1dat_breast)
  table1breast$addColumnDataGroups("agecat", addTotal = FALSE)
  table1breast$addColumnDataGroups("name", addTotal = FALSE) 
  table1breast$addColumnDataGroups("TIME_PERIOD", addTotal = FALSE) 
  table1breast$addRowDataGroups("geo", addTotal = FALSE )
  table1breast$defineCalculation(calculationName ="Totals", 
                                 summariseExpression ="sum(value, na.rm = TRUE)")
  table1breast$renderPivot()
  
  #output result to dataframe
  #table1breast_result <- table1breast$asDataFrame()


  table1_workbook <- createWorkbook() #this line doesn't need to be repeated for each cancer type
  
  #add new worksheet (ws) name for other cancer types on line 162, 164
    addWorksheet(table1_workbook, "Table1-Breast")
    table1breast$writeToExcelWorksheet(wb = table1_workbook, 
                             wsName = "Table1-Breast", 
                             topRowNumber = 1, 
                             leftMostColumnNumber = 1,
                             applyStyles = FALSE)
    saveWorkbook(table1_workbook, "Table1.xlsx", overwrite = TRUE)
  
  # # Save pivot table as LaTeX file (need to do after vacation)
  # latex_code <- pt$asDataFrame() %>% 
  #   xtable::xtable() %>% 
  #   print(include.rownames = FALSE, print.results = FALSE)
  # 
  # writeLines(latex_code, "pivot_table.tex")

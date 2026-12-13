# MA 610 Final Project


library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)


cpi_file <- "C:/Users/sssga2/Desktop/MA 610 Project Original Data and All/CPI 2012 to 2025.xlsx"

wdi_file <- "C:/Users/sssga2/Desktop/MA 610 Project Original Data and All/P_Data_Extract_From_World_Development_Indicators.xlsx"

wgi_file <- "C:/Users/sssga2/Desktop/MA 610 Project Original Data and All/wgidataset_with_sourcedata-2026.xlsx"



excel_sheets(cpi_file)
excel_sheets(wdi_file)
excel_sheets(wgi_file)


# CPI file
cpi_data <- read_excel(cpi_file, skip = 3)
names(cpi_data)

# WDI file
wdi_data <- read_excel(wdi_file, sheet = "Data")
names(wdi_data)

# WGI files
cc_data <- read_excel(wgi_file, sheet = "cc")
names(cc_data)

rl_data <- read_excel(wgi_file, sheet = "rl")
names(rl_data)

ge_data <- read_excel(wgi_file, sheet = "ge")
names(ge_data)

pv_data <- read_excel(wgi_file, sheet = "pv")
names(pv_data)

# CPI 2024 data
cpi_data |>
  select(`Country / Territory`, ISO3, Region, `CPI score 2024`) |>
  head(10)

# Check WDI indicators
wdi_data |>
  distinct(`Series Code`, `Series Name`) |>
  arrange(`Series Code`)

# Checking WGI years and income classifications
cc_data |>
  count(Year, `Income classification`)

#  Check that how many 2024 observations are in each WGI sheet
cc_data |> filter(Year == 2024) |> nrow()
rl_data |> filter(Year == 2024) |> nrow()
ge_data |> filter(Year == 2024) |> nrow()
pv_data |> filter(Year == 2024) |> nrow()

# Get  CPI data for 2024

cpi_2024 <- cpi_data |>
  select(
    country = `Country / Territory`,
    country_code = ISO3,
    region = Region,
    cpi_score = `CPI score 2024`
  )

# Get WGI data for 2024

cc_2024 <- cc_data |>
  filter(Year == 2024) |>
  select(
    country_code = `Economy (code)`,
    income_group = `Income classification`,
    control_corruption = `Governance estimate (approx. -2.5 to +2.5)`
  )

rl_2024 <- rl_data |>
  filter(Year == 2024) |>
  select(
    country_code = `Economy (code)`,
    rule_of_law = `Governance estimate (approx. -2.5 to +2.5)`
  )

ge_2024 <- ge_data |>
  filter(Year == 2024) |>
  select(
    country_code = `Economy (code)`,
    government_effectiveness = `Governance estimate (approx. -2.5 to +2.5)`
  )

pv_2024 <- pv_data |>
  filter(Year == 2024) |>
  select(
    country_code = `Economy (code)`,
    political_stability = `Governance estimate (approx. -2.5 to +2.5)`
  )

# Confirm what we got  CPI and WGI datasets
str(cpi_2024)
str(cc_2024)
str(rl_2024)
str(ge_2024)
str(pv_2024)

# Clean WDI data

wdi_2024 <- wdi_data |>
  filter(`Series Code` %in% c(
    "NY.GDP.PCAP.CD",
    "BX.KLT.DINV.WD.GD.ZS",
    "FP.CPI.TOTL.ZG",
    "SL.UEM.TOTL.ZS",
    "NY.GNP.PCAP.KD.ZG"
  )) |>
  select(
    country_code = `Country Code`,
    indicator = `Series Code`,
    value = `2024 [YR2024]`
  ) |>
  mutate(
    value = as.character(value),
    value = case_when(
      value == ".." | value == "" ~ NA_character_,
      TRUE ~ value
    ),
    value = as.numeric(value)
  )

# Look for duplicate country-indicator combinations
wdi_2024 |>
  count(country_code, indicator) |>
  filter(n > 1)

# Convert indicators into separate columns

wdi_2024 <- wdi_2024 |>
  pivot_wider(
    names_from = indicator,
    values_from = value
  ) |>
  rename(
    gdp_per_capita = `NY.GDP.PCAP.CD`,
    foreign_direct_investment = `BX.KLT.DINV.WD.GD.ZS`,
    inflation_rate = `FP.CPI.TOTL.ZG`,
    unemployment_rate = `SL.UEM.TOTL.ZS`,
    gni_per_capita_growth = `NY.GNP.PCAP.KD.ZG`
  )

# Confirm the cleaned data
str(wdi_2024)
head(wdi_2024)

# No: of  missing values in each variable
wdi_2024 |> summarize(across(everything(), ~ sum(is.na(.x))))

# Step 9: Count available observations for each WDI indicator

wdi_2024 |>
  summarize(
    total_countries = n(),
    gdp_available = sum(!is.na(gdp_per_capita)),
    inflation_available = sum(!is.na(inflation_rate)),
    fdi_available = sum(!is.na(foreign_direct_investment)),
    unemployment_available = sum(!is.na(unemployment_rate)),
    gni_growth_available = sum(!is.na(gni_per_capita_growth))
  )

# If any  unique country codes

nrow(wdi_2024)
wdi_2024 |> distinct(country_code) |> nrow()

# Check if  any country codes are duplicated

wdi_2024 |>
  count(country_code) |>
  filter(n > 1)

# if any duplicates in CPI and WGI datasets

cpi_2024 |> count(country_code) |> filter(n > 1)

cc_2024 |> count(country_code) |> filter(n > 1)

rl_2024 |> count(country_code) |> filter(n > 1)

ge_2024 |> count(country_code) |> filter(n > 1)

pv_2024 |> count(country_code) |> filter(n > 1)

# Step 12: Check income classifications

cc_2024 |>
  count(income_group)

# Merge all 2024 datasets

merged_2024 <- cc_2024 |>
  left_join(cpi_2024, by = "country_code") |>
  left_join(rl_2024, by = "country_code") |>
  left_join(ge_2024, by = "country_code") |>
  left_join(pv_2024, by = "country_code") |>
  left_join(wdi_2024, by = "country_code")

# dimensions
str(merged_2024)

# variable names
names(merged_2024)

# see the first six observations
head(merged_2024)

# look duplicate country codes
merged_2024 |> count(country_code) |> filter(n > 1)

# missing values
merged_2024 |> summarize(across(everything(), ~ sum(is.na(.x))))

# Filter low- and middle-income countries

developing_2024 <- merged_2024 |>
  filter(income_group %in% c(
    "Low income",
    "Lower middle income",
    "Upper middle income"
  ))

# dimensions
str(developing_2024)

# income groups
developing_2024 |>
  count(income_group)

# missing values after filtering
developing_2024 |> summarize(across(everything(), ~ sum(is.na(.x))))

# duplicate country codes
developing_2024 |> count(country_code) |> filter(n > 1)

#  dimensions
str(developing_2024)

# income groups
developing_2024 |>
  count(income_group)

# Check missing values
developing_2024 |> summarize(across(everything(), ~ sum(is.na(.x))))

# Check duplicate country codes
developing_2024 |> count(country_code) |> filter(n > 1)

# Step 15: Check existing regional categories

developing_2024 |>
  count(region)

# if any country with missing regions

developing_2024 |>
  filter(is.na(region)) |>
  select(country_code, country, income_group)

# Assigning missing regions based on geographical location

developing_2024 <- developing_2024 |>
  mutate(
    region = case_when(
      is.na(region) & country_code %in%
        c("FSM", "KIR", "MHL", "TON", "TUV", "WSM") ~ "AP",
      
      is.na(region) & country_code == "PSE" ~ "MENA",
      
      is.na(region) & country_code == "XKX" ~ "ECA",
      
      TRUE ~ region
    )
  )

developing_2024 |>
  count(region)

# Assigning missing country names

developing_2024 <- developing_2024 |>
  mutate(
    country = case_when(
      is.na(country) & country_code == "FSM" ~ "Micronesia",
      is.na(country) & country_code == "KIR" ~ "Kiribati",
      is.na(country) & country_code == "MHL" ~ "Marshall Islands",
      is.na(country) & country_code == "PSE" ~ "Palestine",
      is.na(country) & country_code == "TON" ~ "Tonga",
      is.na(country) & country_code == "TUV" ~ "Tuvalu",
      is.na(country) & country_code == "WSM" ~ "Samoa",
      is.na(country) & country_code == "XKX" ~ "Kosovo",
      TRUE ~ country
    )
  )

# if any  missing country names and regions

sum(is.na(developing_2024$country))
sum(is.na(developing_2024$region))

# dataset dimensions

str(developing_2024)

# Confirm the  variable types

str(developing_2024)

# Convert categorical variables into factors

developing_2024 <- developing_2024 |>
  mutate(
    income_group = factor(
      income_group,
      levels = c(
        "Low income",
        "Lower middle income",
        "Upper middle income"
      )
    ),
    region = factor(
      region,
      levels = c("AME", "AP", "ECA", "MENA", "SSA")
    )
  )

# Verify variable types

str(developing_2024)

#  categorical levels

levels(developing_2024$income_group)
levels(developing_2024$region)

# No:of categorical levels

length(levels(developing_2024$income_group))
length(levels(developing_2024$region))

# see quantitative variables

developing_2024 |>
  select(where(is.numeric)) |>
  summary()

# Check invalid CPI scores

developing_2024 |>
  filter(cpi_score < 0 | cpi_score > 100) |>
  select(country, cpi_score)

# Check invalid GDP per capita values

developing_2024 |>
  filter(gdp_per_capita <= 0) |>
  select(country, gdp_per_capita)

# Check invalid unemployment rates

developing_2024 |>
  filter(unemployment_rate < 0 | unemployment_rate > 100) |>
  select(country, unemployment_rate)

# Examine unusual values with boxplots 

boxplot(developing_2024$control_corruption, main = "Control Corruption")
boxplot(developing_2024$cpi_score, main = "Cpi Score")
boxplot(developing_2024$rule_of_law, main = "Rule Of Law")
boxplot(developing_2024$government_effectiveness, main = "Government Effectiveness")
boxplot(developing_2024$political_stability, main = "Political Stability")
boxplot(developing_2024$gni_per_capita_growth, main = "Gni Per Capita Growth")
boxplot(developing_2024$gdp_per_capita, main = "Gdp Per Capita")
boxplot(developing_2024$inflation_rate, main = "Inflation Rate")
boxplot(developing_2024$foreign_direct_investment, main = "Foreign Direct Investment")
boxplot(developing_2024$unemployment_rate, main = "Unemployment Rate")

# Missing values and unusual observations
# Keep missing numeric values as NAs
# The 1.5 * IQR rule was not confirmed in the supplied notes.
# Review the boxplots and check unusual values against original sources.
developing_2024 |> filter(is.na(cpi_score) | is.na(gdp_per_capita)) |>
  select(country, country_code, cpi_score, gdp_per_capita)

# Create new variable - log GDP per capita

developing_2024 <- developing_2024 |>
  mutate(
    log_gdp_per_capita = log(gdp_per_capita)
  )

# Check original and new variable

summary(developing_2024$gdp_per_capita)

summary(developing_2024$log_gdp_per_capita)

# Check missing values in the new variable

sum(is.na(developing_2024$log_gdp_per_capita))

# Check dataset dimensions

str(developing_2024)

# Original GDP per capita distribution

hist(
  developing_2024$gdp_per_capita,
  main = "Distribution of GDP per Capita",
  xlab = "GDP per Capita (US$)"
)

# Log-transformed GDP per capita distribution

hist(
  developing_2024$log_gdp_per_capita,
  main = "Distribution of Log GDP per Capita",
  xlab = "Log GDP per Capita"
)

# Final data quality checks

str(developing_2024)

str(developing_2024)

names(developing_2024)

# Missing values and percentages

missing_summary <- developing_2024 |>
  summarize(across(everything(), ~ sum(is.na(.x)))) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_count"
  ) |>
  mutate(
    available_count = nrow(developing_2024) - missing_count,
    missing_percentage = round(
      missing_count / nrow(developing_2024) * 100, 2
    )
  )

print(missing_summary, n = Inf)

# Countries with missing CPI scores

developing_2024 |>
  filter(is.na(cpi_score)) |>
  select(country, country_code, income_group)

# Countries with missing GDP per capita

developing_2024 |>
  filter(is.na(gdp_per_capita)) |>
  select(country, country_code, income_group)

# Check duplicate observations

developing_2024 |> group_by(across(everything())) |> summarize(n = n()) |> ungroup() |> filter(n > 1)

# Check duplicate country codes

developing_2024 |> count(country_code) |> filter(n > 1)

# Verify income groups

developing_2024 |> count(income_group)

# Verify regional groups

developing_2024 |> count(region)

save(developing_2024,file = "C:/Users/sssga2/Desktop/MA 610 Project Original Data and All/Final_Developing_Countries_2024.csv")




## Research Question 2:

# Load packages
library(dplyr)
library(ggplot2)


rq2_data <- developing_2024 |>
  filter(
    !is.na(rule_of_law),
    !is.na(government_effectiveness),
    !is.na(gdp_per_capita),
    !is.na(log_gdp_per_capita)
  )

# Display total available developing countries
rq2_data |>
  summarize(total_countries = n())

# Display counts and percentages by income group
rq2_counts <- rq2_data |>
  group_by(income_group) |>
  summarize(n = n(), .groups = "drop") |>
  mutate(percentage = round(n / sum(n) * 100, 2))

print(rq2_counts)


# 2. Summary Statistics Tables (Tables 8 and 9)

# Table 8. Overall Summary Statistics for Research Question 2 Variables
rq2_overall_summary <- tibble(
  variable = c(
    "rule_of_law",
    "government_effectiveness",
    "gdp_per_capita",
    "log_gdp_per_capita"
  ),
  n = c(
    length(rq2_data$rule_of_law),
    length(rq2_data$government_effectiveness),
    length(rq2_data$gdp_per_capita),
    length(rq2_data$log_gdp_per_capita)
  ),
  mean = round(c(
    mean(rq2_data$rule_of_law),
    mean(rq2_data$government_effectiveness),
    mean(rq2_data$gdp_per_capita),
    mean(rq2_data$log_gdp_per_capita)
  ), 3),
  sd = round(c(
    sd(rq2_data$rule_of_law),
    sd(rq2_data$government_effectiveness),
    sd(rq2_data$gdp_per_capita),
    sd(rq2_data$log_gdp_per_capita)
  ), 3),
  min = round(c(
    min(rq2_data$rule_of_law),
    min(rq2_data$government_effectiveness),
    min(rq2_data$gdp_per_capita),
    min(rq2_data$log_gdp_per_capita)
  ), 3),
  Q1 = round(c(
    quantile(rq2_data$rule_of_law, 0.25),
    quantile(rq2_data$government_effectiveness, 0.25),
    quantile(rq2_data$gdp_per_capita, 0.25),
    quantile(rq2_data$log_gdp_per_capita, 0.25)
  ), 3),
  median = round(c(
    median(rq2_data$rule_of_law),
    median(rq2_data$government_effectiveness),
    median(rq2_data$gdp_per_capita),
    median(rq2_data$log_gdp_per_capita)
  ), 3),
  Q3 = round(c(
    quantile(rq2_data$rule_of_law, 0.75),
    quantile(rq2_data$government_effectiveness, 0.75),
    quantile(rq2_data$gdp_per_capita, 0.75),
    quantile(rq2_data$log_gdp_per_capita, 0.75)
  ), 3),
  max = round(c(
    max(rq2_data$rule_of_law),
    max(rq2_data$government_effectiveness),
    max(rq2_data$gdp_per_capita),
    max(rq2_data$log_gdp_per_capita)
  ), 3),
  IQR = round(c(
    IQR(rq2_data$rule_of_law),
    IQR(rq2_data$government_effectiveness),
    IQR(rq2_data$gdp_per_capita),
    IQR(rq2_data$log_gdp_per_capita)
  ), 3)
)

print(rq2_overall_summary)

# Table 9. Governance Indicators and GDP per Capita by Income Group
rq2_group_summary <- rq2_data |>
  group_by(income_group) |>
  summarize(
    countries = n(),
    mean_rol = round(mean(rule_of_law), 3),
    median_rol = round(median(rule_of_law), 3),
    sd_rol = round(sd(rule_of_law), 3),
    mean_ge = round(mean(government_effectiveness), 3),
    median_ge = round(median(government_effectiveness), 3),
    sd_ge = round(sd(government_effectiveness), 3),
    mean_gdp = round(mean(gdp_per_capita), 2),
    median_gdp = round(median(gdp_per_capita), 2),
    mean_log_gdp = round(mean(log_gdp_per_capita), 3),
    median_log_gdp = round(median(log_gdp_per_capita), 3),
    .groups = "drop"
  )

print(rq2_group_summary)


# 3. Distributions and Group Boxplots (Figures 10-13)

# Color-blind friendly palette from Module 2: Data Visualization Principles
color_blind_friendly_cols <- c(
  "#999999", "#E69F00", "#56B4E9", "#009E73",
  "#F0E442", "#0072B2", "#D55E00", "#CC79A7"
)

# Figure 10. Distribution of Rule of Law Scores
p10 <- rq2_data |>
  ggplot(aes(rule_of_law)) +
  geom_histogram(binwidth = 0.25, fill = "blue", col = "black") +
  labs(
    title = "Figure 10. Distribution of Rule of Law Scores",
    x = "Rule of Law Score (-2.5 to +2.5)",
    y = "Frequency"
  )
p10

# Figure 11. Distribution of Government Effectiveness Scores
p11 <- rq2_data |>
  ggplot(aes(government_effectiveness)) +
  geom_histogram(binwidth = 0.25, fill = "blue", col = "black") +
  labs(
    title = "Figure 11. Distribution of Government Effectiveness Scores",
    x = "Government Effectiveness Score (-2.5 to +2.5)",
    y = "Frequency"
  )
p11

# Figure 12. Rule of Law Scores by Income Group
p12 <- rq2_data |>
  ggplot(aes(income_group, rule_of_law, fill = income_group)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.4) +
  scale_fill_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 12. Rule of Law Scores by Income Group",
    x = "Income Group",
    y = "Rule of Law Score (-2.5 to +2.5)",
    fill = "Income Group"
  )
p12

# Figure 13. Government Effectiveness Scores by Income Group
p13 <- rq2_data |>
  ggplot(aes(income_group, government_effectiveness, fill = income_group)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.4) +
  scale_fill_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 13. Government Effectiveness Scores by Income Group",
    x = "Income Group",
    y = "Government Effectiveness Score (-2.5 to +2.5)",
    fill = "Income Group"
  )
p13


# 4. Scatterplots and Faceted Comparisons (Figures 14-19)

# Figure 14. Rule of Law and Log GDP per Capita
p14 <- rq2_data |>
  ggplot(aes(rule_of_law, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 3) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 14. Rule of Law and Log GDP per Capita",
    x = "Rule of Law Score (-2.5 to +2.5)",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p14

# Figure 15. Government Effectiveness and Log GDP per Capita
p15 <- rq2_data |>
  ggplot(aes(government_effectiveness, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 3) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 15. Government Effectiveness and Log GDP per Capita",
    x = "Government Effectiveness Score (-2.5 to +2.5)",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p15

# Figure 16. Rule of Law and Log GDP per Capita by Income Group
p16 <- rq2_data |>
  ggplot(aes(rule_of_law, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 3) +
  facet_grid(. ~ income_group) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 16. Rule of Law and Log GDP per Capita by Income Group",
    x = "Rule of Law Score",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p16

# Figure 17. Government Effectiveness and Log GDP per Capita by Income Group
p17 <- rq2_data |>
  ggplot(aes(government_effectiveness, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 3) +
  facet_grid(. ~ income_group) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 17. Government Effectiveness and Log GDP per Capita by Income Group",
    x = "Government Effectiveness Score",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p17

# Figure 18. Rule of Law and Log GDP per Capita by Income Group and Region
p18 <- rq2_data |>
  ggplot(aes(rule_of_law, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 2) +
  facet_grid(income_group ~ region) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 18. Rule of Law and Log GDP per Capita by Income Group and Region",
    x = "Rule of Law Score",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p18

# Figure 19. Government Effectiveness and Log GDP per Capita by Income Group and Region
p19 <- rq2_data |>
  ggplot(aes(government_effectiveness, log_gdp_per_capita, color = income_group)) +
  geom_point(size = 2) +
  facet_grid(income_group ~ region) +
  scale_color_manual(values = color_blind_friendly_cols) +
  labs(
    title = "Figure 19. Government Effectiveness and Log GDP per Capita by Income Group and Region",
    x = "Government Effectiveness Score",
    y = "Log GDP per Capita",
    color = "Income Group"
  )
p19


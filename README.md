**Sta 370 Dashboard**

**What is this** \
This dashboard is for individuals considering moving to Europe to explore which European Union countries may provide the best earning opportunities. It allows users to view average net earnings, rent spending as a proportion of disposable income, employment rates, and profession of employees by two digit ISCO occupation code and visualize which countries provide the best balance between higher net earnings and lower rent proportions. \
Dashboard link: https://01a253fb-d1f8-4814-79d5-b5291246bcda.share.connect.posit.cloud/ \
**Where did the data come from** \
All data came from Eurostat. Downloaded data for years 2016 through 2025. Dashboard displays data from 2025.  \
Source 1: Share of rent related to occupied dwelling in disposable household income for 1 adult households.\
https://ec.europa.eu/eurostat/databrowser/view/ilc_mded02__custom_24137546/default/table \
Downloaded 11/5/2026

Source 2: Annual Net Income for single person without children making 100% of average. \
https://ec.europa.eu/eurostat/databrowser/view/earn_nt_net/default/table?lang=en  \
Downloaded 11/5/2026

Source 3: Employment rates by educational attainment level \
https://ec.europa.eu/eurostat/databrowser/view/lfsa_ergaedcob__custom_24137529/default/table \
Downloaded 11/5/2026

Source 4: Employed persons by detailed occupation code(ISCO -08 two digit level) \
for ages 20 to 64.This data was modified by dividing the employees for each occupation code by the total employees to create the percent of all employees with given occupation code. \
https://ec.europa.eu/eurostat/databrowser/view/lfsa_egai2d__custom_22220382/default/table \
Downloaded 11/20/2026

Note: The data was modified in R and eurostat is not responsible for modifications to the data \

**How do I run it** \

Open sta370-dashboard.Rproj, then run the scripts 01_import.R, 02_merge.R, and 03_figure.R found in the script folder in order. \
Made with R version 4.5.2, shiny 1.15.0, tidyverse 2.0.0, dplyr 1.2.1, readxl 1.6.0, stringr 1.6.0, sf 1.1.3, rnaturalearth 1.20
ggiraph 0.9.8, patchwork 1.3.2 

**What does each script do**

01_import reads in the data and writes out the clean net earnings, rent percent, employment rate, and employment by profession data

02_merge merges net earnings, rent percent, and employment rate by country name and year and writes out eu_data_clean

03_figure draws map of net earnings and rent percent by country
Also draws bar plot of employment rates, earnnings ranked by rent percent, and rent percent

**What is in each folder**
app 
  app.R
  data/
      
data/ 
  employment_rates_clean.csv
  employment_rates_benchamrk_clean.csv
  employment_type_clean.csv
  eu_annual_net_earnings.xlsx 
  eu_data_clean.csv
  eu_employment_by_profession.xlsx
  eu_employment_rates.xlsx
  eu_rent_percent_disposable_income.xlsx
  net_earnings_euro_clean.csv
  rent_percent_clean.csv
output/
  netEarning_map.png
  Shareofrent_map.png
  rent_bar.png
  employmentrates_bar.png
  earnings_rankedbyrent.png
scripts/
  01_import
  02_merge
  03_figure

**Who made it and when was it last updated**
Emily O'Keeffe 12/11
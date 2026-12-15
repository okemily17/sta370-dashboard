**Sta 370 Dashboard**

**What is this** \
This dashboard is for individuals considering moving to Europe to explore which European Union countries may provide the best earning opportunities. It allows users to view average net earnings, rent spending as a proportion of disposable income, employment rates, and profession of employees by two digit ISCO occupation code and visualize which countries provide the best balance between higher net earnings and lower rent proportions. \
Dashboard link: https://01a253fb-d1f8-4814-79d5-b5291246bcda.share.connect.posit.cloud/ \

**Where did the data come from** \
All data came from Eurostat. Data formatted with each row as one country and each column being the measured value during one year. Downloaded data for years 2016 through 2025. Dashboard displays data from 2025.Some figures in repository use data from all years.  \
**Source 1: Share of rent related to occupied dwelling in disposable household income for 1 adult households.**\
Compiling Agency: Eurostat, source data from EU statistics on income and living conditions (EU-SILC) \
https://ec.europa.eu/eurostat/databrowser/view/ilc_mded02__custom_24137546/default/table \
Downloaded 11/5/2026 saved as eu_rent_percent_disposableincome.xlsx \
Imported sheet 1 row 12 containing EU 27 country population weighted aggregate and rows 13 through 39 containing data for EU countries 

**Source 2: Annual Net Income for single person without children making 100% of average.**\
Compiling agency: European Commision, Data reported based on model developed by OECD \
https://ec.europa.eu/eurostat/databrowser/view/earn_nt_net/default/table?lang=en Average Net Income in Euros\
Measures Average Annual take home pay based on gross pay minus income tax and social security contributions.
Downloaded 11/5/2026 Saved as eu_annual_net_earnings.xlsx.\
Imported sheet 4(named sheet 4 in excel file but is 5th sheet since file contains summary spreadsheets as first sheet), row 12 containing Eu aggregate calculated as weighted average over all countries based on number of employees in country and rows 18 through 44 containg data for all 27 countries. 
https://ec.europa.eu/eurostat/databrowser/view/earn_nt_net__custom_24738908/default/table Net Income in Purchasing Power standard \
From same table as above but in PPS which are artificial currency that adjusts for price differences between country. PPS data was not used in dashboard but was used in 03-figure to create figure comparing relative rankings of net earnings in country if pps or euros were used.

**Source 3: Employment rates by educational attainment level for ages 20 to 64**\
Compiling Agency: Eurostat, source data from EU labor force survey\
https://ec.europa.eu/eurostat/databrowser/view/lfsa_ergaedcob__custom_24137529/default/table \
Measures number of employed person as percentage of population
Downloaded 11/5/2026 saved as eu_employment_rates.xlsx \
Imported Sheet 2 row 14 containing EU 27 country aggregated employment rate and rows 16 through 42 containing data for EU countries. 

**Source 4: Employed persons by detailed occupation code(ISCO -08 two digit level) for ages 20 to 64**\
Measures total number of employees in occupation code for each country by year.This data was modified by dividing the employees for each occupation code by the total employees to create the percent of all employees with given occupation code. \
Selected 8 occupation codes, science and engineering professionals and associates, information technology professionals and associates, legal social cultural professionals, health professionals, health associate professionals, and hospital and retail or other service managers.
Compiling Agency: Eurostat, source data from EU labor force survey \
https://ec.europa.eu/eurostat/databrowser/view/lfsa_egai2d__custom_22220382/default/table \
Downloaded 11/20/2026 saved as eu_employment_by_profession.xlsx \
Imported sheet 2 containing count of total employees and sheets 3 through 7 and 9 to 11 containing count of employees in given occupation, row 13 containing EU 27 country aggregate and rows 15 through 41 containing EU country data. \

Note: The data was modified in R and eurostat is not responsible for modifications to the data \

**How do I run it** 

Open sta370-dashboard.Rproj, then run the scripts 01_import.R, 02_merge.R, and 03_figure.R from the script folder in order. Once the scripts have been run once they can be rerun in any order. \
Made with R version 4.5.2, shiny 1.15.0, tidyverse 2.0.0, dplyr 1.2.1, readxl 1.6.0, stringr 1.6.0, sf 1.1.3, rnaturalearth 1.20
ggiraph 0.9.8, patchwork 1.3.2 

**What does each script do**

- **01_import** \
 -Reads in data and writes out net_earnings_euro_clean.csv, net_earnings_pps_clean.csv, rent_percent_clean.csv, employment_rates_clean.csv, and employment_type_clean.csv. \
 -In R removed empty columns from data and pivoted data frame so that each country year observation is one row.Employment rates and type both contain 280 observations, 27 countries over 10 years plus one benchmark per year. The net earnings data has 279 observations since it has a missing value for Cyrpus 2016. The share of rent data has 278 observations since it has missing values for France 2021 and Slovika 2018.\
 -Merges total employees for each of the selected ISCO occupation codes,from different sheets of same excel file, and adds columns containing percent of total employees within occupation code out of total employees for each occupation code. Write out as employment_type_clean.csv

- **02_merge** \
 -Merges net earnings in euros and pps, rent percent, and employment rate by country name and year key and writes out as eu_data_clean.csv

- **03_figure** \
 -Draws map and bar chart of net earnings, rent percent, and employment rates and saves as png in output. These plots are static versions of the figures that can be viewed on the dashboard. \
 -Draws scatter plot of rent percent vs net earnings both in euros and pps named interactive_rent_earnings_euro and interactive_rent_earnings_pps. Also saves rent vs earnings in euro as png. \
 -Draws plots of rent percent and net earnings over time for Scandinavian, western, eastern and southern regions and saves as png to test if regional trends and observations of which countries offer the best balance between earnings and rent from the 2025 data have been consistent over time. Net earnings in these plots are not adjusted for inflation since the figures are mainly aimed at testing what qualitative trends in relative rankings of countries from this dashboard presenting 2025 data would be present in previous years and which have showed more variation over time.\
 -Draws interactive figure named combined_euros_pps_earnings_bar that shows both bar chart of net earnings in euros and pps to compare effect that presenting data in euros vs pps would have on results of dashboard. \
 -To view interactive plots, type name of plot into console after running 03-figure

**What is in each folder**
```text
├── app
│   ├── app.R
│   ├── data
│   │   ├── employment_rates_clean.csv
│   │   ├── employment_type_benchmark_clean.csv
│   │   ├── employment_type_clean.csv
│   │   ├── eu_annual_net_earnings.xlsx
│   │   ├── eu_annual_net_earning_pps.xlsx
│   │   ├── eu_data_clean.csv
│   │   ├── eu_employment_by_profession.xlsx
│   │   ├── eu_employment_rates.xlsx
│   │   ├── eu_rent_percent_disposable_income.xlsx
│   │   ├── net_earnings_euro_clean.csv
│   │   ├── net_earnings_pps_clean.csv
│   │   └── rent_percent_clean.csv
│   └── rsconnect
│       └── connect.posit.cloud
├── data
│   ├── employment_rates_clean.csv
│   ├── employment_type_benchmark_clean.csv
│   ├── employment_type_clean.csv
│   ├── eu_annual_net_earnings.xlsx
│   ├── eu_annual_net_earning_pps.xlsx
│   ├── eu_data_clean.csv
│   ├── eu_employment_by_profession.xlsx
│   ├── eu_employment_rates.xlsx
│   ├── eu_rent_percent_disposable_income.xlsx
│   ├── net_earnings_euro_clean.csv
│   ├── net_earnings_pps_clean.csv
│   └── rent_percent_clean.csv
├── LICENSE
├── output
│   ├── earnings_bar.png
│   ├── earnings_bar_euro_pps.png
│   ├── eastern_earnings_rent.png
│   ├── employmentrates_bar.png
│   ├── employment_map.png
│   ├── NetEarning_map.png
│   ├── net_earnings_bar_pps_euro_bar.png
│   ├── rent_bar.png
│   ├── rent_earnings_scatterplot.png
│   ├── scandinavian_earnings_rent.png
│   ├── Shareofrent_map.png
│   ├── southern_earnings_rent.png
│   └── western_earnings_rent.png
├── README.md
├── scripts
│   ├── 01_import.R
│   ├── 02_merge.R
│   └── 03_figure.R
└── sta370-dashboard.Rproj
```
**Who made it and when was it last updated**
Emily O'Keeffe 12/14
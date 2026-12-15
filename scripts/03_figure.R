#install.packages("sf")
#install.packages("rnaturalearth")
#install.packages("ggiraph")
library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggiraph)
library(patchwork)
library(ggplot2)

# read in data 
eu_data <- read.csv('data/eu_data_clean.csv')

employment_type <- read.csv("data/employment_type_clean.csv")

# use rnaturallearth to get world country mapping data as an sf object
world <- ne_countries(scale = "medium", returnclass = "sf")

# filter for European countries and Cyrpus since in eu but geographically located in Asia
europe <- world %>% 
  filter(continent == "Europe" | name == "Cyprus")

# add region subgroup column from map data to eu data 
eu_data <- eu_data %>%
  left_join(europe %>% select(name,subregion),by=c("country" = "name"))

eu_data_2025 <- eu_data %>%
  filter(year == 2025)

#left join map data to net_earnings by name of country
# will drop benchmarks 
eu_map_data <- europe %>%
  left_join(eu_data_2025, by = c("name" = "country"))
eu_data_2025 <- eu_data %>%
  filter(year == 2025)

employment_type_2025 <- employment_type %>%
  filter( year == 2025)

coloring = "magma"
# Plot map of net earnings by country 
plot1 <- ggplot(eu_map_data) +
  geom_sf(aes(fill = net_earnings_euro), color = "white") +
  scale_fill_viridis_c(name ="Net Earnings", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Annual Net Earnings in Euros",
       subtitle = "Northern and Western region have higher net incomes \n while southern and eastern regions have lower net incomes",
       caption ="Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.")

# plot in purchasing power standard
plot_pps <- ggplot(eu_map_data) +
  geom_sf(aes(fill = net_earnings_pps), color = "white") +
  scale_fill_viridis_c(name ="Net Earnings", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Annual Net Earnings in PPS",
       subtitle = "Northern and Western region have higher net incomes while southern and eastern regions have lower net incomes",
       caption ="Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.")

#plot percent of disposable income spent on rent by country 
plot2 <- ggplot(eu_map_data) +
  geom_sf_interactive(aes(fill = rent_percent,tooltip = name, data_id = name)) +
  scale_fill_viridis_c(name ="Percent spent", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Average share of dispoable income spent on rent",
       subtitle = "Northern region has highest rent percents.",
       caption ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households. Grayed out countries are not in the EU.")

#plot map of employment rates by country 
plot3 <- ggplot(eu_map_data) +
  geom_sf(aes(fill = employment_rates), color = "white") +
  scale_fill_viridis_c(name ="Percent", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Employment rates",
       subtitle = "Employment rates above 70% throughout most of Europe.\n Central and Northern region tends to have highest rate",
       caption ="Source:Eurostat Employment rates by educational attainment level.Grayed out countries are not in the EU.")

#bar plot of employment rates 2025 
employment_benchmark <- eu_data_2025$employment_rates[eu_data_2025$country == "European_Union"]

plot4 <- ggplot(eu_data_2025, aes(y=reorder(country,employment_rates), x= employment_rates)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = employment_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="European Union 2025 Employment Rates",
       x= "Employment Rate",
       y= "Country",
       subtitle = "Employment rates average around 75% across EU ranging from 84% in Malta to 68% in Italy.",
       caption ="Source: Eurostat Employment rates by educational attainment level")

#bar plot of rent percent 2025 
rent_benchmark <- eu_data_2025$rent_percent[eu_data_2025$country == "European_Union"]

rent_bar <- ggplot(eu_data_2025, aes(y=reorder(country,rent_percent), x= rent_percent)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = rent_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="Eu Countries by 2025 Average share of dispoable income spent on rent",
       x= "Percent Spent",
       y= "Country",
       subtitle = "Rent Prices average about 30% across EU ranging from 45% in Malta to 15% in Lativa.",
       caption ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households. Grayed out countries are not in the EU.")

#bar plot of net earnings
earnings_benchmark <- eu_data_2025$net_earnings_euro[eu_data_2025$country == "European_Union"]
earnings_bar <- ggplot(eu_data_2025, aes(y=reorder(country,net_earnings_euro), x= net_earnings_euro)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = earnings_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="Eu Countries by 2025 Annual Net Earnings in Euros",
       x= "Net Earnings",
       y= "Country",
       subtitle = "Net Income averages 30,000 across EU ranging from 56,000 in Luxembourg to 14,000 in Romania.",
       caption ="Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.")

# interactive scatter plot in euros 
scatter_rent <- ggplot(eu_data_2025, aes(x= net_earnings_euro, color = subregion, y= rent_percent, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  labs(title="Average Net Earnings vs Average percent of disposable income spent on rent 2025",
       x= "Net Earnings(Euro)",
       y= "Rent Percent",
       subtitle = "Countries further down and to the right have both higher net income and lower rent proportions.",
       caption ="Source: Eurostat")+
  # change legend label for EU average from NA
  scale_color_discrete(
    labels = \(x) ifelse(is.na(x), "EU average", x),
    na.value = "red4" #set color of eu label 
  )
#create interactive plot
interactive_rent_earnings_euro <- girafe(ggobj = scatter_rent)

# interactive scatter plot in pps 
scatter_rent_pps <- ggplot(eu_data_2025, aes(x= net_earnings_pps, color = subregion, y= rent_percent, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  labs(title="Average Net Earnings vs Average percent of disposable income spent on rent 2025",
       x= "Net Earnings(Purchasing Power Standard)",
       y= "Rent Percent",
       subtitle = "Countries further down and to the right have both higher net income and lower rent proportions.",
       caption ="Source: Eurostat")+
  # change legend label for EU average from NA
  scale_color_discrete(
    labels = \(x) ifelse(is.na(x), "EU average", x),
    na.value = "red4" #set color of eu label 
  )
#create interactive plot
interactive_rent_earnings_pps <- girafe(ggobj = scatter_rent_pps)


grouping<- c("European_Union", "Denmark", "Finland","Sweden")
# rent over time scatter plot for Scandinavian region 
rent_plot_2 <- eu_data %>% filter(country %in% grouping) %>%
  ggplot(aes(x= year, y= rent_percent, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Percent of Dispoable Income Spent on Rent",
       x= "Year",
       y= "Rent Percent",
       caption ="Source:Eurostat Share of rent related to occupied dwelling in \n dispoable household income for 1 adult households")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50)
  )
earnings_plot_2 <- eu_data %>% filter(country %in% grouping) %>%
  ggplot(aes(x= year, y= net_earnings_euro, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Net earnings",
       x= "Year",
       y= "Net Earnings(Euro)",
       caption ="Source: Eurostat Annual Net Income for single person \n without children making 100% of average \n note: Net earnings not adjusted for inflation over time")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50000)
  )
combined_northern_plot <- earnings_plot_2 + rent_plot_2 +
  plot_annotation(title = "Scandanvian Region Net Earnings and Rent Percent", subtitle = "Denmark consistently has both highest earnings and lowest rent proportion")

# rent over time scatter plot for western region 
rent_plot_3 <- eu_data %>% filter(subregion == "Western Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= rent_percent, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Percent of Dispoable Income Spent on Rent",
       x= "Year",
       y= "Rent Percent",
       caption ="Source:Eurostat Share of rent related to occupied dwelling in \n dispoable household income for 1 adult households \n France 2021 missing from data.")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50)
  )
earnings_plot_3 <- eu_data %>% filter(subregion == "Western Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= net_earnings_euro, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Net earnings",
       x= "Year",
       y= "Net Earnings(Euro)",
       caption ="Source: Eurostat Annual Net Income for single person \n without children making 100% of average \n note: Net earnings not adjusted for inflation over time")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50000)
  )

combined_western_plot <- earnings_plot_3 + rent_plot_3 +
  plot_annotation(title = "Western Europe Net Earnings and Rent Percent", subtitle = "Region consistenly had above average net earnings. Austria and Germany had below average rent percents \n while the Nertherlands, Belgium and Luxembourg were above average. ")

# rent over time scatter plot for southern europe 
rent_plot_4 <- eu_data %>% filter(subregion == "Southern Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= rent_percent, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Percent of Dispoable Income Spent on Rent",
       x= "Year",
       y= "Rent Percent",
       caption ="Source:Eurostat Share of rent related to occupied dwelling in \n dispoable household income for 1 adult households")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50)
  )
earnings_plot_4 <- eu_data %>% filter(subregion == "Southern Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= net_earnings_euro, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Net earnings",
       x= "Year",
       y= "Net Earnings(Euro)",
       caption ="Source: Eurostat Annual Net Income for single person \n without children making 100% of average \n note: Net earnings not adjusted for inflation over time")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50000)
  )

combined_southern_plot <- earnings_plot_4 + rent_plot_4 +
  plot_annotation(title = "Southern Europe Net Earnings and Rent Percent", subtitle = "Region has below average net earnings. Greece and Spain both had high rent percents of around 40% ")

# rent over time scatter plot for eastern europe 
rent_plot_5 <- eu_data %>% filter(subregion == "Eastern Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= rent_percent, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Percent of Dispoable Income Spent on Rent",
       x= "Year",
       y= "Rent Percent",
       caption ="Source:Eurostat Share of rent related to occupied dwelling in \n dispoable household income for 1 adult households \n Slovakia 2018 missing from data")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50)
  )

earnings_plot_5 <- eu_data %>% filter(subregion == "Eastern Europe" | country == "European_Union") %>%
  ggplot(aes(x= year, y= net_earnings_euro, color = country, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype = "dashed")+
  labs(title="Net earnings",
       x= "Year",
       y= "Net Earnings(Euro)",
       caption ="Source: Eurostat Annual Net Income for single person \n without children making 100% of average \n note: Net earnings not adjusted for inflation over time")+
  scale_x_continuous(
    limits = c(2015, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
  scale_y_continuous(
    limits = c(0,50000)
  )

combined_eastern_plot <- earnings_plot_5 + rent_plot_5 +
  plot_annotation(title = "Eastern Europe Net Earnings and Rent Percent", subtitle = "Region has below average net earnings. \nCzechia had consistently below average rent percents around 20% while also tending to have slightly higher net earnings within region.")

# net earnings in euro vs pps 
net_bar_euro <- ggplot(eu_data_2025, aes(y=reorder(country,net_earnings_euro) , x= net_earnings_euro, tooltip = country, data_id = country)) +
  geom_col_interactive(hover_nearest = TRUE, fill= 'blue') +
  geom_vline(xintercept = earnings_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  scale_x_continuous(
    limits = c(0, 60000), 
    breaks = seq(0,60000, 15000) 
  ) +
  labs(title="2025 Net Earnings in Euro vs PPS",
       x= "Net Earnings(Euro)",
       y= "Country",
       )

pps_benchmark <- eu_data_2025$net_earnings_pps[eu_data_2025$country == "European_Union"]
net_bar_pps <- ggplot(eu_data_2025, aes(y=reorder(country,net_earnings_pps) , x= net_earnings_pps, tooltip = country, data_id = country)) +
  geom_col_interactive(hover_nearest = TRUE, fill ='blue') +
  scale_x_continuous(
    limits = c(0, 60000), 
    breaks = seq(0,60, 15000) 
  )+
  geom_vline(xintercept = pps_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(
       x= "Purchasing Power Standard",
       y= "Country",
       caption = "Source:Eurostat Annual Net Income single person without children making 100% of average.")
static_bar <- net_bar_euro + net_bar_pps
combined_euros_pps_earnings_bar <- girafe(ggobj = (static_bar))

# pivot so each year and profession is one row 
employment_data <- employment_type %>%
  select(country,year,ends_with("_percent"))%>%
  select(-starts_with("total")) %>%
  pivot_longer(
    cols=-c(year,country),# pivot all col except year and country 
    names_to = "profession", # set name of new column with profession labels
    values_to = "percent", # set name of new column with values to percent
  )

employment_eu <- employment_data %>%
  filter(country == "European_Union")

# plot all professions by year 
profession_byyear_plot <- ggplot(employment_eu, aes(y=percent , x= year, color = profession, tooltip = year, data_id = year)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype="dashed")+
  scale_x_continuous(
    limits = c(2016, 2025),               # Start and stop of the axis
    breaks = seq(2016, 2025, by = 2)     # Start, stop, and step size for ticks
  )+
labs(title="Total percent of employees in occupation code",
     x= "Year",
     y= "Rate",
     caption ="Source: Eurostat Percent of employees by two digit ISCO occupation code. Dashed Red line shows percentage across all of EU") 
interactive_plot_byyear <- girafe(ggobj =profession_byyear_plot )

# Set options for interactive plot
interactive_plot_byyear <- girafe_options(
  interactive_plot_byyear,
  opts_hover(css = "fill:cyan;stroke:black;cursor:pointer;"),
  opts_selection(type = "single", css = "fill:red;stroke:black;")
)

width = 16
height = 12
# save maps
ggsave("output/NetEarning_map.png",plot1,width = width,height= height )
ggsave("output/Shareofrent_map.png",plot2, width= width, height = height)
ggsave("output/employment_map.png",plot3, width= width, height = height)

# save bar charts 
ggsave("output/employmentrates_bar.png",plot4, width= width, height = height)
ggsave("output/rent_bar.png",rent_bar, width= width, height = height)
ggsave("output/earnings_bar.png",earnings_bar, width= width, height = height)

#scatter plots
ggsave("output/rent_earnings_scatterplot.png",scatter_rent, width= width, height = height)
ggsave("output/scandinavian_earnings_rent.png",combined_northern_plot, width= width, height = height)
ggsave("output/western_earnings_rent.png",combined_western_plot, width= width, height = height)
ggsave("output/southern_earnings_rent.png",combined_southern_plot, width= width, height = height)
ggsave("output/eastern_earnings_rent.png",combined_eastern_plot, width= width, height = height)

#install.packages("sf")
#install.packages("rnaturalearth")
#install.packages("ggiraph")
library(tidyverse)
#library(sf)
library(rnaturalearth)
library(freecurrencyapi)
library(ggiraph)
library(patchwork)
library(ggplot2)

# read in data 
eu_data <- read.csv('data/eu_data_clean.csv')

employment_type <- read.csv("data/employment_type_clean.csv")
employment_type_benchmark <- read.csv("data/employment_type_benchmark_clean.csv")

eu_data_2025 <- eu_data %>%
  filter(year == 2025)

# use rnaturallearth to get world country mapping data as an sf object
world <- ne_countries(scale = "medium", returnclass = "sf")

# filter for European countries 
europe <- world %>% 
  filter(continent == "Europe" | name == "Cyprus")

#left join map data to net_earnings by name of country
# will drop benchmarks 
eu_map_data <- europe %>%
  left_join(eu_data_2025, by = c("name"= "country"))

coloring = "magma"
# Plot map of net earnings by country 
fill_variable = 'net_earnings_euro'
plot1 <- ggplot(eu_map_data) +
  geom_sf(aes(fill = !!sym(fill_variable)), color = "white") +
  scale_fill_viridis_c(name ="Net Earnings", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Annual Net Earnings in Euros",
       caption ="Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.")

#plot percent of disposable income spent on rent by country 
plot2 <- ggplot(eu_map_data) +
  geom_sf(aes(fill = rent_percent), color = "white") +
  scale_fill_viridis_c(name ="Percent spent", option = coloring, direction = -1)+
  coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
  theme_void()+
  theme(
    plot.background = element_rect(fill = 'white'),
    plot.title = element_text(size = 20, face ="bold")
  )+
  labs(title = "Eu Countries by 2025 Average share of dispoable income spent on rent",
       caption ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households. Grayed out countries are not in the EU.")

#bar plot of employment rates 2025 
employment_benchmark <- eu_data_2025$employment_rates[eu_data_2025$country == "European_Union"]

plot3 <- ggplot(eu_data_2025, aes(y=reorder(country,employment_rates), x= employment_rates)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = employment_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="European Union 2025 Employment Rates",
       x= "Employment Rate",
       y= "Country",
       caption ="Source: Eurostat Employment rates by educational attainment level")

#bar plot of rent percent 2025 
rent_benchmark <- eu_data_2025$rent_percent[eu_data_2025$country == "European_Union"]

rent_bar <- ggplot(eu_data_2025, aes(y=reorder(country,rent_percent), x= rent_percent)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = rent_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="Eu Countries by 2025 Average share of dispoable income spent on rent",
       x= "Percent Spent",
       y= "Country",
       caption ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households. Grayed out countries are not in the EU.")

#bar plot of net earnings ranked by rent percent
earnings_benchmark <- eu_data_2025$net_earnings_euro[eu_data_2025$country == "European_Union"]

earnings_bar <- ggplot(eu_data_2025, aes(y=reorder(country,rent_percent), x= net_earnings_euro)) +
  geom_col(fill = "blue", color = "black") +
  geom_vline(xintercept = earnings_benchmark, color="red", linetype = "dashed", linewidth = 1)+
  labs(title="Eu Countries by 2025 Annual Net Earnings in Euros",
       x= "Net Earnings",
       y= "Country",
       caption ="Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.")

# interactive scatter plot 
plot4 <- ggplot(eu_data_2025, aes(x= net_earnings_euro, y= rent_percent, tooltip = country, data_id = country)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  labs(title="Average Net Earnings vs Average percent of disposable income spent on rent 2025",
       x= "Net Earnings",
       y= "Rent Percent",
       caption ="Source: Eurostat")

#create interactive plot
interactive_plot <- girafe(ggobj = plot4)

# Set options for the interactive plot
interactive_plot <- girafe_options(
  interactive_plot,
  opts_hover(css = "fill:cyan;stroke:black;cursor:pointer;"),
  opts_selection(type = "single", css = "fill:red;stroke:black;")
)


# pivot so each year and profession is one row 
employment_data <- employment_type_benchmark %>%
  select(-total_employees)%>%
  pivot_longer(
    cols=-year,# pivot all col except year 
    names_to = "profession", # set name of new column with profession labels
    values_to = "percent", # set name of new column with values to percent
  )
# plot all professions
profession_byyear_plot <- ggplot(employment_data, aes(y=percent , x= year, color = profession, tooltip = year, data_id = year)) +
  geom_point_interactive(hover_nearest = TRUE, size = 3) +
  geom_line(linetype="dashed")+
  labs(title="Total percent of employees in occupation code",
       x= "Year",
       y= "Rate",
       caption ="Source:Eurostat") +
    scale_x_continuous(
      limits = c(2015, 2025),               # Start and stop of the axis
      breaks = seq(2016, 2025, by = 1)     # Start, stop, and step size for ticks
    )
interactive_plot_byyear <- girafe(ggobj =profession_byyear_plot )

# pivot so each year and profession is one row 
employment_data_2 <- employment_type %>%
  select(country,year,ends_with("_percent"))%>%
  select(-starts_with("total")) %>%
  pivot_longer(
    cols=-c(year,country),# pivot all col except year and country 
    names_to = "profession", # set name of new column with profession labels
    values_to = "percent", # set name of new column with values to percent
  )

employment_eu <- employment_data_2 %>%
  filter(country == "European_Union")

# plot all professions
profession_byyear_plot_2 <- ggplot(employment_eu, aes(y=percent , x= year, color = profession, tooltip = year, data_id = year)) +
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
interactive_plot_byyear <- girafe(ggobj =profession_byyear_plot_2 )

# Set options for interactive plot
interactive_plot_byyear <- girafe_options(
  interactive_plot_byyear,
  opts_hover(css = "fill:cyan;stroke:black;cursor:pointer;"),
  opts_selection(type = "single", css = "fill:red;stroke:black;")
)

ggsave("output/NetEarning_map.png",plot1,width = width,height= height )
ggsave("output/Shareofrent_map.png",plot2, width= width, height = height)
ggsave("output/employmentrates_bar.png",plot3, width= width, height = height)
ggsave("output/rent_bar.png",rent_bar, width= width, height = height)
ggsave("output/earnings_rankedbyrent.png",earnings_bar, width= width, height = height)
ggsave("output/profession_byyear_plot.png",profession_byyear_plot_2, width=width, height=height)

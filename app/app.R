#install.packages("shinyWidgets")
library(shiny)
library(dplyr)
library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggiraph)
library(patchwork)
library(readr)
library(shinyWidgets)

# The Data ---------------------------------------------------------------------------------------
eu_country_names = c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia", "Spain", "Sweden")

eu_data <- read_csv("data/eu_data_clean.csv")
employment_type <- read.csv("data/employment_type_clean.csv")

eu_data_2025 <- eu_data %>%
  filter(year == 2025)

employment_type_2025 <- employment_type %>%
  filter(year == 2025)

# options for map fill 
map_fill_options <- list(rent = 'rent_percent', earnings = 'net_earnings_euro', employment_rate ='employment_rates')

# options for bar chart fill, same except also includes profession type
bar_chart_fill_options <- list(rent = 'rent_percent', earnings = 'net_earnings_euro', employment_rate ='employment_rates', profession_type = "profession_type")
legend_labels <- list(rent = 'Percent spent', earnings = 'Net Earnings Euros', employment_rate ='employment rate' )

# graph titles
graph_title <- list(rent = 'Average Share of Disposable Income Spent on rent', 
                    earnings = 'Average Annual Net Earnings in euros', 
                    employment_rate ='Employment rate' )
map_subtitles <- list(rent = "Northern region has highest rent percents", earnings = "Northern and Western region have higher net incomes \n while southern and eastern regions have lower net incomes.", employment_rate = "Employment rates above 70% throughout most of Europe. \n Central and Northern region tends to have highest rate")
bar_subtitles <- list(rent = "Rent Prices average about 30% across EU ranging from 45% in Malta to 15% in Lativa.", earnings = "Net Income averages 30,000 across EU ranging from 56,000 in Luxembourg to 14,000 in Romania", employment_rate = "Employment rates average around 75% across EU ranging from 84% in Malta to 68% in Italy.")
#sources 
sources <- list(rent ="Source: Eurostat Share of rent related to occupied dwelling \n in dispoable household income for 1 adult households.",
                earnings = 'Source: Eurostat Annual Net Income for single person \n without children making 100% of average.',
                employment_rate = "Source: Eurostat Employment rates by educational attainment level")

axis_labels <- list(rent = 'Percent', 
                    earnings = 'Net Income (Euros)', 
                    employment_rate ='Employment rate' )
# options for bar fill for profession  
bar_fill_options <- list(science_engineering_professionals = "science_and_engineering_professionals_percent",
                         science_engineering_associate = "science_and_engineering_associate_percent",
                         information_tech_professionals = "information_tech_professionals_percent",
                         information_tech_associates = "information_tech_associate_percent",
                         legal_social_cultural_professionals = "legal_social_professionals_percent",
                         health_professionals = "health_professionals_percent",
                         health_associate_professionals = "health_associate_professionals_percent",
                         hospitality_retail_managers = "hospitality_retail_percent"
)

bar_source = "Source: Eurostat Employed persons by detailed occupation code(ISCO -08 two digit level)
for ages 20 to 64."
bar_title = "Percent of Total Employees employed in Profession"
# get mapping data 
# use rnaturallearth to get world country mapping data as an sf object
world <- ne_countries(scale = "medium", returnclass = "sf")

# filter for European countries 
europe <- world %>% 
  filter(continent == "Europe" | name == "Cyprus")

#left join map data to net_earnings by name of country
# map data has country names in name column, eu_data_2025 has country names in country column
eu_map_data <- europe %>%
  left_join(eu_data_2025, by = c("name"= "country"))

eu_map_data <- eu_map_data %>%
  left_join(employment_type_2025, by = c("name"= "country"))
# join sub region column from map data to eu_data_2025 to create groupings for region filter 
eu_data_2025 <- eu_data_2025 %>%
  left_join(eu_map_data %>% select(name,subregion),by=c("country" = "name"))

employment_type_2025 <- employment_type_2025 %>%
  left_join(eu_map_data %>% select(name,subregion),by=c("country" = "name"))

# create list of region options user can chose from based on unique subgroups 
# remove western asia since only contains cyprus and NA created from EU benchmark that doesn't have subregion
region_options <- c(setdiff(unique(eu_data_2025$subregion),c("Western Asia", NA)), "all")
# The UI (what the reader sees) ------------------------------------------------------------------
button_width = 4
ui <- fluidPage(
  titlePanel(
    h1("European Union Countries Dashboard", style = "color: black;")),
    p("Interactive Map. Hover over country marker to highlight on all charts. Click country to shade on all charts.", style = "color: black;", style = "font-size: 18px;"),
    p("For: A single adult considering moving to Europe. Average Income and rent shown are for single adult earner",style = "color: black;"),
    p("The decision: Where in the EU Could I live?", style = "color: black;"),
    p("Explore net earnings, percent of income spent on rent, employment rates, and employment by profession across the EU in 2025", style = "color: black;"),

  # drop down controls
  fluidRow(
    #map fill drop down
    column(width = button_width, selectInput(inputId = "map_col_value",label = "Map fill Value",choices = map_fill_options, selected = c("net_earnings_euro"))),
    # bar chart fill drop down
    column( width = button_width,selectInput(inputId = "chart_col_value",label = "Bar Fill Value",choices = bar_chart_fill_options, selected = c("net_earnings_euro"))),
    # region selection drop down
    column( width = button_width, selectInput(inputId = "region_value",label = "Region Selection",choices = region_options, selected = c("all"))),
  ),
  # profession type options drop down in second row, offset = 4 makes it appear below bar fill
  fluidRow( column(width = button_width, offset =4,
    #profession type drop down, only displays when user selects profession type from bar chart fill
    conditionalPanel(
      condition = "input.chart_col_value == 'profession_type'",
      selectInput(
        inputId = "prof_fill_value",
        label = "Profession",
        choices = bar_fill_options,
        selected = c("science_and_engineering_professionals")
        )
      )
    ),
  ),
  girafeOutput(outputId = "fig_2"),
  
  p("Limitations: What this dashboard can not tell you"),
  p("Only average earnings and rent proportions are shown. Many indivdiuals will make much more or less then the average. Rent spending will also vary by location within a country."),
)


# The Server (how the figures are made) ----------------------------------------------------------
coloring = "magma" # sets fill scale on map 

title_text_size = 30
caption_text_size = 25
axis_text_size = 25
legend_text_size = 25
axis_tick_size = 25
server <- function(input, output) {
  
  output$fig_2 <- renderGirafe({
    # get name of selected column, use to update title, legend, and sources 
    # when new fill option is selected 
    selected_name <- names(map_fill_options)[map_fill_options == input$map_col_value]
    
    # get current region selection 
    if(input$region_value == "all"){
      selected_region <- eu_country_names # set region to list of all EU countries 
    }
    else{
      selected_region <- eu_data_2025 %>% filter(subregion == input$region_value)
      selected_region <- unique(selected_region$country) # get names of all countries in selected country 
    }
    
    # plot bar chart
    # plot employment by profession from employment_type_2025 if selected from drop down 
    if(input$chart_col_value == "profession_type"){
      selected_chart_name <- names(bar_fill_options)[bar_fill_options == input$prof_fill_value]
      
      # get benchmark
      benchmark_chart <- employment_type_2025 %>%
        filter(country == "European_Union") %>%
        pull(input$prof_fill_value) #gets benchmark value for chosen profession as vector 
      
      # filter to only include countries in selected region
      employment_data <- employment_type_2025 %>% 
        filter(country %in% selected_region)

      # make interactive bar chart 
      chart <- employment_data %>% filter(!is.na(.data[[input$prof_fill_value]])) %>%
        ggplot(aes(y=reorder(country,.data[[input$prof_fill_value]]), x= .data[[input$prof_fill_value]], tooltip = country, data_id = country)) +
        geom_col_interactive(fill = "blue", color = "black") +
        geom_vline(xintercept = benchmark_chart, color="black", linetype = "dashed", linewidth = 1.5)+
        labs(title=paste(bar_title, " ",selected_chart_name),
             x= "Percent",
             y= "Country",
             caption =bar_source)+
        theme(
          plot.background = element_rect(fill = 'white'),
          plot.title = element_text(size = title_text_size, face ="bold"),
          plot.caption = element_text(size = caption_text_size),
          axis.title = element_text(size = axis_text_size),
          axis.text = element_text(size = axis_tick_size),
          legend.position = "none"
        )
    } 
    
    #if anything else is selected, plot from eu_data_2025
    else {
      selected_chart_name <- names(bar_chart_fill_options)[bar_chart_fill_options == input$chart_col_value]
      
      # get benchmark for bar plot
      benchmark_chart <- eu_data_2025 %>%
        filter(country == "European_Union") %>%
        pull(input$chart_col_value)
      # filter to only include countries in selected region
      bar_data <- eu_data_2025 %>% 
        filter(country %in% selected_region)
      
      # make interactive bar chart 
      chart <- bar_data %>% filter(!is.na(.data[[input$chart_col_value]])) %>%
        ggplot(aes(y=reorder(country,.data[[input$chart_col_value]]), x= .data[[input$chart_col_value]], color = country %in% selected_region, linewidth = country %in% selected_region, tooltip = country, data_id = country)) +
        geom_col_interactive(fill = "blue", color = "black") +
        geom_vline(xintercept = benchmark_chart, color="black", linetype = "dashed", linewidth = 1.5)+
        labs(title=graph_title[[selected_chart_name]],
             x= axis_labels[[selected_chart_name]],
             y= "Country",
             subtitle = bar_subtitles[[selected_chart_name]],
             caption =paste(sources[[selected_chart_name]], "\n Dotted black line shows population weighted average across all EU countries."))+
        theme(
          plot.background = element_rect(fill = 'white'),
          plot.title = element_text(size = title_text_size, face ="bold"),
          plot.subtitle = element_text(size = caption_text_size, face ="bold"),
          plot.caption = element_text(size = caption_text_size),
          axis.title = element_text(size = axis_text_size),
          axis.text = element_text(size = axis_tick_size),
          legend.position = "none" # remove legend from bar chart 
        )
    }
   
    # make interactive map, make sure data_id matches for linked highlighting 
    map <- ggplot(eu_map_data) +
      geom_sf_interactive(aes(fill = .data[[input$map_col_value]], tooltip = name, data_id = name), color = "white") +
      # highlight region selection on map
      geom_sf(data =~filter(., name %in% selected_region), fill = NA, color = "powderblue", linewidth = 4)+
      scale_fill_viridis_c(name = legend_labels[[selected_name]], option = coloring, direction = -1)+
      coord_sf(xlim = c(-25, 50), ylim = c(35, 70), expand = FALSE) +
      theme_void()+
      theme(
        plot.background = element_rect(fill = 'white'),
        plot.title = element_text(size = title_text_size, face ="bold"),
        plot.subtitle = element_text(size = caption_text_size, face ="bold"),
        plot.caption = element_text(size = caption_text_size),
        axis.title = element_text(size = axis_text_size),
        legend.text = element_text(size = 15),
        legend.title = element_text(size = 15, face = "bold"),
      )+
      labs(title = graph_title[[selected_name]],
           subtitle = map_subtitles[[selected_name]],
           caption = paste(sources[[selected_name]], "\n Grayed Out countries are not in the EU."))
    
    # interactive scatter plot net earnings vs rent
    scatter <- ggplot(eu_data_2025, aes(x= net_earnings_euro, y= rent_percent, color=subregion, tooltip = country, data_id = country)) +
      geom_point_interactive(hover_nearest = TRUE, size = 10) +
      labs(title="Average Net Earnings vs Average percent of disposable income spent on rent 2025",
           x= "Net Earnings",
           y= "Rent Percent",
           caption ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households \n and Annual Net Income for single person \n without children making 100% of average. \nCountries colored by UN standard m49 geograhpic sub regions.",
           subtitle = "Countries further right and down on the plot have both higher average net income and lower average rent percents. ",
           color = "Region") +
      theme_minimal()+
      theme(
        plot.background = element_rect(fill = 'white'),
        plot.title = element_text(size = title_text_size, face ="bold"),
        plot.caption = element_text(size = caption_text_size),
        axis.title = element_text(size = axis_text_size),
        legend.text = element_text(size = legend_text_size),
        legend.title = element_text(size = legend_text_size, face = "bold"),
        axis.text = element_text(size = axis_tick_size),
        plot.subtitle = element_text(size = caption_text_size)
      )+
      # change legend label for EU Average, sub region for EU average is NA so change NA legend label to EU Average
      scale_color_discrete(
        labels = \(x) ifelse(is.na(x), "EU average", x),
        na.value = "red4" # set color of EU Average Dot 
      )
    # create plot layout 5 columns by 3 rows, A is first plot, B is 2nd plot, C is third plot, # are spaces between plots
    layout <-"
              AA#BB
              #####
              #CCC#
              "
    
    
    #plot combined charts, use patchwork to combine, widths and height control sizes of columns and rows created in  layout 
    girafe(
      ggobj = map + chart + scatter + plot_layout(design=layout, 
                                                  widths = c(1, 1, 0.2, 1, 1), # width of each of 5 columns 
                                                  heights = c(1, 0.15, 1)), # height of each of 4 rows 
      width_svg = 36, # had to specify width, height, and point size to avoid error from default null value
      height_svg = 24,
      pointsize = 12
    )
  })
}


# Run the App ------------------------------------------------------------------------------------

shinyApp(ui = ui, server = server)
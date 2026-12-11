library(shiny)
library(dplyr)
library(tidyverse)
library(sf)
library(rnaturalearth)
library(freecurrencyapi)
library(ggiraph)
library(patchwork)
library(readr)

# The Data ---------------------------------------------------------------------------------------
eu_country_names = c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia", "Spain", "Sweden")

eu_data <- read_csv("data/eu_data_clean.csv")
employment_type <- read.csv("data/employment_type_clean.csv")

eu_data_2025 <- eu_data %>%
  filter(year == 2025)

employment_type_2025 <- employment_type %>%
  filter(year == 2025)

eu_column_names <- colnames(eu_data_2025)

# options for map fill 
fill_options <- list(rent = 'rent_percent', earnings = 'net_earnings_euro', employment_rate ='employment_rates', profession_type = "profession_type" )
legend_labels <- list(rent = 'Percent spent', earnings = 'Net Earnings Euros', employment_rate ='employment rate' )
# graph titles
graph_title <- list(rent = 'Eu countries by Average Share of Disposable Income Spent on rent', 
                    earnings = 'Eu countries by Annual Net Earnings in euros', 
                    employment_rate ='Eu Countries by Employment rate' )
#sources 
sources <- list(rent ="Source: Eurostat Share of rent related to occupied dwelling in dispoable household income for 1 adult households. Grayed out countries are not in the EU.",
                earnings = 'Source: Eurostat Annual Net Income for single person without children making 100% of average. Grayed out countries are not in the EU.',
                employment_rate = "Source: Eurostat Employment rates by educational attainment level")

# options for bar fill for profession  
bar_fill_options <- list(science_engineering_professionals = "science_and_engineering_professionals_percent",
                         science_engineering_associate = "science_and_engineering_associate_percent",
                         information_tech_professionals = "information_tech_professionals_percent",
                         information_tech_associates = "information_tech_associate_percent",
                         legal_social_cultural_professionals = "legal_social_professionals_percent",
                         health_professionals = "health_professionals_percent",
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

# join region column from map data to eu_data_2025 
eu_data_2025 <- eu_data_2025 %>%
  left_join(eu_map_data %>% select(name,subregion),by=c("country" = "name"))

employment_type_2025 <- employment_type_2025 %>%
  left_join(eu_map_data %>% select(name,subregion),by=c("country" = "name"))

region_options <- c(setdiff(unique(eu_data_2025$subregion),c("Western Asia", NA)), "all")
# The UI (what the reader sees) ------------------------------------------------------------------

ui <- fluidPage(
  
  titlePanel("EU Countries Dashboard"),
  p("For: A single Adult considering moving to Europe. Average Income and rent shown are for single adult earner"),
  p("The decision: Where in Europe Could I live? "),
  
  selectInput(inputId = "map_col_value",label = "Map fill Value",choices = fill_options, selected = c("net_earnings_euro")),
  
  selectInput(inputId = "chart_col_value",label = "Bar Fill Value",choices = fill_options, selected = c("net_earnings_euro")),

  selectInput(inputId = "region_value",label = "Region Selection",choices = region_options, selected = c("all")),
  
  #only displays when user selects profession type from drop down menu
  conditionalPanel(
    condition = "input.chart_col_value == 'profession_type'",
    selectInput(
      inputId = "prof_fill_value",
      label = "Profession",
      choices = bar_fill_options,
      selected = c("science_and_engineering_professionals")
    )
  ),
  
  p("Interactive Map. Hover over country to highlight on map and bar charts."),
  girafeOutput(outputId = "fig_2"),
  
  p("Benchmark shown by black dotted lines on bar graph are population weighted averages across all EU countries.")
  
)


# The Server (how the figures are made) ----------------------------------------------------------
coloring = "magma" # sets fill scale on map 

title_text_size = 24
caption_text_size = 15
axis_text_size = 18
server <- function(input, output) {
  
  selected_region <- reactive({
    if(input$region_value == "all"){
      selected_region = eu_country_names
    }
    else{
      selected_region = unique(eu_data_2025[[input$region_value]])
    }
  })
  output$fig_2 <- renderGirafe({
    # get name of selected column, use to update title, legend, and sources 
    # when new fill option is selected 
    selected_name <- names(fill_options)[fill_options == input$map_col_value]
    
    # get highlighted region 
    if(input$region_value == "all"){
      selected_region = eu_country_names
    }
    else{
      selected_region = eu_data_2025 %>% filter(subregion == input$region_value)
      selected_region = unique(selected_region$country)
    }
    
    # plot bar chart
    # plot employment by profession from employment_type_2025 if selected from drop down 
    if(input$chart_col_value == "profession_type"){
      selected_chart_name <- names(bar_fill_options)[bar_fill_options == input$prof_fill_value]
      
      # get benchmark for bar plot
      benchmark_chart <- employment_type_2025 %>%
        filter(country == "European_Union") %>%
        pull(input$prof_fill_value)
      
      # filter to only include countries in selected region
      employment_data <- employment_type_2025 %>% 
        filter(country %in% selected_region)

      # make interactive bar chart 
      chart <- employment_data %>% filter(!is.na(.data[[input$prof_fill_value]])) %>%
        ggplot(aes(y=reorder(country,.data[[input$prof_fill_value]]), x= .data[[input$prof_fill_value]], tooltip = country, data_id = country)) +
        geom_col_interactive(fill = "blue", color = "black") +
        geom_vline(xintercept = benchmark_chart, color="black", linetype = "dashed", linewidth = 1)+
        labs(title=paste(bar_title, " ",selected_chart_name),
             x= "Percent",
             y= "Country",
             caption =bar_source)+
        theme(
          plot.background = element_rect(fill = 'white'),
          plot.title = element_text(size = title_text_size, face ="bold"),
          plot.caption = element_text(size = caption_text_size),
          axis.title = element_text(size = axis_text_size),
          legend.position = "none"
        )
    } 
    # if anything else is selected, plot from eu_data_2025
    else {
      selected_chart_name <- names(fill_options)[fill_options == input$chart_col_value]
      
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
        geom_vline(xintercept = benchmark_chart, color="black", linetype = "dashed", linewidth = 1)+
        labs(title=graph_title[[selected_chart_name]],
             x= selected_chart_name,
             y= "Country",
             caption =sources[[selected_chart_name]])+
        theme(
          plot.background = element_rect(fill = 'white'),
          plot.title = element_text(size = title_text_size, face ="bold"),
          plot.caption = element_text(size = caption_text_size),
          axis.title = element_text(size = axis_text_size),
          legend.position = "none"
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
        plot.caption = element_text(size = caption_text_size),
        axis.title = element_text(size = axis_text_size)
      )+
      labs(title = graph_title[[selected_name]],
           caption = sources[[selected_name]])
    
    # interactive scatter plot net earnings vs rent
    scatter <- ggplot(eu_data_2025, aes(x= net_earnings_euro, y= rent_percent, color=subregion, tooltip = country, data_id = country)) +
      geom_point_interactive(hover_nearest = TRUE, size = 10) +
      labs(title="Average Net Earnings vs Average percent of disposable income spent on rent 2025",
           x= "Net Earnings",
           y= "Rent Percent",
           caption ="Source: Eurostat") +
      theme_minimal()+
      theme(
        plot.background = element_rect(fill = 'white'),
        plot.title = element_text(size = title_text_size, face ="bold"),
        plot.caption = element_text(size = caption_text_size),
        axis.title = element_text(size = axis_text_size)
      ) +
      scale_color_discrete(na.translate = FALSE)
    
    #plot combined charts, use patchwork to combine 
    girafe(
      ggobj = map + chart + scatter,
      width_svg = 48, # had to specify width, height, and point size to avoid error from default null value
      height_svg = 16,
      pointsize = 12,
      opts_hover(css = "fill:cyan;stroke:black;cursor:pointer;"),
      opts_selection(type = "single", css = "fill:red;stroke:black;")
    )
  })
}


# Run the App ------------------------------------------------------------------------------------

shinyApp(ui = ui, server = server)
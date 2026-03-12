# Libraries used 
library(tidyverse)
library(dplyr)
library(ggplot2)
library(ggtime) 
library(tsibble)
library(shiny)
library(DT)
library(rsconnect)

# Fuel Data Prices (collected every Monday since 1990)
weekly_gas_prices <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-01/weekly_gas_prices.csv')

# Filters gasoline prices by grade, formulation, and year
filtered_gasoline <- function(df=weekly_gas_prices, grade_input="all", formulation_input="all", year_min=1994, year_max=2025){
  df %>% 
    filter((fuel=="gasoline" & grade==grade_input &formulation==formulation_input & (year(date) >= year_min & year(date) <= year_max))) %>% 
    mutate(month = yearmonth(date)) %>% 
    group_by(month) %>% 
    summarize(avg_price=mean(price)) %>% 
    as_tsibble(index=month)
}

# Filters diesel prices by grade and year (formulation is not applicable)
filtered_diesel <- function(df=weekly_gas_prices, grade_select="all", year_min=1994, year_max=2025){
  df %>% 
    filter((fuel=="diesel" & grade==grade_select & (year(date) >= year_min & year(date) <= year_max))) %>% 
    mutate(month = yearmonth(date)) %>% 
    group_by(month) %>% 
    summarize(avg_price=mean(price)) %>% 
    as_tsibble(index=month)
}

# Seasonal plot representing gasoline filtered data
gasoline_seasonal_plot <- function(df){
  df %>%
    gg_season(avg_price) +
    labs(y="$ (per gallon)", 
         x="Month",
         title="Seasonal Gasoline Prices by Month",
         subtitle="Colored by year")
}

# Diesel plot representing diesel filtered data 
diesel_seasonal_plot <- function(df){
  df %>%
    gg_season(avg_price) +
    labs(y="$ (per gallon)", 
         x="Month",
         title="Seasonal Diesel Prices by Month",
         subtitle="Colored by year. Note: Diesel price data is available starting in 1994")
}

# Gets yearly fuel data and filters by grade and formulation for each type of fuel
filter_fuel_year <- function(df=weekly_gas_prices, gas_grade="all", gas_formulation="all", diesel_grade="all"){
  df %>% 
    filter((fuel=="gasoline" & grade==gas_grade & formulation==gas_formulation) |
             (fuel=="diesel" & grade==diesel_grade)) %>%
    mutate(year=year(date)) %>% 
    group_by(year, fuel) %>% 
    summarize(avg_price = mean(price))
}

# Plots yearly data of fuel fuel prices colored by fuel type
year_avg_plot <- function(df){
  ggplot(df, aes(x=year, y=avg_price, color=fuel)) +
    geom_point() +
    geom_line() +
    
    # Marks the 2008 recession 
    annotate("text", x=2008, y=4, label="2008 Recession", size=4.6) +
    
    # Marks the start of COVID-19
    annotate("text", x=2019, y=3.4, hjust=0.7, label="COVID-19 Pandemic", size=3.6) +
    
    # Marks Russia's Invasion of Ukraine
    annotate("text",x=2022, y=5.2, hjust=0.6, label="Russia's Invasion of Ukraine", size=4.6) +
    scale_x_continuous(breaks = seq(min(df$year), max(df$year), by = 2)) + 
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(x="Year",
         y="$ (Per Gallon)", 
         title="Fuel Prices by Year")
}

ui <- navbarPage(
  "Fuel Prices 1990-2025",
  
  # First tab with yearly fuel averages
  tabPanel("Yearly Fuel Averages", 
           h2("Average Yearly Fuel Prices"),
           p("Annotations mark major events affecting fuel prices: the 2008 recession, the COVID-19 pandemic, and Russia’s 2022 invasion of Ukraine."),
           
           fluidRow(
             
             # First column with fuel filters 
             column(3,
                    
                    # Gasoline filters 
                    h4("Filter Gasoline Data"), 
                    
                    # Selects the gasoline grade 
                    selectInput(
                      "year_gas_grade_select",
                      "Select Grade:",
                      choices = sort(unique(weekly_gas_prices$grade[!weekly_gas_prices$grade %in% c("low_sulfur", "ultra_low_sulfur")])),
                      selected = "all"
                    ),
                    
                    # Selects gasoline formulation 
                    selectInput(
                      "year_formulation_select",
                      "Select Formulation:",
                      choices = sort(unique(weekly_gas_prices$formulation)),
                      selected = "all"
                    ),
                    
                    # Filters for diesel data 
                    h4("Filter Diesel Data"), 
                    
                    # Selects diesel grade 
                    selectInput(
                      "year_diesel_grade_select",
                      "Select Grade:",
                      choices = sort(unique(weekly_gas_prices$grade[weekly_gas_prices$grade %in% c("all","low_sulfur","ultra_low_sulfur")])),
                      selected = "all"
                    ),
                    
                    # Action button to reset all filters in tab
                    actionButton("reset", "Reset Selection")
             ),
             
             # Column with the yearly averages plot 
             column(9,
                    plotOutput("yearly")
             )
           )
  ), 
  
  # Second tab holds seasonal data of fuel prices 
  tabPanel(
    "Seasonal Fuel Trends",
    
    h2("Monthly Fuel Trends Over the Years"), 
    
    fluidRow(
      column(3,
             
             # Filters the year for both fuels 
             sliderInput(
               "year_range",
               "Select Year Range:",
               min = min(year(weekly_gas_prices$date)),
               max = max(year(weekly_gas_prices$date)),
               value = c(1994, max(year(weekly_gas_prices$date))),
               step = 1, sep = ""
             ), 
             
             # Filters for gasoline data (same as other tab)
             h4("Filter Gasoline Data"), 
             
             selectInput(
               "gas_grade_select",
               "Select Grade:",
               choices = sort(unique(
                 weekly_gas_prices$grade[!weekly_gas_prices$grade %in% c("low_sulfur", "ultra_low_sulfur")])),
               selected = "all"
             ),
             
             selectInput(
               "formulation_select",
               "Select Formulation:",
               choices = c(sort(unique(weekly_gas_prices$formulation))),
               selected = "all"
             ),
             
             # Filters diesel data (same as other tab)
             h4("Filter Diesel Data"), 
             selectInput(
               "diesel_grade_select",
               "Select Grade:",
               choices = sort(unique(
                 weekly_gas_prices$grade[weekly_gas_prices$grade %in% c("all", "low_sulfur", "ultra_low_sulfur")])),
               selected = "all"
             ),
             
             # Button to reset all filters in tab
             actionButton("reset", "Reset Selection")
      ),
      
      # Columns with the gas and diesel seasonal plot 
      column(9,
             plotOutput("gasPlot"), 
             plotOutput("dieselPlot")
      )
    )
  )
)

server <- function(input, output, session){
  
  # Reactively filter the gasoline data
  gas_data <- reactive({
    filtered_gasoline(grade=input$gas_grade_select, 
                      formulation=input$formulation_select, 
                      year_min=input$year_range[1],
                      year_max=input$year_range[2])
  }) 
  
  # Reactively filter the diesel data 
  diesel_data <- reactive({
    
    # The minimum year for Diesel data is 1994 (keep it at 1994 instead of going earlier)
    if (input$year_range[1] < 1994){
      filtered_diesel(grade=input$diesel_grade_select, year_min=1994, year_max=input$year_range[2])
    }else{
      # Both years are in diesel data 
      filtered_diesel(grade=input$diesel_grade_select, year_min=input$year_range[1], year_max=input$year_range[2])
    }
    
  })
  
  # Reactively filter the yearly averages data 
  yearly_data <- reactive({
    filter_fuel_year(
      gas_grade = input$year_gas_grade_select,
      gas_formulation = input$year_formulation_select,
      diesel_grade = input$year_diesel_grade_select
    )
  })
  
  # Reset all selection values 
  observeEvent(input$reset, {
    updateSelectInput(session, "gas_grade_select",
                      selected = "all")
    
    updateSelectInput(session, "formulation_select",
                      selected = "all")
    
    updateSelectInput(session, "diesel_grade_select",
                      selected = "all")
    
    updateSelectInput(session, "year_gas_grade_select",
                      selected = "all")
    
    updateSelectInput(session, "year_formulation_select",
                      selected = "all")
    
    updateSelectInput(session, "year_diesel_grade_select",
                      selected = "all")
    
    updateSliderInput(session, "year_range", 
                      value=c(1994, max(year(weekly_gas_prices$date))))
  }
  )
  
  # Render the yearly average plot
  output$yearly <- renderPlot({
    year_avg_plot(yearly_data())
  })
  
  # Render the gasoline seasonal plot if there are valid years 
  output$gasPlot <- renderPlot({
    validate(
      need(nrow(gas_data()) > 0,
           "Gasoline data is not available for this selection.")
    )
    gasoline_seasonal_plot(gas_data())
  })
  
  # Render the diesel seasonal plot if there are valid years 
  output$dieselPlot <- renderPlot({
    validate(
      need(nrow(diesel_data()) > 0,
           "Diesel data is not available for this selection.")
    )
    diesel_seasonal_plot(diesel_data())
  })
  
}

shinyApp(ui, server)

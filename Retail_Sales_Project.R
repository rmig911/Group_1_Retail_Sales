setwd("/cloud/project")

library(shiny)
library(ggplot2)
library(dplyr)

#Import Retail Sales
sales <- read.csv("Group1_Retail_Sales.csv")

#Convert columns to categories for the filter
sales$Product_Category <- as.factor(sales$Product_Category)
sales$Region <- as.factor(sales$Region)

#Choices for the menu and checkboxes
category_choices <- c("All Categories", levels(sales$Product_Category))
region_choices <- levels(sales$Region)



ui <- fluidPage(
  #Title with our groupmembers names
  titlePanel("Retail Sales By Susana Gonzalez, Monserat Leon, Syed Ahmad, and Miguel Ramos"),
  
  #Business Question and data set description
  fluidRow(
    column(12,
           h4("Business Question"),
           p("Which product categories and regions generate the most revenue?"),
           h4("About the Dataset"),
           p("This is a dataset with",
             nrow(sales), "monthly sales records. Each row shows month & product category,",
             "region, units sold, unit price, and revenue.",
             "Categories: Beauty, Clothing, Electronics, Home, Sports.",
             "Regions: East, North, South, West."),
           hr())
  ),
  
  #adds a split with a sidebar to the left
  sidebarLayout(
    
    #Three different inputs
    sidebarPanel(
      h4("Filters"),
      
      #dropdown to select a category
      selectInput("category", "Product Category:",
                  choices = category_choices, selected = "All Categories"),
      
      #checkboxes to select any quantity of regions
      checkboxGroupInput("region", "Regions:",
                         choices = region_choices, selected = region_choices),
      
      #slider 1-12 in reference for the months
      sliderInput("months", "Months Range:",
                  min = 1, max = 12, value = c(1, 12), step = 1)
    ),
    
    # Dashboard visualizations and summary
    mainPanel(
      tabsetPanel(
        
        tabPanel("Plots & Summary",
                 plotOutput("categoryPlot"),
                 plotOutput("regionPlot"),
                 h3("Sales Summary"),
                 tableOutput("salesSummary")
        ),
        
        tabPanel("Findings & Recommendation",
                 br(),
                 h4("First Finding: Product Category Performance"),
                 p("Clothing generated the highest revenue at $117,687, accounting for", 
                   "approximately 28.8% of total revenue. Beauty generated the lowest revenue at $69,146."),
                 h4("Second Finding: Regional Performance"),
                 p("The South region generated the highest revenue at $135,434, ", 
                   "accounting for approximately 33.1% of total revenue. The West ", 
                   "region generated the lowest revenue at $79,561."),
                 h4("Recommendation"),
                 p(" Management should prioritize maintaining sufficient inventory ",
                   "for the clothing category while exploring opportunities to improve ",
                   "sales in the West region. Targeted marketing strategies and further ",
                   "analysis of customer preferences, pricing, and demand could help ",
                   "improve overall sales performance.")
                 
        )
        
      )   
    )     
  )       
)         

server <- function(input, output) {
  
  # Reactive filtering - Syed Ahmad
  filtered_sales <- reactive({
    
    data <- sales
    
    if (input$category != "All Categories") {
      data <- data %>%
        filter(Product_Category == input$category)
    }
    
    data <- data %>%
      filter(
        Region %in% input$region,
        Month >= input$months[1],
        Month <= input$months[2]
      )
    
    validate(
      need(nrow(data) > 0,
           "No sales records match the selected filters.")
    )
    
    return(data)
  })
  
  
  # Revenue by product category
  output$categoryPlot <- renderPlot({
    ggplot(filtered_sales(), aes(x = Product_Category, y = Revenue)) +
      geom_col(fill = "steelblue") +
      labs(title = "Revenue by Product Category",
           x = "Product Category",
           y = "Total Revenue ($)") + 
      scale_y_continuous(labels = scales::label_dollar()) +
      theme_minimal()
  })
  
  # Revenue by region
  output$regionPlot <- renderPlot({
    ggplot(filtered_sales(), aes(x = Region, y = Revenue)) +
      geom_col(fill = "seagreen") +
      coord_flip() +
      labs(title = "Revenue by Region",
           x = "Region",
           y = "Total Revenue ($)") +
      scale_y_continuous(labels = scales::label_dollar()) +
      theme_minimal()
  })
  
  # Sales summary table
  output$salesSummary <- renderTable({
    filtered_sales() %>%
      summarise(
        TotalRevenue = sum(Revenue, na.rm = TRUE),
        TotalUnits = sum(Units_Sold, na.rm = TRUE),
        AverageRevenue = mean(Revenue, na.rm = TRUE)
      )
  })
}

# Launch the application
shinyApp(ui = ui, server = server)




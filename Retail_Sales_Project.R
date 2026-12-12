setwd("/cloud/project")

library(shiny)
library(ggplot2)
library(dplyr)

sales <- read.csv("Group1_Retail_Sales.csv")

sales$Product_Category <- as.factor(sales$Product_Category)
sales$Region <- as.factor(sales$Region)
sales$Month_Name <- factor(month.abb[sales$Month], levels = month.abb)

category_choices <- c("All Categories", levels(sales$Product_Category))
region_choices <- levels(sales$Region)



ui <- fluidPage(
  
  titlePanel("Retail Sales By Susana Gonzalez, Monserat Leon, Syed Ahmad, and Miguel Ramos"),
  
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
  
  sidebarLayout(
    sidebarPanel(
      h4("Filters"),
      selectInput("category", "Product Category:",
                  choices = category_choices, selected = "All Categories"),
      checkboxGroupInput("region", "Regions:",
                         choices = region_choices, selected = region_choices),
      sliderInput("months", "Months Range:",
                  min = 1, max = 12, value = c(1, 12), step = 1)
    ),
    
    # Dashboard visualizations and summary
    mainPanel(
      plotOutput("categoryPlot"),
      plotOutput("regionPlot"),
      h3("Sales Summary"),
      tableOutput("salesSummary")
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

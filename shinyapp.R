library(rsconnect)
library(shiny)
library(ggplot2)
library(dplyr)
library(tidyverse)

pans_frequency_time <- read.csv("pans_frequency_time.csv")
pans_enviro_attitudes_time <- read.csv("pans_enviro_attitudes_time.csv")
merged_data <- merge(pans_frequency_time, pans_enviro_attitudes_time, by = "Date")

merged_data$Date <- as.Date(merged_data$Date)

merged_data <- merged_data %>%
  mutate(Daily = as.numeric(gsub("%", "", Daily))) %>%
  mutate(Weekly = as.numeric(gsub("%", "", Weekly))) %>%
  mutate(Monthly = as.numeric(gsub("%", "", Monthly))) %>%
  mutate(Less.often = as.numeric(gsub("%", "", Less.often))) %>%
  mutate(Never = as.numeric(gsub("%", "", Never))) %>%
  mutate(Compost = as.numeric(gsub("%", "", Compost))) %>%
  mutate(Switch.off.lights = as.numeric(gsub("%", "", Switch.off.lights))) %>%
  mutate(Recycle = as.numeric(gsub("%", "", Recycle))) %>%
  mutate(Reusable.bags = as.numeric(gsub("%", "", Reusable.bags))) %>%
  mutate(Local.produce = as.numeric(gsub("%", "", Local.produce)))

merged_data <- merged_data %>% 
  rename("Less often" = "Less.often") %>%
  rename("Switch off lights" = "Switch.off.lights") %>%
  rename("Reusable bags" = "Reusable.bags") %>%
  rename("Local produce" = "Local.produce")


ui <- fluidPage(
  titlePanel("Greenspace Visits and Environmental Actions"),
  sidebarLayout(
    sidebarPanel(
      dateRangeInput("date_range", "Select Date Range", 
                     start = min(merged_data$Date), end = max(merged_data$Date),
                     min = min(merged_data$Date), max = max(merged_data$Date),
                     separator = " - "),
      radioButtons("outdoor_visits", "Select Outdoor Visits Category",
                   choices = c("Daily", "Weekly", "Monthly", "Less often", "Never"),
                   selected = "Daily"),
      radioButtons("enviro_attitudes", "Select Environmental Attitude Category",
                   choices = c("Compost", "Switch off lights", "Recycle", "Reusable bags", "Local produce"),
                   selected = "Compost"),
      actionButton("update_button", "Update Plots")
    ),
    mainPanel(
      plotOutput("combined_plot")
    )
  )
)

server <- function(input, output) {
  # Filter based on user inputs
  filtered_data <- reactive({
    filter_data <- merged_data %>%
      filter(Date >= input$date_range[1] & Date <= input$date_range[2])
    return(filter_data)
  })
  
  output$combined_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = Date)) +
      geom_line(aes(y = .data[[input$outdoor_visits]], color = input$outdoor_visits)) +
      geom_line(aes(y = .data[[input$enviro_attitudes]], color = input$enviro_attitudes)) +
      labs(y = "Percentage",
           color = "Category") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

shinyApp(ui, server)
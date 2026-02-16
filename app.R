library(shiny)
library(dplyr)
library(palmerpenguins)

data("penguins", package = "palmerpenguins")

ui <- fluidPage(
  titlePanel("Penguins Explorer (Assignment 1)"),
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput(
        "species", "Select species:",
        choices = sort(unique(penguins$species)),
        selected = sort(unique(penguins$species))
      ),
      selectInput(
        "xvar", "X variable:",
        choices = c("bill_length_mm", "bill_depth_mm", "flipper_length_mm", "body_mass_g"),
        selected = "bill_length_mm"
      ),
      selectInput(
        "yvar", "Y variable:",
        choices = c("bill_length_mm", "bill_depth_mm", "flipper_length_mm", "body_mass_g"),
        selected = "flipper_length_mm"
      ),
      sliderInput(
        "mass", "Body mass range (g):",
        min = floor(min(penguins$body_mass_g, na.rm = TRUE)),
        max = ceiling(max(penguins$body_mass_g, na.rm = TRUE)),
        value = c(
          floor(min(penguins$body_mass_g, na.rm = TRUE)),
          ceiling(max(penguins$body_mass_g, na.rm = TRUE))
        )
      ),
      checkboxInput("reg", "Show regression line", value = FALSE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Scatter", plotOutput("scatter", height = 450)),
        tabPanel("Histogram", plotOutput("hist", height = 450)),
        tabPanel("Summary", tableOutput("summary"))
      )
    )
  )
)

server <- function(input, output, session) {

  filtered_data <- reactive({
    penguins %>%
      filter(
        species %in% input$species,
        !is.na(.data[[input$xvar]]),
        !is.na(.data[[input$yvar]]),
        !is.na(body_mass_g),
        body_mass_g >= input$mass[1],
        body_mass_g <= input$mass[2]
      )
  })

  output$scatter <- renderPlot({
    df <- filtered_data()
    plot(df[[input$xvar]], df[[input$yvar]],
         xlab = input$xvar, ylab = input$yvar, pch = 19)
    if (input$reg && nrow(df) >= 3) {
      abline(lm(df[[input$yvar]] ~ df[[input$xvar]]), lwd = 2)
    }
  })

  output$hist <- renderPlot({
    df <- filtered_data()
    hist(df[[input$xvar]],
         main = paste("Histogram of", input$xvar),
         xlab = input$xvar, breaks = 20)
  })

  output$summary <- renderTable({
    df <- filtered_data()
    df %>%
      summarise(
        n = n(),
        x_mean = mean(.data[[input$xvar]], na.rm = TRUE),
        x_sd   = sd(.data[[input$xvar]], na.rm = TRUE),
        y_mean = mean(.data[[input$yvar]], na.rm = TRUE),
        y_sd   = sd(.data[[input$yvar]], na.rm = TRUE)
      )
  })
}

shinyApp(ui, server)

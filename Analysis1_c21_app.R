# ============================================================
# MSDS 6371 Final Project - Analysis 1
# Step 10: R Shiny app -- SalePrice vs. GrLivArea by Neighborhood
#
# Lets a user interactively explore the relationship between living
# area and sale price for Century 21 Ames's three neighborhoods
# (NAmes, Edwards, BrkSide), matching the project's required deliverable:
# "a scatterplot of price of the home v. square footage (GrLivArea) and
#  allow for the plot to be displayed for at least the NAmes, Edwards
#  and BrkSide neighborhoods separately."
#
# To run: setwd() to this folder (or open app.R in RStudio and click
# "Run App"), make sure train.csv is present, then:
#   shiny::runApp()
# ============================================================

library(shiny)
library(ggplot2)

# ---- Load and prepare data once, at app startup ----
train <- read.csv("train.csv", stringsAsFactors = FALSE)

target_neighborhoods <- c("NAmes", "Edwards", "BrkSide")
c21 <- train[train$Neighborhood %in% target_neighborhoods, ]
c21$Neighborhood <- factor(c21$Neighborhood, levels = target_neighborhoods)

nb_colors <- c(NAmes = "#1F77B4", Edwards = "#FF7F0E", BrkSide = "#2CA02C")

area_min <- floor(min(c21$GrLivArea) / 100) * 100
area_max <- ceiling(max(c21$GrLivArea) / 100) * 100

# ============================================================
# UI
# ============================================================
ui <- fluidPage(
  titlePanel("Century 21 Ames: Sale Price vs. Living Area"),

  sidebarLayout(
    sidebarPanel(
      helpText("Explore how Sale Price relates to above-grade living area",
               "(GrLivArea) in the three neighborhoods Century 21 Ames sells in."),

      checkboxGroupInput(
        "neighborhoods", "Neighborhood(s) to display:",
        choices = target_neighborhoods,
        selected = target_neighborhoods
      ),

      sliderInput(
        "area_range", "Living area range (sq. ft.):",
        min = area_min, max = area_max,
        value = c(area_min, area_max), step = 50
      ),

      checkboxInput("show_lines", "Show regression line(s)", value = TRUE),
      checkboxInput("show_points", "Show individual homes (points)", value = TRUE),

      hr(),
      downloadButton("download_plot", "Download plot (PNG)"),

      hr(),
      helpText("Data: Kaggle 'House Prices: Advanced Regression Techniques'",
               "(Ames, Iowa housing data), subset to NAmes, Edwards, and BrkSide.")
    ),

    mainPanel(
      plotOutput("scatterPlot", height = "480px"),
      br(),
      h4("Summary statistics for current selection"),
      tableOutput("summaryTable")
    )
  )
)

# ============================================================
# Server
# ============================================================
server <- function(input, output, session) {

  # Reactive: filtered data based on user's neighborhood + area selections
  filtered_data <- reactive({
    req(input$neighborhoods)  # guard against zero neighborhoods selected
    df <- c21[c21$Neighborhood %in% input$neighborhoods &
                c21$GrLivArea >= input$area_range[1] &
                c21$GrLivArea <= input$area_range[2], ]
    df$Neighborhood <- droplevels(df$Neighborhood)
    df
  })

  # Build the ggplot object once, reused by both the render and the download
  build_plot <- function(df) {
    p <- ggplot(df, aes(x = GrLivArea, y = SalePrice, color = Neighborhood))

    if (input$show_points) {
      p <- p + geom_point(alpha = 0.7, size = 2)
    }
    if (input$show_lines) {
      p <- p + geom_smooth(method = "lm", se = TRUE, formula = y ~ x)
    }

    p +
      scale_color_manual(values = nb_colors, drop = TRUE) +
      scale_y_continuous(labels = scales::label_dollar()) +
      labs(
        title = "Sale Price vs. Above-Grade Living Area",
        subtitle = paste("Neighborhoods:", paste(sort(unique(df$Neighborhood)), collapse = ", ")),
        x = "Above-Grade Living Area (sq. ft.)",
        y = "Sale Price ($)"
      ) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
  }

  output$scatterPlot <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No homes match the current filters -- widen the living area range or select a neighborhood."))
    build_plot(df)
  })

  output$summaryTable <- renderTable({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No data to summarize."))

    do.call(rbind, lapply(split(df, df$Neighborhood), function(sub) {
      if (nrow(sub) == 0) return(NULL)
      data.frame(
        Neighborhood = as.character(sub$Neighborhood[1]),
        N = nrow(sub),
        Median_SalePrice = round(median(sub$SalePrice), 0),
        Mean_SalePrice = round(mean(sub$SalePrice), 0),
        Median_GrLivArea = round(median(sub$GrLivArea), 0)
      )
    }))
  })

  output$download_plot <- downloadHandler(
    filename = function() paste0("saleprice_vs_grlivarea_", Sys.Date(), ".png"),
    content = function(file) {
      ggsave(file, plot = build_plot(filtered_data()), width = 9, height = 6, dpi = 150)
    }
  )
}

# ============================================================
shinyApp(ui = ui, server = server)

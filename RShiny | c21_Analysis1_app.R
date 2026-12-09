# ============================================================
# MSDS 6371 Final Project - Analysis 1
#  R Shiny app -- SalePrice vs. GrLivArea by Neighborhood
# Deliverable: "a scatterplot of price of the home v. square
# footage (GrLivArea) and allow for the plot to be displayed for at
# least the NAmes, Edwards and BrkSide neighborhoods separately."
#
# To run: put this file in the same folder as train.csv, then in
# RStudio open app.R and click "Run App", or run shiny::runApp().
#
# Packages needed: shiny, bslib, ggplot2, plotly, DT, scales
# ============================================================


library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(DT)
library(scales)

# ---- Load and prepare data once, at app startup ----
train <- read.csv("train.csv", stringsAsFactors = FALSE)

target_neighborhoods <- c("NAmes", "Edwards", "BrkSide")
c21 <- train[train$Neighborhood %in% target_neighborhoods, ]
c21$Neighborhood <- factor(c21$Neighborhood, levels = target_neighborhoods)

nb_colors <- c(NAmes = "#4C72B0", Edwards = "#DD8452", BrkSide = "#55A868")

area_min <- floor(min(c21$GrLivArea) / 100) * 100
area_max <- ceiling(max(c21$GrLivArea) / 100) * 100

# ============================================================
# Theme: modern Bootstrap 5 look, custom accent color + Google font,
# built-in light/dark mode toggle (no custom CSS file needed)
# ============================================================
app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#4C72B0",
  "navbar-bg" = "#2C3E50"
)

# ============================================================
# UI
# ============================================================
ui <- page_sidebar(
  title = tags$span(icon("house-chimney"), "Century 21 Ames: Sale Price vs. Living Area"),
  theme = app_theme,

  sidebar = sidebar(
    title = "Filters",
    width = 300,

    input_dark_mode(id = "mode", mode = "light"),

    helpText("Explore how Sale Price relates to above-grade living area ",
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

    actionButton("reset_btn", "Reset filters", icon = icon("rotate-left"),
                 class = "btn-outline-secondary btn-sm"),

    hr(),
    downloadButton("download_plot", "Download plot (PNG)", class = "btn-primary btn-sm"),

    hr(),
    helpText("Data: Kaggle 'House Prices: Advanced Regression Techniques' ",
             "(Ames, Iowa), subset to NAmes, Edwards, and BrkSide.")
  ),

  # ---- Top row: at-a-glance value boxes ----
  layout_columns(
    fill = FALSE,
    value_box(
      title = "Homes selected",
      value = textOutput("vb_n", inline = TRUE),
      showcase = icon("house"),
      theme = "primary"
    ),
    value_box(
      title = "Median Sale Price",
      value = textOutput("vb_price", inline = TRUE),
      showcase = icon("sack-dollar"),
      theme = "success"
    ),
    value_box(
      title = "Median Living Area",
      value = textOutput("vb_area", inline = TRUE),
      showcase = icon("ruler-combined"),
      theme = "info"
    ),
    value_box(
      title = "Avg. $ per 100 sq.ft.",
      value = textOutput("vb_ppsf", inline = TRUE),
      showcase = icon("chart-line"),
      theme = "warning"
    )
  ),

  # ---- Main content: chart card + summary table card ----
  card(
    card_header("Sale Price vs. Above-Grade Living Area"),
    plotlyOutput("scatterPlot", height = "440px")
  ),

  card(
    card_header("Summary statistics for current selection"),
    DTOutput("summaryTable")
  )
)

# ============================================================
# Server
# ============================================================
server <- function(input, output, session) {

  # Reset button restores all filters to their defaults
  observeEvent(input$reset_btn, {
    updateCheckboxGroupInput(session, "neighborhoods", selected = target_neighborhoods)
    updateSliderInput(session, "area_range", value = c(area_min, area_max))
    updateCheckboxInput(session, "show_lines", value = TRUE)
    updateCheckboxInput(session, "show_points", value = TRUE)
  })

  # Reactive: filtered data based on user's neighborhood + area selections
  filtered_data <- reactive({
    req(input$neighborhoods)  # guard against zero neighborhoods selected
    df <- c21[c21$Neighborhood %in% input$neighborhoods &
                c21$GrLivArea >= input$area_range[1] &
                c21$GrLivArea <= input$area_range[2], ]
    df$Neighborhood <- droplevels(df$Neighborhood)
    df
  })

  # ---- Value boxes ----
  output$vb_n <- renderText({
    nrow(filtered_data())
  })
  output$vb_price <- renderText({
    df <- filtered_data()
    if (nrow(df) == 0) return("--")
    dollar(median(df$SalePrice), accuracy = 1)
  })
  output$vb_area <- renderText({
    df <- filtered_data()
    if (nrow(df) == 0) return("--")
    paste(format(median(df$GrLivArea), big.mark = ","), "sq ft")
  })
  output$vb_ppsf <- renderText({
    df <- filtered_data()
    if (nrow(df) < 2) return("--")
    fit <- lm(SalePrice ~ GrLivArea, data = df)
    dollar(coef(fit)[2] * 100, accuracy = 1)
  })

  # Build the ggplot object once, reused by both the interactive render
  # and the static PNG download
  build_plot <- function(df) {
    p <- ggplot(df, aes(x = GrLivArea, y = SalePrice, color = Neighborhood,
                         text = paste0("Neighborhood: ", Neighborhood,
                                        "<br>Living Area: ", format(GrLivArea, big.mark=","), " sq ft",
                                        "<br>Sale Price: ", dollar(SalePrice))))

    if (input$show_points) {
      p <- p + geom_point(alpha = 0.75, size = 2)
    }
    if (input$show_lines) {
      p <- p + geom_smooth(aes(text = NULL), method = "lm", se = TRUE, formula = y ~ x)
    }

    p +
      scale_color_manual(values = nb_colors, drop = TRUE) +
      scale_y_continuous(labels = scales::label_dollar()) +
      labs(
        title = NULL,
        x = "Above-Grade Living Area (sq. ft.)",
        y = "Sale Price ($)"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  }

  output$scatterPlot <- renderPlotly({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No homes match the current filters -- widen the living area range or select a neighborhood."))
    gg <- build_plot(df)
    ggplotly(gg, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.35),
        margin = list(b = 80)
      )
  })

  output$summaryTable <- renderDT({
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No data to summarize."))

    tbl <- do.call(rbind, lapply(split(df, df$Neighborhood), function(sub) {
      if (nrow(sub) == 0) return(NULL)
      data.frame(
        Neighborhood = as.character(sub$Neighborhood[1]),
        N = nrow(sub),
        Median_SalePrice = round(median(sub$SalePrice), 0),
        Mean_SalePrice = round(mean(sub$SalePrice), 0),
        Median_GrLivArea = round(median(sub$GrLivArea), 0)
      )
    }))

    datatable(tbl, rownames = FALSE, options = list(dom = "t", paging = FALSE)) %>%
      formatCurrency(c("Median_SalePrice", "Mean_SalePrice"), digits = 0) %>%
      formatRound("Median_GrLivArea", digits = 0)
  })

  # Static (non-interactive) ggplot version, used only for the PNG download
  output$download_plot <- downloadHandler(
    filename = function() paste0("saleprice_vs_grlivarea_", Sys.Date(), ".png"),
    content = function(file) {
      df <- filtered_data()
      static_plot <- build_plot(df) + labs(title = "Sale Price vs. Above-Grade Living Area")
      ggsave(file, plot = static_plot, width = 9, height = 6, dpi = 150)
    }
  )
}

# ============================================================
shinyApp(ui = ui, server = server)

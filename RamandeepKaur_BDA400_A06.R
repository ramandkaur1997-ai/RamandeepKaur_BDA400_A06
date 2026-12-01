# ==============================================================================
# BDA400 - Assignment 6: Technical Analysis using R, Visualization Phase
# Name: Ramandeep Kaur
# ==============================================================================

# 1. Install required packages into user library (Run ONCE, then comment out)
# install.packages(
#  c("shiny", "ggplot2", "quantmod", "TTR", "dplyr"),
# lib = Sys.getenv("R_LIBS_USER"),
#  repos = "https://cloud.r-project.org"
#)

# 2. Load necessary libraries
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)

# 3. Fetch historical stock data with error handling
fetch_stock_data <- function(symbol, start_date, end_date) {
  tryCatch({
    data <- getSymbols(
      Symbols = symbol,
      src = "yahoo",
      from = start_date,
      to = end_date,
      auto.assign = FALSE
    )
    data <- na.omit(data)
    return(data)
  }, error = function(e) {
    message(paste("Error fetching data for:", symbol, "-", e$message))
    return(NULL)
  })
}

# Quick test to verify data downloads properly:
test_data <- fetch_stock_data("AAPL", "2023-01-01", "2023-07-01")
head(test_data)
# Step 2: Shiny UI
# ==============================================================================
# Step 2: Visualizing Stock Data (Shiny UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("BDA400 - Technical Analysis Portfolio Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Stock Symbol:", value = "AAPL"),
      dateRangeInput(
        "date_range",
        "Select Date Range:",
        start = "2023-01-01",
        end = "2023-07-01"
      ),
      selectInput(
        "time_frame",
        "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      selectInput(
        "chart_type",
        "Select Chart Type:",
        choices = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),
      checkboxGroupInput(
        "technical_indicators",
        "Overlay Technical Indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages")
      )
    ),
    mainPanel(
      plotOutput("stock_chart", height = "450px"),
      plotOutput("indicator_chart", height = "250px")
    )
  )
)

# ==============================================================================
# Steps 2, 3 & 4: Reactive Server Logic, Indicators & Trading Rules
# ==============================================================================
server <- function(input, output) {

  # Reactive stock data retrieval and time-frame aggregation
  reactive_stock <- reactive({
    req(input$symbol, input$date_range)
    # Fetch extra prior history so 20-day and 50-day MAs are ready in the window
    fetch_start <- as.Date(input$date_range[1]) - 100
    raw_data <- fetch_stock_data(
      toupper(trimws(input$symbol)),
      as.character(fetch_start),
      as.character(input$date_range[2])
    )
    req(!is.null(raw_data), nrow(raw_data) > 0)

    if (input$time_frame == "Weekly") {
      raw_data <- to.weekly(raw_data, indexAt = "lastof", OHLC = TRUE)
    } else if (input$time_frame == "Monthly") {
      raw_data <- to.monthly(raw_data, indexAt = "lastof", OHLC = TRUE)
    }

    # Step 3 & Step 4: Calculate Technical Indicators and Crossover Signals
    close_prices <- Cl(raw_data)
    short_ma <- SMA(close_prices, n = 20)
    long_ma <- SMA(close_prices, n = 50)
    rsi_val <- RSI(close_prices, n = 14)
    macd_obj <- MACD(close_prices, nFast = 12, nSlow = 26, nSig = 9)

    df <- data.frame(
      Date = as.Date(index(raw_data)),
      Open = as.numeric(Op(raw_data)),
      High = as.numeric(Hi(raw_data)),
      Low = as.numeric(Lo(raw_data)),
      Close = as.numeric(close_prices),
      SMA20 = as.numeric(short_ma),
      SMA50 = as.numeric(long_ma),
      RSI = as.numeric(rsi_val),
      MACD = as.numeric(macd_obj[, "macd"]),
      MACD_Signal = as.numeric(macd_obj[, "signal"])
    )

    # Moving Average Crossover Trading Rule (Buy / Sell / Hold)
    df <- df %>%
      mutate(
        Raw_Signal = case_when(
          is.na(SMA20) | is.na(SMA50) ~ "Hold",
          SMA20 > SMA50 ~ "Buy",
          SMA20 < SMA50 ~ "Sell",
          TRUE ~ "Hold"
        ),
        # Label crossover points clearly and mark non-crossover bars as Hold
        Signal = ifelse(
          Raw_Signal != lag(Raw_Signal, default = first(Raw_Signal)) & Raw_Signal != "Hold",
          Raw_Signal,
          "Hold"
        )
      ) %>%
      filter(Date >= as.Date(input$date_range[1]) & Date <= as.Date(input$date_range[2]))

    df
  })

  # Main Stock Price Chart with Chart Types, Moving Averages, and Signal Annotations
  output$stock_chart <- renderPlot({
    df <- reactive_stock()
    req(nrow(df) > 0)

    p <- ggplot(df, aes(x = Date))

    # Step 2: Chart Type Selection (Line, Area, Candlestick)
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Area") {
      p <- p +
        geom_area(aes(y = Close), fill = "steelblue", alpha = 0.25) +
        geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Candlestick") {
      df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
      p <- ggplot(df, aes(x = Date)) +
        geom_linerange(aes(ymin = Low, ymax = High, color = Direction), linewidth = 0.6) +
        geom_rect(
          aes(
            xmin = Date - 0.35,
            xmax = Date + 0.35,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          )
        ) +
        scale_fill_manual(values = c("Up" = "#2e7d32", "Down" = "#c62828"))
    }

    # Step 3: Overlay Moving Averages when toggled on
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA20, color = "SMA 20"), linewidth = 0.9, na.rm = TRUE) +
        geom_line(aes(y = SMA50, color = "SMA 50"), linewidth = 0.9, na.rm = TRUE)
    }

    # Step 4: Annotate Buy / Sell Signals on the Chart
    signal_points <- df %>% filter(Signal %in% c("Buy", "Sell"))
    if (nrow(signal_points) > 0) {
      p <- p +
        geom_point(
          data = signal_points,
          aes(x = Date, y = Close, shape = Signal),
          size = 3.5,
          color = "blue"
        ) +
        geom_text(
          data = signal_points,
          aes(x = Date, y = Close, label = Signal),
          vjust = -1.1,
          fontface = "bold",
          color = "blue"
        )
    }

    p +
      labs(
        title = paste(toupper(input$symbol), "-", input$time_frame, input$chart_type, "Chart"),
        x = "Date",
        y = "Price (USD)",
        color = "Legend"
      ) +
      theme_minimal()
  })

  # Secondary Technical Indicator Panel (RSI and/or MACD when toggled on)
  output$indicator_chart <- renderPlot({
    df <- reactive_stock()
    req(nrow(df) > 0)

    show_rsi <- "RSI" %in% input$technical_indicators
    show_macd <- "MACD" %in% input$technical_indicators

    if (!show_rsi && !show_macd) {
      return(NULL)
    }

    if (show_rsi && !show_macd) {
      ggplot(df, aes(x = Date, y = RSI)) +
        geom_line(color = "#1565c0", linewidth = 0.9, na.rm = TRUE) +
        geom_hline(yintercept = 70, linetype = "dashed", color = "red") +
        geom_hline(yintercept = 30, linetype = "dashed", color = "darkgreen") +
        labs(title = "Relative Strength Index (RSI 14)", x = "Date", y = "RSI") +
        theme_minimal()
    } else if (show_macd && !show_rsi) {
      ggplot(df, aes(x = Date)) +
        geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.9, na.rm = TRUE) +
        geom_line(aes(y = MACD_Signal, color = "Signal Line"), linewidth = 0.9, na.rm = TRUE) +
        geom_hline(yintercept = 0, linetype = "dotted") +
        labs(title = "MACD (12, 26, 9)", x = "Date", y = "MACD", color = "Series") +
        theme_minimal()
    } else {
      # Display both RSI and MACD normalized/faceted cleanly when both are checked
      df_long <- rbind(
        data.frame(Date = df$Date, Indicator = "RSI (14)", Value = df$RSI, Secondary = NA),
        data.frame(Date = df$Date, Indicator = "MACD (12, 26, 9)", Value = df$MACD, Secondary = df$MACD_Signal)
      )
      ggplot(df_long, aes(x = Date)) +
        geom_line(aes(y = Value, color = "Primary"), linewidth = 0.85, na.rm = TRUE) +
        geom_line(aes(y = Secondary, color = "Signal"), linewidth = 0.85, na.rm = TRUE) +
        facet_wrap(~Indicator, scales = "free_y", ncol = 1) +
        labs(title = "Technical Indicators (RSI & MACD)", x = "Date", y = "Value", color = "Line") +
        theme_minimal()
    }
  })
}

# ==============================================================================
# Run the Shiny Application
# ==============================================================================
shinyApp(ui = ui, server = server)

# BDA400 - Assignment 6
# Technical Analysis Using R - Visualization Phase
# Student: Sandra Noureddine

# SECTION 1: Libraries and custom indicator functions

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

source("sma.R")
source("ema.R")
source("macd.R")
source("rsi.R")
source("crossover.R")

# Align SMA results with the original observation dates

aligned_sma <- function(prices, period) {
  if (length(prices) < period) {
    return(rep(NA_real_, length(prices)))
  }
  
  c(rep(NA_real_, period - 1), sma(prices, period))
}

# SECTION 2: Dashboard user interface

ui <- fluidPage(
  
  titlePanel("Stock Portfolio Analysis Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "stock", "Select Stock:",
        choices = c(
          "Apple (AAPL)" = "AAPL",
          "Microsoft (MSFT)" = "MSFT",
          "Amazon (AMZN)" = "AMZN"
        )
      ),
      
      dateRangeInput(
        "date_range", "Select Date Range:",
        start = "2025-01-01",
        end = "2025-12-31"
      ),
      
      selectInput(
        "time_frame", "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly")
      ),
      
      selectInput(
        "chart_type", "Select Chart Type:",
        choices = c("Line", "Candlestick", "Area")
      ),
      
      hr(),
      
      h4("Technical Indicators"),
      
      checkboxGroupInput(
        "indicators", "Display Indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages", "RSI", "MACD")
      ),
      
      numericInput(
        "short_period", "Short MA Period:",
        value = 20, min = 2, max = 200, step = 1
      ),
      
      numericInput(
        "long_period", "Long MA Period:",
        value = 50, min = 3, max = 250, step = 1
      ),
      
      numericInput(
        "rsi_period", "RSI Period:",
        value = 14, min = 2, max = 100, step = 1
      ),
      
      hr(),
      
      h4("Trading Rules"),
      
      checkboxInput(
        "show_signals", "Show Buy/Sell Signals", TRUE
      ),
      
      checkboxInput(
        "show_hold", "Also Label Hold Signals", FALSE
      ),
      
      helpText(
        "Buy: short MA crosses above long MA.",
        "Sell: short MA crosses below long MA.",
        "Hold: no crossover."
      )
    ),
    
    mainPanel(
      
      h4("Portfolio Visualization"),
      
      uiOutput("chart_container"),
      
      textOutput("data_summary"),
      
      hr(),
      
      h4("Trading Signal Summary"),
      
      tableOutput("signal_summary"),
      
      textOutput("indicator_note"),
      
      helpText(
        "Historical analysis for educational purposes."
      )
    )
  )
)

# SECTION 3: Server logic and data retrieval

server <- function(input, output) {
  
  daily_prices <- reactive({
    
    req(input$date_range)
    
    validate(
      need(
        input$date_range[1] <= input$date_range[2],
        "Please select a valid date range."
      )
    )
    
    raw <- tryCatch(
      getSymbols(
        input$stock,
        src = "yahoo",
        from = input$date_range[1],
        to = input$date_range[2] + 1,
        auto.assign = FALSE
      ),
      error = function(e) NULL
    )
    
    validate(
      need(
        !is.null(raw) && NROW(raw) > 0,
        "Unable to retrieve data. Check the dates or internet connection."
      )
    )
    
    df <- data.frame(
      Date = as.Date(zoo::index(raw)),
      Open = as.numeric(Op(raw)),
      High = as.numeric(Hi(raw)),
      Low = as.numeric(Lo(raw)),
      Close = as.numeric(Cl(raw)),
      Volume = as.numeric(Vo(raw))
    )
    
    df <- na.omit(df)
    
    validate(
      need(nrow(df) > 0, "No valid observations.")
    )
    
    df[order(df$Date), ]
  })
  
  # SECTION 4: Daily, weekly and monthly aggregation
  
  stock_prices <- reactive({
    
    df <- daily_prices()
    
    if (input$time_frame != "Daily") {
      
      group <- if (input$time_frame == "Weekly") {
        
        monday <- df$Date -
          ((as.POSIXlt(df$Date)$wday + 6) %% 7)
        
        format(monday, "%Y-%m-%d")
        
      } else {
        
        format(df$Date, "%Y-%m")
      }
      
      df <- do.call(
        rbind,
        lapply(split(df, group), function(x) {
          
          data.frame(
            Date = tail(x$Date, 1),
            Open = x$Open[1],
            High = max(x$High),
            Low = min(x$Low),
            Close = tail(x$Close, 1),
            Volume = sum(x$Volume)
          )
        })
      )
    }
    
    df[order(df$Date), ]
  })
  
  # SECTION 5: Technical indicator calculations
  
  analysis <- reactive({
    
    req(input$short_period,
        input$long_period,
        input$rsi_period)
    
    validate(
      need(
        input$short_period >= 2 &&
          input$long_period > input$short_period &&
          input$rsi_period >= 2 &&
          input$short_period == floor(input$short_period) &&
          input$long_period == floor(input$long_period) &&
          input$rsi_period == floor(input$rsi_period),
        "Use whole-number periods and ensure short MA is smaller than long MA."
      )
    )
    
    df <- stock_prices()
    n <- nrow(df)
    
    df$Short_MA <- aligned_sma(
      df$Close, input$short_period
    )
    
    df$Long_MA <- aligned_sma(
      df$Close, input$long_period
    )
    
    # Relative Strength Index
    
    df$RSI <- if (n > input$rsi_period) {
      rsi(df$Close, input$rsi_period)
    } else {
      rep(NA_real_, n)
    }
    
    # MACD: 12-period EMA, 26-period EMA,
    # and 9-period signal line
    
    df$MACD <- rep(NA_real_, n)
    df$MACD_Signal <- rep(NA_real_, n)
    df$Histogram <- rep(NA_real_, n)
    
    if (n >= 26) {
      
      m <- macd(
        df$Close,
        short_period = 12,
        long_period = 26,
        signal_period = 9
      )
      
      df$MACD <- m$macd_line
      df$MACD_Signal <- m$signal_line
      df$Histogram <- m$histogram
    }
    
    # SECTION 6: Moving average crossover trading rules
    
    df$Signal <- rep("Hold", n)
    
    valid <- which(
      is.finite(df$Short_MA) &
        is.finite(df$Long_MA)
    )
    
    if (length(valid) >= 2) {
      
      crosses <- crossover(
        df$Short_MA[valid],
        df$Long_MA[valid]
      )
      
      df$Signal[valid] <- ifelse(
        crosses == "Up", "Buy",
        ifelse(crosses == "Down", "Sell", "Hold")
      )
    }
    
    df$Direction <- ifelse(
      df$Close >= df$Open, "Up", "Down"
    )
    
    df
  })
  
  # Adjust chart height for enabled indicators
  
  output$chart_container <- renderUI({
    
    height <- 450 +
      210 * sum(c("RSI", "MACD") %in% input$indicators)
    
    plotOutput(
      "stock_chart",
      height = paste0(height, "px")
    )
  })
  
  # SECTION 7: Chart visualization and overlays
  
  output$stock_chart <- renderPlot({
    
    df <- analysis()
    
    price <- df
    
    panel_levels <- c(
      "Stock Price (USD)",
      "RSI (0-100)",
      "MACD (USD)"
    )
    
    price$Panel <- factor(
      "Stock Price (USD)",
      levels = panel_levels
    )
    
    width <- switch(
      input$time_frame,
      "Daily" = 0.35,
      "Weekly" = 2,
      "Monthly" = 8
    )
    
    p <- ggplot()
    
    # Select the required stock chart type
    
    if (input$chart_type == "Line") {
      
      p <- p + geom_line(
        data = price,
        aes(Date, Close, color = "Closing Price"),
        linewidth = 0.7
      )
      
    } else if (input$chart_type == "Area") {
      
      p <- p + geom_area(
        data = price,
        aes(Date, Close),
        fill = "#93C5FD", alpha = 0.6
      ) +
        
        geom_line(
          data = price,
          aes(Date, Close, color = "Closing Price"),
          linewidth = 0.6
        )
      
    } else {
      
      p <- p + geom_linerange(
        data = price,
        aes(
          x = Date,
          ymin = Low,
          ymax = High,
          color = Direction
        )
      ) +
        
        geom_rect(
          data = price,
          aes(
            xmin = Date - width,
            xmax = Date + width,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          )
        )
    }
    
    # Moving average overlays on the price chart
    
    if ("Moving Averages" %in% input$indicators) {
      
      p <- p + geom_line(
        data = price,
        aes(Date, Short_MA, color = "Short MA"),
        linewidth = 0.8,
        na.rm = TRUE
      ) +
        
        geom_line(
          data = price,
          aes(Date, Long_MA, color = "Long MA"),
          linewidth = 0.8,
          na.rm = TRUE
        )
    }
    
    # RSI displayed on its own appropriate scale
    
    if ("RSI" %in% input$indicators) {
      
      rsi_data <- df
      
      rsi_data$Panel <- factor(
        "RSI (0-100)",
        levels = panel_levels
      )
      
      thresholds <- data.frame(
        Panel = factor(
          "RSI (0-100)",
          levels = panel_levels
        ),
        level = c(30, 70)
      )
      
      p <- p + geom_blank(
        data = rsi_data,
        aes(Date, y = 0)
      ) +
        
        geom_blank(
          data = rsi_data,
          aes(Date, y = 100)
        ) +
        
        geom_line(
          data = rsi_data,
          aes(Date, RSI, color = "RSI"),
          linewidth = 0.7,
          na.rm = TRUE
        ) +
        
        geom_hline(
          data = thresholds,
          aes(yintercept = level),
          linetype = "dashed",
          color = "gray50"
        )
    }
    
    # MACD line, signal line and histogram
    
    if ("MACD" %in% input$indicators) {
      
      macd_data <- df
      
      macd_data$Panel <- factor(
        "MACD (USD)",
        levels = panel_levels
      )
      
      p <- p + geom_col(
        data = macd_data,
        aes(Date, Histogram),
        fill = "#94A3B8",
        width = 2 * width,
        na.rm = TRUE
      ) +
        
        geom_line(
          data = macd_data,
          aes(Date, MACD, color = "MACD"),
          linewidth = 0.7,
          na.rm = TRUE
        ) +
        
        geom_line(
          data = macd_data,
          aes(
            Date, MACD_Signal,
            color = "MACD Signal"
          ),
          linewidth = 0.7,
          na.rm = TRUE
        )
    }
    
    # SECTION 8: Trading signal annotations
    
    if (input$show_signals) {
      
      signal_data <- if (input$show_hold) {
        price
      } else {
        subset(price, Signal != "Hold")
      }
      
      p <- p + geom_point(
        data = signal_data,
        aes(Date, Close, color = Signal),
        size = 2.5
      ) +
        
        geom_text(
          data = signal_data,
          aes(
            Date, Close,
            label = Signal,
            color = Signal
          ),
          vjust = -1.2,
          size = 3,
          check_overlap = TRUE
        )
    }
    
    # Independent indicator scales and chart styling
    
    p <- p +
      
      facet_grid(
        rows = vars(Panel),
        scales = "free_y"
      ) +
      
      scale_color_manual(
        values = c(
          "Closing Price" = "#2563EB",
          "Short MA" = "#F59E0B",
          "Long MA" = "#7C3AED",
          "RSI" = "#0891B2",
          "MACD" = "#2563EB",
          "MACD Signal" = "#F97316",
          "Buy" = "#15803D",
          "Sell" = "#DC2626",
          "Hold" = "#64748B",
          "Up" = "#16A34A",
          "Down" = "#DC2626"
        )
      ) +
      
      scale_fill_manual(
        values = c(
          "Up" = "#16A34A",
          "Down" = "#DC2626"
        )
      ) +
      
      labs(
        title = paste(input$stock, "Technical Analysis"),
        subtitle = paste(
          input$time_frame, "|", input$chart_type,
          "| Historical Yahoo Finance Data"
        ),
        x = "Date",
        y = NULL,
        color = "Indicator / Signal",
        fill = "Candle"
      ) +
      
      theme_minimal(base_size = 12) +
      
      theme(
        legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        plot.title = element_text(
          face = "bold",
          color = "#17365D"
        ),
        panel.grid.minor = element_blank()
      )
    
    print(p)
  })
  
  # SECTION 9: Portfolio and signal summaries
  
  output$data_summary <- renderText({
    
    df <- analysis()
    
    paste(
      "Stock:", input$stock,
      "| Time Frame:", input$time_frame,
      "| Observations:", nrow(df),
      "| Source: Yahoo Finance"
    )
  })
  
  output$signal_summary <- renderTable({
    
    df <- analysis()
    
    counts <- table(
      factor(
        df$Signal,
        levels = c("Buy", "Sell", "Hold")
      )
    )
    
    data.frame(
      Signal = names(counts),
      Count = as.integer(counts)
    )
  })
  
  output$indicator_note <- renderText({
    
    df <- analysis()
    
    notes <- c()
    
    if (nrow(df) < input$long_period + 1) {
      
      notes <- c(
        notes,
        "Insufficient observations for full MA crossover analysis. Select a longer date range or shorter periods."
      )
    }
    
    if ("RSI" %in% input$indicators &&
        nrow(df) <= input$rsi_period) {
      
      notes <- c(
        notes,
        "Insufficient observations for RSI."
      )
    }
    
    if ("MACD" %in% input$indicators &&
        nrow(df) < 26) {
      
      notes <- c(
        notes,
        "MACD requires at least 26 observations."
      )
    }
    
    paste(
      "Initial observations without sufficient MA history are classified as Hold.",
      paste(notes, collapse = " ")
    )
  })
}

# SECTION 10: Launch the application

shinyApp(ui, server)
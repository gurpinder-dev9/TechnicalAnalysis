# =============================================================================
# app.R - Stock Portfolio Dashboard (R Shiny)
# BDA400 - Assignment 6: Technical Analysis using R, Visualization Phase
# Author: Gurpinder Singh
#
# What the app does
#   * Step 1: downloads prices from Yahoo Finance (or uses offline demo data)
#             for the symbols in portfolio.txt or any symbol typed in
#   * Step 2: draws candlestick, Heikin-Ashi or line charts for a chosen date
#             range and time frame (Daily, Weekly, Monthly)
#   * Step 3: adds Moving Averages, Bollinger Bands, RSI and MACD (my
#             Assignment 5 functions) as overlays and panels
#   * Step 4: applies a trading rule to give every bar a Buy / Sell / Hold
#             signal, marks the changes with triangles and tests the rule with
#             a simple long-only backtest (trade list, win rate, return)
#   * Compare tab: every stock of the portfolio, rebased to 100
#
# How to run
#   Open app.R in RStudio and click "Run App" (or shiny::runApp("app.R")).
#   Missing packages (shiny, ggplot2, quantmod) are installed on the first run.
#   Choose "Yahoo Finance" (internet needed) or "Demo data (offline)".
# =============================================================================


# =============================================================================
# STEP 1: DATA COLLECTION AND SETUP
# =============================================================================
need <- c("shiny", "ggplot2", "quantmod")
absent <- need[!need %in% rownames(installed.packages())]
if (length(absent) > 0) install.packages(absent)
suppressPackageStartupMessages(invisible(lapply(need, library, character.only = TRUE)))

# ---- indicator functions (Assignment 5, base R) ------------------------------
sma <- function(data, period) {
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  means <- as.numeric(stats::filter(data, rep(1 / period, period), sides = 1))
  means[period:length(data)]
}

ema <- function(data, period) {
  alpha <- 2 / (period + 1)
  Reduce(function(previous, price) alpha * price + (1 - alpha) * previous,
         data[-1], accumulate = TRUE, data[1])
}

stdev <- function(data) sqrt(mean((data - mean(data))^2))

macd <- function(data, short_period, long_period, signal_period) {
  line <- ema(data, short_period) - ema(data, long_period)
  signal <- ema(line, signal_period)
  list(macd_line = line, signal_line = signal, histogram = line - signal)
}

rsi <- function(data, period) {
  n <- length(data)
  if (n < period + 1) return(rep(NA_real_, n))
  change <- diff(data)
  up <- pmax(change, 0); down <- pmax(-change, 0)
  wilder <- function(moves) Reduce(function(avg, m) (avg * (period - 1) + m) / period,
                                   moves[period:length(moves)], accumulate = TRUE,
                                   mean(moves[1:period]))[-1]
  g <- wilder(up); l <- wilder(down)
  c(rep(NA_real_, period),
    ifelse(g == 0 & l == 0, 50, ifelse(l == 0, 100, 100 - 100 / (1 + g / l))))
}

# sma() is shorter than its input; these helpers line the results up with the dates
front_pad <- function(x, total) c(rep(NA_real_, total - length(x)), x)

moving_avg <- function(x, period, type = "SMA") {
  if (length(x) < period) return(rep(NA_real_, length(x)))
  if (type == "EMA") { out <- ema(x, period); out[seq_len(period - 1)] <- NA_real_; out }
  else front_pad(sma(x, period), length(x))
}

band_sd <- function(x, period) {
  if (length(x) < period) return(rep(NA_real_, length(x)))
  front_pad(vapply(seq_len(length(x) - period + 1),
                   function(i) stdev(x[i:(i + period - 1)]), numeric(1)), length(x))
}

# ---- data sources -------------------------------------------------------------
YEARS_BACK <- 8

watchlist <- local({
  fallback <- c("NVDA", "JPM", "KO", "NFLX", "DIS")
  if (!file.exists("portfolio.txt")) return(fallback)
  s <- toupper(trimws(readLines("portfolio.txt", warn = FALSE)))
  s <- s[nzchar(s) & substr(s, 1, 1) != "#"]
  if (length(s) > 0) unique(s) else fallback
})

yahoo_prices <- function(symbol, from, to) {
  xt <- tryCatch(suppressWarnings(getSymbols(symbol, src = "yahoo", from = from, to = to, auto.assign = FALSE)),
                 error = function(e) stop("Yahoo Finance gave no data for '", symbol, "' (", conditionMessage(e),
                                          "). Check the symbol and the internet connection, or choose ",
                                          "'Demo data (offline)'.", call. = FALSE))
  out <- data.frame(Date = as.Date(index(xt)), Open = as.numeric(Op(xt)), High = as.numeric(Hi(xt)),
                    Low = as.numeric(Lo(xt)), Close = as.numeric(Cl(xt)))
  out[complete.cases(out), ]
}

demo_prices <- function(symbol, from, to) {      # synthetic, identical on every run
  days <- seq(as.Date(from), as.Date(to), by = "day")
  days <- days[!format(days, "%u") %in% c("6", "7")]
  seed <- sum(utf8ToInt(symbol) * rev(seq_along(utf8ToInt(symbol)))) + 29
  set.seed(seed); n <- length(days)
  wave <- cos(seq(0, 9, length.out = n)) * 0.0009
  close <- (50 + seed %% 170) * exp(cumsum(rnorm(n, 0.00025, 0.015) + wave))
  open <- c(close[1], close[-n]) * exp(rnorm(n, 0, 0.004))
  data.frame(Date = days, Open = open,
             High = pmax(open, close) * (1 + abs(rnorm(n, 0, 0.007))),
             Low = pmin(open, close) * (1 - abs(rnorm(n, 0, 0.007))), Close = close)
}

# Weekly (Monday start) or monthly bars built from daily bars
resample <- function(df, frame) {
  if (frame == "Daily") return(df)
  key <- if (frame == "Weekly") format(df$Date - (as.integer(format(df$Date, "%u")) - 1)) else format(df$Date, "%Y-%m")
  groups <- split(df, factor(key, levels = unique(key)))
  out <- do.call(rbind, lapply(groups, function(g)
    data.frame(Date = g$Date[nrow(g)], Open = g$Open[1], High = max(g$High),
               Low = min(g$Low), Close = g$Close[nrow(g)])))
  rownames(out) <- NULL
  out
}

# Heikin-Ashi bars smooth the candles: each bar uses the average of the previous bar
heikin_ashi <- function(df) {
  ha_close <- (df$Open + df$High + df$Low + df$Close) / 4
  ha_open <- numeric(nrow(df)); ha_open[1] <- (df$Open[1] + df$Close[1]) / 2
  for (i in seq_len(nrow(df))[-1]) ha_open[i] <- (ha_open[i - 1] + ha_close[i - 1]) / 2
  data.frame(Date = df$Date, Open = ha_open, Close = ha_close,
             High = pmax(df$High, ha_open, ha_close), Low = pmin(df$Low, ha_open, ha_close))
}


# =============================================================================
# STEP 4 (helpers): TRADING RULES, SIGNALS AND A SIMPLE BACKTEST
# =============================================================================
RULES <- c("Price vs long MA (with a confirmation band)",
           "Bollinger bounce",
           "MACD histogram turns")

# Turn "events" into a signal that stays Buy or Sell until the opposite event
hold_state <- function(buy_event, sell_event) {
  buy_event[is.na(buy_event)] <- FALSE; sell_event[is.na(sell_event)] <- FALSE
  state <- "Hold"; out <- character(length(buy_event))
  for (i in seq_along(out)) {
    if (buy_event[i]) state <- "Buy" else if (sell_event[i]) state <- "Sell"
    out[i] <- state
  }
  out
}

previous <- function(x) c(NA, x[-length(x)])

rule_signal <- function(df, rule, p) {
  if (rule == RULES[1]) {
    ma <- moving_avg(df$Close, p$ma_long, p$ma_type); band <- p$band / 100
    return(hold_state(df$Close > ma * (1 + band), df$Close < ma * (1 - band)))
  }
  if (rule == RULES[2]) {
    mid <- moving_avg(df$Close, p$bb_period, "SMA"); sd <- band_sd(df$Close, p$bb_period)
    up <- mid + p$bb_width * sd; lo <- mid - p$bb_width * sd
    # Buy when the close climbs back inside the lower band, Sell when it drops back inside the upper band
    return(hold_state(previous(df$Close) < previous(lo) & df$Close >= lo,
                      previous(df$Close) > previous(up) & df$Close <= up))
  }
  h <- macd(df$Close, p$macd_fast, p$macd_slow, p$macd_signal)$histogram
  h[seq_len(min(p$macd_slow, length(h)))] <- NA                   # ignore the EMA warm-up
  hold_state(h > 0 & previous(h) <= 0, h < 0 & previous(h) >= 0)
}

# TRUE on the bars where the signal changes to Buy or Sell
signal_changes <- function(sig) sig != c("Hold", sig[-length(sig)]) & sig != "Hold"

# Long-only backtest: buy at the close of a Buy change, sell at the close of the next Sell change
run_backtest <- function(df) {
  trades <- list(); entry <- NA
  for (i in which(df$Change)) {
    if (df$Signal[i] == "Buy" && is.na(entry)) entry <- i
    if (df$Signal[i] == "Sell" && !is.na(entry)) {
      trades[[length(trades) + 1]] <- c(entry, i, 0); entry <- NA
    }
  }
  if (!is.na(entry)) trades[[length(trades) + 1]] <- c(entry, nrow(df), 1)   # still open at the end
  if (length(trades) == 0) return(data.frame())
  do.call(rbind, lapply(trades, function(t) data.frame(
    Entry_date = df$Date[t[1]], Exit_date = df$Date[t[2]], Entry_price = df$Close[t[1]],
    Exit_price = df$Close[t[2]], Return_pct = 100 * (df$Close[t[2]] / df$Close[t[1]] - 1),
    Status = if (t[3] == 1) "Open" else "Closed")))
}


# =============================================================================
# STEP 2: SHINY SKELETON - USER INTERFACE
# =============================================================================
INDICATORS <- c("Moving Averages", "Bollinger Bands", "RSI", "MACD")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background:#0f172a; color:#e2e8f0; }
    h2,h3,h4 { color:#f8fafc; }
    .panel-dark { background:#1e293b; border:1px solid #334155; border-radius:8px; padding:14px; margin-bottom:12px; }
    .form-control, .selectize-input { background:#0f172a !important; color:#e2e8f0 !important; border-color:#475569 !important; }
    .selectize-dropdown { background:#1e293b; color:#e2e8f0; }
    label { color:#cbd5e1; font-weight:500; }
    .radio, .checkbox { margin:3px 0; }
    .nav-tabs > li > a { color:#94a3b8; } .nav-tabs > li.active > a { background:#1e293b !important; color:#f8fafc !important; border-color:#334155 !important; }
    .kpis { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:10px; }
    .kpi { flex:1; min-width:120px; background:#1e293b; border-left:4px solid #38bdf8; border-radius:6px; padding:8px 12px; }
    .kpi small { color:#94a3b8; text-transform:uppercase; letter-spacing:.05em; } .kpi div { font-size:20px; font-weight:700; }
    .buy { color:#4ade80; } .sell { color:#f87171; } .muted { color:#94a3b8; }
    table { color:#e2e8f0; } .table-striped > tbody > tr:nth-of-type(odd) { background:#172033; } .table > thead > tr > th { border-color:#334155; }
    hr { border-color:#334155; }
  "))),
  titlePanel("Stock Portfolio Dashboard"),
  fluidRow(
    # -------------------------------------------------------------- left: controls
    column(3,
      div(class = "panel-dark",
        h4("Watchlist"),
        radioButtons("watch", NULL, watchlist, selected = watchlist[1]),
        textInput("custom", "Or type another symbol", placeholder = "e.g. MSFT"),
        selectInput("source", "Data source", c("Yahoo Finance", "Demo data (offline)"))),
      div(class = "panel-dark",
        h4("Period"),
        # ---- the two required interactive widgets ----
        dateRangeInput("date_range", "Select Date Range:", start = Sys.Date() - 730, end = Sys.Date()),
        selectInput("time_frame", "Select Time Frame:", c("Daily", "Weekly", "Monthly")),
        selectInput("chart_type", "Chart type", c("Candlestick", "Heikin-Ashi", "Line"))),
      div(class = "panel-dark",
        h4("Indicators"),
        checkboxGroupInput("indicators", NULL, INDICATORS, selected = c("Moving Averages", "RSI")),
        conditionalPanel("input.indicators.indexOf('Moving Averages') > -1 || input.rule == 'Price vs long MA (with a confirmation band)'",
          selectInput("ma_type", "Moving average type", c("SMA", "EMA")),
          fluidRow(column(6, numericInput("ma_short", "Short MA", 20, min = 2, max = 200)),
                   column(6, numericInput("ma_long", "Long MA", 50, min = 3, max = 400)))),
        conditionalPanel("input.indicators.indexOf('Bollinger Bands') > -1 || input.rule == 'Bollinger bounce'",
          fluidRow(column(6, numericInput("bb_period", "Band days", 20, min = 3, max = 200)),
                   column(6, numericInput("bb_width", "Std devs", 2, min = 0.5, max = 4, step = 0.5)))),
        conditionalPanel("input.indicators.indexOf('RSI') > -1",
          fluidRow(column(4, numericInput("rsi_period", "RSI days", 14, min = 2, max = 100)),
                   column(4, numericInput("rsi_low", "Low", 30, min = 1, max = 49)),
                   column(4, numericInput("rsi_high", "High", 70, min = 51, max = 99)))),
        conditionalPanel("input.indicators.indexOf('MACD') > -1 || input.rule == 'MACD histogram turns'",
          fluidRow(column(4, numericInput("macd_fast", "Fast", 12, min = 2, max = 100)),
                   column(4, numericInput("macd_slow", "Slow", 26, min = 3, max = 200)),
                   column(4, numericInput("macd_signal", "Signal", 9, min = 2, max = 100))))),
      div(class = "panel-dark",
        h4("Trading rule"),
        selectInput("rule", NULL, RULES),
        conditionalPanel("input.rule == 'Price vs long MA (with a confirmation band)'",
          numericInput("band", "Confirmation band (% around the long MA)", 1, min = 0, max = 10, step = 0.5)),
        checkboxInput("show_marks", "Show Buy / Sell triangles", TRUE))
    ),
    # ----------------------------------------------------------------- right: output
    column(9,
      uiOutput("kpis"),
      tabsetPanel(
        tabPanel("Chart", br(), plotOutput("chart", height = "auto")),
        tabPanel("Trades", br(), uiOutput("trade_summary"), br(), tableOutput("trade_table"),
                 downloadButton("download_trades", "Download trades (CSV)")),
        tabPanel("Compare", br(),
                 p(class = "muted", "All watchlist stocks over the selected date range, rebased to 100 at the start."),
                 actionButton("run_compare", "Load all watchlist stocks", class = "btn-info"), br(), br(),
                 plotOutput("compare_chart", height = "340px"), br(), tableOutput("compare_table")),
        tabPanel("Data", br(), p(class = "muted", "The 60 most recent bars with their indicators."), tableOutput("data_table")),
        tabPanel("About", br(),
                 p("Prices come from Yahoo Finance through quantmod, or from synthetic demo data."),
                 p("Moving averages, Bollinger Bands, RSI and MACD use the base-R functions written for Assignment 5."),
                 p("Each bar gets a Buy, Sell or Hold signal from the chosen rule. The backtest buys at the close of a Buy change and sells at the close of the next Sell change (long only, no costs)."),
                 p(strong("For learning only. This is not investment advice."))))
    )
  )
)


# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  store <- new.env()

  get_prices <- function(sym, source) {
    key <- paste(source, sym)
    if (is.null(store[[key]])) {
      to <- Sys.Date(); from <- seq(to, by = paste0("-", YEARS_BACK, " years"), length.out = 2)[2]
      df <- if (source == "Yahoo Finance") yahoo_prices(sym, from, to) else demo_prices(sym, from, to)
      if (nrow(df) < 5) stop("Not enough price data came back for ", sym, ".", call. = FALSE)
      store[[key]] <- df
    }
    store[[key]]
  }

  symbol <- reactive({
    typed <- toupper(trimws(input$custom))
    if (nzchar(typed)) typed else input$watch
  })

  # ---- Step 1 --------------------------------------------------------------------
  prices <- reactive({
    df <- tryCatch(withProgress(message = paste("Loading", symbol()), value = 0.5, get_prices(symbol(), input$source)),
                   error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 12); NULL })
    validate(need(!is.null(df), "No data. Read the message, or choose 'Demo data (offline)'."))
    df
  })

  # ---- Step 2 --------------------------------------------------------------------
  bars <- reactive({
    validate(need(input$date_range[1] < input$date_range[2], "The start date must be before the end date."))
    df <- prices(); df <- df[df$Date >= input$date_range[1] & df$Date <= input$date_range[2], ]
    validate(need(nrow(df) >= 5, "Fewer than 5 trading days in this range. Widen the date range."))
    resample(df, input$time_frame)
  })

  params <- reactive(list(
    ma_type = input$ma_type, ma_short = input$ma_short, ma_long = input$ma_long, band = input$band,
    bb_period = input$bb_period, bb_width = input$bb_width,
    rsi_period = input$rsi_period, rsi_low = input$rsi_low, rsi_high = input$rsi_high,
    macd_fast = input$macd_fast, macd_slow = input$macd_slow, macd_signal = input$macd_signal))

  # ---- Steps 3 and 4 -------------------------------------------------------------------
  analysed <- reactive({
    df <- bars(); p <- params()
    validate(need(p$ma_short < p$ma_long, "The short MA must be smaller than the long MA."),
             need(p$macd_fast < p$macd_slow, "MACD fast must be smaller than MACD slow."),
             need(p$rsi_low < p$rsi_high, "The RSI low level must be below the high level."))
    df$MA_short <- moving_avg(df$Close, p$ma_short, p$ma_type)
    df$MA_long  <- moving_avg(df$Close, p$ma_long, p$ma_type)
    mid <- moving_avg(df$Close, p$bb_period, "SMA"); sd <- band_sd(df$Close, p$bb_period)
    df$BB_mid <- mid; df$BB_up <- mid + p$bb_width * sd; df$BB_low <- mid - p$bb_width * sd
    df$RSI <- rsi(df$Close, p$rsi_period)
    m <- macd(df$Close, p$macd_fast, p$macd_slow, p$macd_signal)
    df$MACD <- m$macd_line; df$MACD_sig <- m$signal_line; df$MACD_hist <- m$histogram
    df$Signal <- rule_signal(df, input$rule, p)
    df$Change <- signal_changes(df$Signal)
    df
  })

  trades <- reactive(run_backtest(analysed()))

  # ---- KPI tiles -----------------------------------------------------------------------
  output$kpis <- renderUI({
    d <- analysed(); n <- nrow(d); move <- if (n > 1) 100 * (d$Close[n] / d$Close[n - 1] - 1) else 0
    kpi <- function(lab, val, cls = "") div(class = "kpi", tags$small(lab), div(class = cls, val))
    div(class = "kpis",
        kpi("Symbol", symbol()), kpi("Last close", sprintf("$%.2f", d$Close[n])),
        kpi("Last bar", sprintf("%+.2f%%", move), if (move >= 0) "buy" else "sell"),
        kpi("Range high", sprintf("$%.2f", max(d$High))), kpi("Range low", sprintf("$%.2f", min(d$Low))),
        kpi("Signal now", d$Signal[n], switch(d$Signal[n], Buy = "buy", Sell = "sell", "muted")))
  })

  # ---- chart panels ----------------------------------------------------------------------
  half <- function() switch(input$time_frame, Daily = 0.35, Weekly = 2, Monthly = 9)
  dollars <- function(v) paste0("$", format(v, big.mark = ",", trim = TRUE))
  dark <- function(base = 13) theme_minimal(base_size = base) +
    theme(plot.background = element_rect(fill = "#0f172a", colour = NA), panel.background = element_rect(fill = "#0f172a", colour = NA),
          panel.grid = element_line(colour = "#1e293b"), text = element_text(colour = "#e2e8f0"),
          axis.text = element_text(colour = "#94a3b8"), legend.text = element_text(colour = "#e2e8f0"),
          plot.margin = margin(8, 30, 8, 8))

  price_panel <- function(d) {
    shown <- if (input$chart_type == "Heikin-Ashi") heikin_ashi(d) else d
    w <- half(); rise <- shown$Close >= shown$Open; col <- ifelse(rise, "#4ade80", "#f87171")
    g <- ggplot(shown, aes(Date))
    if (input$chart_type == "Line") {
      g <- g + geom_line(aes(y = Close), colour = "#e2e8f0", linewidth = 0.8)
    } else {
      g <- g + geom_segment(aes(xend = Date, y = Low, yend = High), colour = col) +
        geom_rect(aes(xmin = Date - w, xmax = Date + w, ymin = pmin(Open, Close), ymax = pmax(Open, Close)), fill = col)
    }
    keys <- character(0)
    if ("Moving Averages" %in% input$indicators) {
      g <- g + geom_line(data = d, aes(y = MA_short, colour = "Short MA"), na.rm = TRUE, linewidth = 0.8) +
               geom_line(data = d, aes(y = MA_long, colour = "Long MA"), na.rm = TRUE, linewidth = 0.8)
      keys <- c(keys, "Short MA", "Long MA")
    }
    if ("Bollinger Bands" %in% input$indicators) {
      g <- g + geom_ribbon(data = d, aes(ymin = BB_low, ymax = BB_up), fill = "#a78bfa", alpha = 0.15, na.rm = TRUE) +
               geom_line(data = d, aes(y = BB_up, colour = "Bollinger bands"), na.rm = TRUE, linewidth = 0.4) +
               geom_line(data = d, aes(y = BB_low, colour = "Bollinger bands"), na.rm = TRUE, linewidth = 0.4)
      keys <- c(keys, "Bollinger bands")
    }
    if (isTRUE(input$show_marks)) {
      span <- diff(range(c(d$Low, d$High)))
      buy <- d[d$Change & d$Signal == "Buy", ]; sell <- d[d$Change & d$Signal == "Sell", ]
      if (nrow(buy) > 0) g <- g + geom_point(data = buy, aes(y = Low - 0.04 * span), shape = 24, size = 3.5, fill = "#22c55e", colour = "white") +
        geom_text(data = buy, aes(y = Low - 0.10 * span, label = sprintf("%.2f", Close)), colour = "#4ade80", size = 3)
      if (nrow(sell) > 0) g <- g + geom_point(data = sell, aes(y = High + 0.04 * span), shape = 25, size = 3.5, fill = "#ef4444", colour = "white") +
        geom_text(data = sell, aes(y = High + 0.10 * span, label = sprintf("%.2f", Close)), colour = "#f87171", size = 3)
    }
    g + scale_colour_manual(values = c("Short MA" = "#38bdf8", "Long MA" = "#fbbf24", "Bollinger bands" = "#a78bfa"),
                            breaks = keys, name = NULL) +
      scale_y_continuous(labels = dollars, expand = expansion(mult = 0.14)) +
      labs(title = paste0(symbol(), "  |  ", input$chart_type, ", ", tolower(input$time_frame)),
           subtitle = paste("Rule:", input$rule), x = NULL, y = "Price") +
      dark() + theme(legend.position = "top", plot.title = element_text(face = "bold", colour = "#f8fafc"))
  }

  rsi_panel <- function(d) {
    lo <- input$rsi_low; hi <- input$rsi_high
    ggplot(d, aes(Date, RSI)) +
      geom_hline(yintercept = c(lo, hi), linetype = "dashed", colour = "#64748b") +
      geom_line(colour = "#f472b6", linewidth = 0.8, na.rm = TRUE) +
      scale_y_continuous(limits = c(0, 100), breaks = c(0, lo, 50, hi, 100)) +
      labs(x = NULL, y = paste0("RSI (", input$rsi_period, ")")) + dark()
  }

  macd_panel <- function(d) {
    ggplot(d, aes(Date)) +
      geom_col(aes(y = MACD_hist), width = half() * 2, position = "identity", alpha = 0.6,
               fill = ifelse(d$MACD_hist >= 0, "#22c55e", "#ef4444")) +
      geom_line(aes(y = MACD), colour = "#38bdf8", linewidth = 0.8) +
      geom_line(aes(y = MACD_sig), colour = "#fbbf24", linewidth = 0.8) +
      geom_hline(yintercept = 0, colour = "#64748b") +
      labs(x = NULL, y = "MACD") + dark()
  }

  stack_panels <- function(panels, heights, xlim) {
    panels <- lapply(panels, function(p) p + scale_x_date(date_labels = "%b %Y") + coord_cartesian(xlim = xlim))
    if (length(panels) == 1) return(print(panels[[1]]))
    for (i in seq_len(length(panels) - 1)) panels[[i]] <- panels[[i]] + theme(axis.text.x = element_blank())
    grob <- do.call(rbind, c(lapply(panels, ggplotGrob), list(size = "max")))
    rows <- unique(grob$layout$t[grepl("^panel", grob$layout$name)])
    grob$heights[rows] <- grid::unit(heights, "null")
    grid::grid.newpage(); grid::grid.draw(grob)
  }

  panel_names <- reactive(c("price", if ("RSI" %in% input$indicators) "rsi", if ("MACD" %in% input$indicators) "macd"))

  output$chart <- renderPlot({
    d <- analysed(); k <- panel_names()
    build <- list(price = price_panel, rsi = rsi_panel, macd = macd_panel)
    share <- c(price = 4, rsi = 1.5, macd = 1.7)
    stack_panels(lapply(k, function(x) build[[x]](d)), share[k], range(d$Date))
  }, height = function() 470 + sum(c(rsi = 170, macd = 190)[intersect(c("rsi", "macd"), panel_names())]), res = 96, bg = "#0f172a")

  # ---- Trades tab --------------------------------------------------------------------------
  output$trade_summary <- renderUI({
    t <- trades(); d <- analysed()
    hold_ret <- 100 * (d$Close[nrow(d)] / d$Close[1] - 1)
    if (nrow(t) == 0) return(p(class = "sell", "This rule gave no trades. It may need more bars: widen the date range or use a shorter time frame."))
    total <- 100 * (prod(1 + t$Return_pct / 100) - 1)
    tagList(p(strong("Rule: "), input$rule, " | ", strong("Time frame: "), input$time_frame),
            p(nrow(t), " trade(s) | win rate ", sprintf("%.0f%%", 100 * mean(t$Return_pct > 0)),
              " | compounded return ", span(class = if (total >= 0) "buy" else "sell", sprintf("%+.1f%%", total)),
              " | buy and hold over the whole range ", span(class = if (hold_ret >= 0) "buy" else "sell", sprintf("%+.1f%%", hold_ret))),
            p(class = "muted", "Long only, bought and sold at the close, no costs."))
  })

  output$trade_table <- renderTable({
    t <- trades(); validate(need(nrow(t) > 0, "No trades to show."))
    t$Entry_date <- format(t$Entry_date); t$Exit_date <- format(t$Exit_date)
    t$Entry_price <- sprintf("$%.2f", t$Entry_price); t$Exit_price <- sprintf("$%.2f", t$Exit_price)
    t$Return_pct <- sprintf("%+.2f%%", t$Return_pct); t
  }, striped = TRUE, spacing = "s")

  output$download_trades <- downloadHandler(
    filename = function() paste0(symbol(), "_trades.csv"),
    content = function(file) write.csv(trades(), file, row.names = FALSE))

  # ---- Compare tab ---------------------------------------------------------------------------
  compare_all <- eventReactive(input$run_compare, {
    from <- input$date_range[1]; to <- input$date_range[2]; p <- params()
    parts <- lapply(watchlist, function(sym) {
      df <- tryCatch(get_prices(sym, input$source), error = function(e) NULL)
      if (is.null(df)) return(NULL)
      df <- df[df$Date >= from & df$Date <= to, ]
      if (nrow(df) < 5) return(NULL)
      df$Signal <- rule_signal(df, input$rule, p)
      df$Index <- 100 * df$Close / df$Close[1]
      cbind(Symbol = sym, df)
    })
    parts <- Filter(Negate(is.null), parts)
    validate(need(length(parts) > 0, "No watchlist data could be loaded."))
    do.call(rbind, parts)
  })

  output$compare_chart <- renderPlot({
    ggplot(compare_all(), aes(Date, Index, colour = Symbol)) +
      geom_hline(yintercept = 100, linetype = "dashed", colour = "#64748b") +
      geom_line(linewidth = 0.8) + scale_x_date(date_labels = "%b %Y") + labs(title = "Growth of 100 invested at the start of the range", x = NULL, y = "Index") +
      dark() + theme(legend.position = "top", plot.title = element_text(colour = "#f8fafc"))
  }, bg = "#0f172a")

  output$compare_table <- renderTable({
    a <- compare_all()
    do.call(rbind, lapply(split(a, a$Symbol), function(g) data.frame(
      Symbol = g$Symbol[1], Close = sprintf("$%.2f", g$Close[nrow(g)]),
      Change = sprintf("%+.1f%%", g$Index[nrow(g)] - 100), Signal = g$Signal[nrow(g)])))
  }, striped = TRUE, spacing = "s")

  # ---- Data tab ----------------------------------------------------------------------------------
  output$data_table <- renderTable({
    out <- tail(analysed()[, c("Date", "Open", "High", "Low", "Close", "RSI", "Signal")], 60)
    out$Date <- format(out$Date); out[order(out$Date, decreasing = TRUE), ]
  }, striped = TRUE, spacing = "s", digits = 2)
}

shinyApp(ui, server)

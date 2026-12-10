# =====================================================================
# app.R - Investor dashboard (R Shiny)
# Equity Portfolio Construction, Performance Attribution and Interactive
# Dashboard Development Using R Shiny | Sarthak Sharma | SBUP MBA 2025-27
#
# HISTORICAL SIMULATION: formation 31-Jul-2026, evaluation Aug-Oct 2026.
# All performance and risk figures are CALCULATED HERE from the stored
# prices, weights and simulated holdings (dashboard_data.rds, produced by
# scripts/06_Final_Data_Consolidation.R). Nothing is typed in by hand.
# Run from the project root:  shiny::runApp("app")
# =====================================================================

suppressPackageStartupMessages({
  library(shiny); library(DT); library(plotly); library(xts); library(zoo)
})

data_file <- if (file.exists("dashboard_data.rds")) "dashboard_data.rds" else "app/dashboard_data.rds"
if (!file.exists(data_file)) stop("dashboard_data.rds not found. Run source('scripts/Run_All.R') first.")
D <- readRDS(data_file)

# ---------------------------------------------------------------------
# Metric functions (identical formulas to scripts/00_Functions.R)
# ---------------------------------------------------------------------
TD <- 252; RFD <- D$meta$rf_daily; RFA <- D$meta$rf_annual
cumR  <- function(r) prod(1 + r) - 1
annR  <- function(r) prod(1 + r)^(TD / length(r)) - 1
annSD <- function(r) sd(r) * sqrt(TD)
sharpe <- function(r) { ex <- r - RFD; annR(ex) / (sd(ex) * sqrt(TD)) }
dd_dev <- function(r) sqrt(sum(pmin(r - RFD, 0)^2) / length(r)) * sqrt(TD)
sortino <- function(r) (annR(r) - ((1 + RFD)^TD - 1)) / dd_dev(r)
beta_f <- function(p, b) cov(p - RFD, b - RFD) / var(b - RFD)
alpha_f <- function(p, b) { bt <- beta_f(p, b); (mean(p - RFD) - bt * mean(b - RFD)) * TD }
treynor <- function(p, b) (annR(p) - ((1 + RFD)^TD - 1)) / beta_f(p, b)
te_f <- function(p, b) sd(p - b) * sqrt(TD)
ir_f <- function(p, b) (annR(p) - annR(b)) / te_f(p, b)
m2_f <- function(p, b) ((1 + RFD)^TD - 1) + sharpe(p) * annSD(b)
dd_series <- function(r) { w <- cumprod(1 + r); w / cummax(c(1, w))[-1] - 1 }
mdd <- function(r) -min(dd_series(r))
dd_dur <- function(r) { x <- dd_series(r) < -1e-12; if (!any(x)) 0 else { z <- rle(x); max(z$lengths[z$values]) } }
var_h <- function(r, p) -as.numeric(quantile(r, 1 - p, type = 7))
es_h  <- function(r, p) { q <- quantile(r, 1 - p, type = 7); -mean(r[r <= q]) }
var_g <- function(r, p) -(mean(r) + qnorm(1 - p) * sd(r))
es_g  <- function(r, p) -(mean(r) - sd(r) * dnorm(qnorm(1 - p)) / (1 - p))
var_cf <- function(r, p) {
  z <- qnorm(1 - p); s <- mean((r - mean(r))^3) / sd(r)^3; k <- mean((r - mean(r))^4) / sd(r)^4 - 3
  zc <- z + (z^2 - 1) * s / 6 + (z^3 - 3 * z) * k / 24 - (2 * z^3 - 5 * z) * s^2 / 36
  -(mean(r) + zc * sd(r)) }
pct <- function(x, d = 2) ifelse(is.na(x), "-", sprintf(paste0("%.", d, "f%%"), 100 * x))
inr <- function(x) paste0("INR ", formatC(round(x), format = "d", big.mark = ","))
num <- function(x, d = 2) ifelse(is.na(x), "-", formatC(x, format = "f", digits = d))

# ---------------------------------------------------------------------
# Data prepared from stored objects
# ---------------------------------------------------------------------
ST <- D$stocks; SH <- ST$Short; SEC <- setNames(ST$Sector, SH)
strategies <- colnames(D$W); chosen <- D$meta$chosen
lab <- function(x) gsub("_", " ", x)
nav_all <- do.call(merge, lapply(D$sims, `[[`, "nav")); colnames(nav_all) <- strategies
px <- D$all_prices
eval_days <- index(nav_all)
bench_px <- px[eval_days, "NIFTY50"]
nav_all$NIFTY50 <- D$meta$capital * as.numeric(bench_px) / as.numeric(bench_px[1])
form_date <- as.Date(D$meta$formation); last_date <- as.Date(D$meta$eval[2])
est_r <- (px / stats::lag(px) - 1)[paste0(D$meta$estim[1], "/", D$meta$estim[2])][-1]

gray_pal <- c("#000000", "#555555", "#888888", "#AAAAAA", "#333333", "#777777", "#BBBBBB")
dashes <- c("solid", "dash", "dot", "dashdot", "longdash", "longdashdot", "solid")
lay <- function(p, title = NULL, yt = NULL, xt = NULL) {
  layout(p, title = list(text = title, font = list(size = 14, color = "black")),
         paper_bgcolor = "white", plot_bgcolor = "white", font = list(family = "Times New Roman", color = "black"),
         xaxis = list(title = xt, gridcolor = "#E5E5E5", zeroline = FALSE),
         yaxis = list(title = yt, gridcolor = "#E5E5E5", zerolinecolor = "#999999"),
         legend = list(orientation = "h", y = -0.15), hovermode = "x unified")
}
dt <- function(df, digits = NULL, pageLength = 10) {
  datatable(df, rownames = FALSE, extensions = "Buttons",
            options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"), pageLength = pageLength, scrollX = TRUE),
            class = "compact stripe")
}
source_note <- function(...) tags$p(class = "src", paste0("Source / method: ", ...))

# ---------------------------------------------------------------------
# UI  (shinydashboard layout: sidebar menu + boxes + value boxes)
# ---------------------------------------------------------------------
suppressPackageStartupMessages(library(shinydashboard))
NAVY <- "#1F3864"
css <- paste0("
body, .content-wrapper, .right-side {background:#F4F6F9; font-family:'Times New Roman', serif; color:#000;}
.skin-blue .main-header .logo, .skin-blue .main-header .navbar {background:", NAVY, ";}
.skin-blue .main-header .logo:hover {background:", NAVY, ";}
.skin-blue .main-sidebar {background:#222D3B;} .skin-blue .sidebar-menu>li.active>a {border-left-color:#FFFFFF; background:#2E3E55;}
.box {border-top:3px solid ", NAVY, "; box-shadow:0 1px 2px rgba(0,0,0,.15);} .box-header .box-title {font-weight:bold; font-size:16px;}
.small-box.bg-navy {background:", NAVY, "!important;} .small-box.bg-gray {background:#5A6474!important; color:#fff!important;}
.small-box h3 {font-size:24px; white-space:nowrap;} .small-box p {font-size:13px; text-transform:uppercase; letter-spacing:.4px;}
.src {font-size:11px; color:#444; font-style:italic; margin-top:6px}
.note {border-left:3px solid ", NAVY, "; padding:6px 10px; background:#EEF1F6; font-size:13px; margin-bottom:8px}
.sidebar-form-label {color:#ccc; padding:0 15px; font-size:12px}
")
kpi <- function(id, label, icn = "chart-line", col = "navy", width = 3)
  column(width, div(class = paste0("small-box bg-", col),
    div(class = "inner", h3(textOutput(id, inline = TRUE)), p(label)), div(class = "icon-large", icon(icn))))

ctrl <- function(prefix, strat = TRUE, dates = TRUE, stocks = FALSE, sectors = FALSE) {
  tagList(
    if (strat) selectInput(paste0(prefix, "_strat"), "Portfolio strategy", setNames(strategies, lab(strategies)), selected = chosen),
    if (dates) dateRangeInput(paste0(prefix, "_dates"), "Date range (evaluation period)", start = min(eval_days),
                              end = last_date, min = min(eval_days), max = last_date),
    if (stocks) checkboxGroupInput(paste0(prefix, "_stocks"), "Stocks", choices = setNames(SH, ST$Name), selected = SH),
    if (sectors) checkboxGroupInput(paste0(prefix, "_sectors"), "Sectors", choices = unique(ST$Sector), selected = unique(ST$Sector))
  )
}
bx <- function(title, ..., width = 12, height = NULL) box(title = title, width = width, solidHeader = FALSE, status = "primary", height = height, ...)
ctl_box <- function(...) box(title = "Controls", width = 3, status = "primary", ...)

header <- dashboardHeader(title = "Portfolio Analytics", titleWidth = 260,
  tags$li(class = "dropdown", style = "padding:15px;color:#fff;font-size:13px",
          "Sarthak Sharma | TM2524269 | BITM, Sri Balaji University, Pune"))

sidebar <- dashboardSidebar(width = 260, sidebarMenu(id = "nav",
  menuItem("1 Executive overview", tabName = "t1", icon = icon("gauge")),
  menuItem("2 Stock selection", tabName = "t0", icon = icon("filter")),
  menuItem("3 Fundamental analysis", tabName = "t2", icon = icon("building-columns")),
  menuItem("4 Technical analysis", tabName = "t3", icon = icon("chart-column")),
  menuItem("5 Portfolio construction", tabName = "t4", icon = icon("chart-pie")),
  menuItem("6 Performance", tabName = "t5", icon = icon("chart-line")),
  menuItem("7 Risk analytics", tabName = "t6", icon = icon("shield-halved")),
  menuItem("8 Risk-adjusted", tabName = "t7", icon = icon("scale-balanced")),
  menuItem("9 Tail risk", tabName = "t8", icon = icon("triangle-exclamation")),
  menuItem("10 Attribution", tabName = "t9", icon = icon("layer-group")),
  menuItem("11 Forecasts & scenarios", tabName = "t10", icon = icon("wand-magic-sparkles")),
  menuItem("12 Methodology & data", tabName = "t11", icon = icon("database"))),
  div(style = "padding:12px 15px;color:#bbb;font-size:11px",
      "Historical simulation: formation 31-Jul-2026; evaluation 3-Aug to 30-Oct-2026. Not investment advice."))

body <- dashboardBody(tags$head(tags$style(HTML(css))), tabItems(

  tabItem("t1",
    fluidRow(column(12, uiOutput("ov_mandate"))),
    fluidRow(kpi("k_value", "Portfolio value (30-Oct-2026)", "indian-rupee-sign"), kpi("k_pnl", "Profit / loss", "money-bill-trend-up", "gray"),
             kpi("k_cum", "Portfolio return", "percent", "navy", 2), kpi("k_bench", "NIFTY 50 return", "chart-area", "gray", 2),
             kpi("k_active", "Active return", "arrow-up-right-dots", "navy", 2)),
    fluidRow(box(title = "Growth of INR 20 lakh", width = 8, status = "primary",
                 selectInput("ov_strat", "Strategy", setNames(strategies, lab(strategies)), selected = chosen, width = "260px"),
                 plotlyOutput("ov_growth", height = 340)),
             box(title = "Investor commentary", width = 4, status = "primary", uiOutput("ov_comment"))),
    source_note("simulated NAV from integer-share purchases at the technical entry dates, 0.15% one-way costs, cash at T-bill rate; NIFTY 50 price index rebased to INR 20 lakh at the formation close.")),

  tabItem("t0",
    fluidRow(column(12, div(class = "note", HTML("<b>How the five stocks were chosen.</b> (1) Macro review at 31-Jul-2026; (2) ten sectors scored; (3) a 19-company NIFTY 50 universe screened on EPS growth, ROE, leverage and P/E relative to sector; (4) five candidates from five sectors researched in depth with a weighted scorecard and intrinsic valuation; (5) value test (margin of safety >= 15%) reported honestly; (6) technical rule decides entry timing.")))),
    fluidRow(bx("Selection steps", plotlyOutput("sel_funnel", height = 300), width = 5),
             bx("Sector screening scores (weighted, 1-5)", plotlyOutput("sel_sector", height = 300), width = 7)),
    fluidRow(bx("Screen score of all 19 companies (selected names highlighted)", plotlyOutput("sel_univ", height = 380))),
    fluidRow(bx("Why each company was selected - and what argues against it", DTOutput("sel_why"))),
    source_note("Screener.in consolidated statements (company filings, FY22-FY26), NSE close 31-Jul-2026; scripts/09.")),

  tabItem("t2",
    fluidRow(ctl_box(selectInput("fu_stock", "Company", setNames(SH, ST$Name)),
                     checkboxGroupInput("fu_sectors", "Universe sectors", choices = sort(unique(D$fund$universe$Sector)),
                                        selected = sort(unique(D$fund$universe$Sector))),
                     div(class = "note", "Value test: base-case margin of safety >= 15% = PASS; 0-15% = MARGINAL; negative = FAIL. Failures are disclosed, not hidden.")),
             column(9, bx("Selection ranking (weighted scorecard, 1-5 scale)", DTOutput("fu_rank")),
                    fluidRow(bx("Valuation range vs price at formation", plotlyOutput("fu_val", height = 300), width = 6),
                             bx("Company profile", uiOutput("fu_profile"), width = 6)))),
    fluidRow(bx("Scorecard detail - selected company", DTOutput("fu_score"))),
    fluidRow(bx("Key financial metrics (FY2026; growth FY2022-26)", DTOutput("fu_ratios"))),
    fluidRow(bx("Screening universe and peer multiples at 31-Jul-2026", DTOutput("fu_univ"))),
    source_note("Screener.in consolidated statements (company filings), results published 18-Apr to 23-May-2026; prices = NSE close 31-Jul-2026 (Yahoo Finance).")),

  tabItem("t3",
    fluidRow(ctl_box(selectInput("ta_stock", "Stock", setNames(SH, ST$Name)),
                     dateRangeInput("ta_dates", "Chart window", start = form_date - 240, end = last_date,
                                    min = min(index(D$indicators[[1]])), max = last_date),
                     checkboxGroupInput("ta_ma", "Overlays", c("SMA20", "SMA50", "SMA200", "EMA20", "Bollinger"),
                                        selected = c("SMA50", "SMA200", "Bollinger")),
                     div(class = "note", HTML("<b>Entry rule</b>: BUY when Close &ge; SMA50, MACD &ge; signal and RSI(14) &le; 70 at a close; execute at the next open; 15-session time stop. Fundamentals decide <i>what</i>; this rule decides <i>when</i>."))),
             column(9, bx("Candlestick chart with indicators and simulated purchase", plotlyOutput("ta_chart", height = 720)))),
    fluidRow(bx("Entry signals and simulated purchases", DTOutput("ta_entry"))),
    source_note("TTR indicators on actual NSE prices; dashed line = formation date; triangle = simulated purchase.")),

  tabItem("t4",
    fluidRow(ctl_box(selectInput("pc_strat", "Highlight strategy", setNames(strategies, lab(strategies)), selected = chosen),
                     div(class = "note", "Constraints: long-only, fully invested, 5%-35% per stock, sector <= 35%. Inputs: daily returns 01-Aug-2024 to 31-Jul-2026 only. Final strategy chosen by a pre-formation hold-out test.")),
             bx("Baseline vs optimised weights", plotlyOutput("pc_weights", height = 300), width = 4),
             bx("Efficient frontier (estimation window)", plotlyOutput("pc_frontier", height = 300), width = 5)),
    fluidRow(bx("Holdings: weights, investment amount and purchases", DTOutput("pc_table"))),
    fluidRow(bx("Expected statistics (ex-ante)", DTOutput("pc_stats"), width = 6), bx("Pre-formation hold-out test", DTOutput("pc_hold"), width = 6)),
    fluidRow(bx("Sensitivity of weights (12/24/36-month windows; alternative limits)", DTOutput("pc_sens"))),
    source_note("quadprog quadratic programming (same model as PortfolioAnalytics + ROI.quadprog); scripts/02A.")),

  tabItem("t5",
    fluidRow(ctl_box(ctrl("pf", stocks = TRUE), radioButtons("pf_freq", "Periodic returns", c("Monthly" = "months", "Weekly" = "weeks"), inline = TRUE)),
             column(9, fluidRow(bx("Growth of INR 20 lakh", plotlyOutput("pf_growth", height = 300), width = 6),
                                bx("Cumulative return - all strategies", plotlyOutput("pf_cum", height = 300), width = 6)),
                    fluidRow(bx("Periodic returns", plotlyOutput("pf_period", height = 280), width = 6),
                             bx("Active performance", plotlyOutput("pf_active", height = 280), width = 6)))),
    fluidRow(bx("Individual stock returns", plotlyOutput("pf_stocks", height = 320), width = 7), bx("Period summary", DTOutput("pf_table"), width = 5)),
    source_note("daily simple returns of simulated NAV; periodic returns compound daily returns.")),

  tabItem("t6",
    fluidRow(ctl_box(ctrl("rk"), radioButtons("rk_corr", "Correlation sample", c("Estimation window (24m)" = "est", "Evaluation period" = "eval"))),
             column(9, fluidRow(kpi("rk_vol", "Annualised volatility", "wave-square", "navy", 4), kpi("rk_beta", "Beta vs NIFTY 50", "b", "gray", 4),
                                kpi("rk_mdd", "Max drawdown / duration", "arrow-trend-down", "navy", 4)),
                    fluidRow(kpi("rk_dd", "Downside deviation", "arrow-down", "gray", 4), kpi("rk_effn", "Effective no. of holdings", "cubes", "navy", 4),
                             kpi("rk_hhi", "Herfindahl index", "chart-simple", "gray", 4)))),
    fluidRow(bx("Drawdown", plotlyOutput("rk_draw", height = 300), width = 6), bx("Correlation matrix", plotlyOutput("rk_heat", height = 300), width = 6)),
    fluidRow(bx("Rolling volatility", plotlyOutput("rk_roll", height = 300), width = 6), bx("Concentration: weight vs risk share", plotlyOutput("rk_rc", height = 300), width = 6)),
    source_note("beta = cov(Rp-Rf, Rb-Rf)/var(Rb-Rf); risk contribution = Euler decomposition with the estimation-window covariance.")),

  tabItem("t7",
    fluidRow(ctl_box(ctrl("ra", strat = FALSE), div(class = "note", "Ratios from about 60 daily observations are statistically weak; read them as descriptions of this window, not forecasts.")),
             bx("Risk-adjusted measures - all strategies vs NIFTY 50", DTOutput("ra_table"), width = 9)),
    fluidRow(bx("Sharpe, Sortino and information ratio", plotlyOutput("ra_plot", height = 330), width = 6), bx("Definitions and units", DTOutput("ra_defs"), width = 6))),

  tabItem("t8",
    fluidRow(ctl_box(selectInput("tr_strat", "Portfolio strategy", setNames(strategies, lab(strategies)), selected = chosen),
                     radioButtons("tr_conf", "Confidence level", c("95%" = 0.95, "99%" = 0.99)),
                     radioButtons("tr_win", "Estimation sample", c("Pre-formation 24 months (recommended)" = "est", "Evaluation period only" = "eval")),
                     numericInput("tr_h", "Horizon (days, square-root-of-time)", 1, min = 1, max = 20)),
             column(9, bx("VaR and Expected Shortfall", DTOutput("tr_table")), bx("Return distribution", plotlyOutput("tr_hist", height = 340)))),
    fluidRow(column(12, div(class = "note", HTML(paste0("<b>Limitations.</b> Historical VaR/ES assume the past sample represents future losses; 99% estimates rest on very few observations; ",
      "the square-root-of-time rule assumes independent returns; Gaussian VaR ignores fat tails, Cornish-Fisher adjusts for skewness and kurtosis. Pre-formation samples apply the final target weights to past returns (a back-cast).")))))),

  tabItem("t9",
    fluidRow(ctl_box(selectInput("at_strat", "Portfolio strategy", setNames(strategies, lab(strategies)), selected = chosen),
                     checkboxGroupInput("at_sectors", "Sectors", choices = unique(ST$Sector), selected = unique(ST$Sector)),
                     div(class = "note", "Brinson-Fachler uses NIFTY 50 sector weights (31-Jul-2026) and NSE sector indices as PROXY sector returns; shown for the final strategy.")),
             bx("Contribution to portfolio return", plotlyOutput("at_bar", height = 300), width = 4),
             bx("Cumulative contribution", plotlyOutput("at_cum", height = 300), width = 5)),
    fluidRow(bx("Stock contribution and reconciliation", DTOutput("at_table"), uiOutput("at_recon"))),
    fluidRow(bx("Brinson-Fachler attribution (sector-index proxies)", DTOutput("at_brinson"), uiOutput("at_bcheck")))),

  tabItem("t10",
    fluidRow(ctl_box(sliderInput("sc_move", "NIFTY 50 move for scenario (%)", -20, 20, -10, step = 1),
                     div(class = "note", "Supplementary analysis, separate from stock selection. Forecasts are model outputs, not predictions.")),
             column(9, fluidRow(kpi("sc_beta", "Portfolio beta (24m)", "b", "navy", 4), kpi("sc_imp", "Estimated value change", "arrows-up-down", "gray", 4),
                                kpi("sc_val", "Scenario portfolio value", "indian-rupee-sign", "navy", 4)),
                    bx("Stock-level scenario impact", DTOutput("sc_table")))),
    fluidRow(bx("EWMA / historical mean - out-of-sample test", DTOutput("fc_ewma"), width = 6), bx("GARCH(1,1)", DTOutput("fc_garch"), width = 6)),
    fluidRow(bx("ARIMA model and accuracy", DTOutput("fc_arima"), width = 6), bx("GARCH 30-day volatility forecast", plotlyOutput("fc_garch_plot", height = 280), width = 6))),

  tabItem("t11",
    fluidRow(bx("Methodology and timeline", uiOutput("me_text"), width = 7),
             bx("Download data", downloadButton("dl_nav", "Daily NAV (CSV)"), br(), br(), downloadButton("dl_w", "Weights and holdings (CSV)"),
                br(), br(), downloadButton("dl_fund", "Scorecard and valuation (CSV)"), width = 5)),
    fluidRow(bx("Data sources", DTOutput("me_src"))))
))

ui <- dashboardPage(header, sidebar, body, skin = "blue", title = "Equity Portfolio Analytics - Sarthak Sharma")

# ---------------------------------------------------------------------
# SERVER
# ---------------------------------------------------------------------
server <- function(input, output, session) {

  ret_range <- function(strat, dates) {
    validate(need(!is.null(dates) && dates[2] > dates[1], "Please choose an end date after the start date."))
    nv <- nav_all[paste0(dates[1] - 7, "/", dates[2])]
    nv <- nv[index(nv) >= max(index(nav_all)[index(nav_all) <= dates[1]])]
    validate(need(NROW(nv) >= 11, "Select a range with at least 10 trading sessions for meaningful statistics."))
    r <- nv / stats::lag(nv) - 1; r <- r[-1]
    list(nav = nv, p = as.numeric(r[, strat]), b = as.numeric(r[, "NIFTY50"]), r = r, dates = index(r))
  }

  # ---- 1 Overview
  ov <- reactive({ ret_range(input$ov_strat, c(min(eval_days), last_date)) })
  output$ov_mandate <- renderUI({
    HTML(paste0("<div class='note'><b>Objective:</b> ", D$meta$objective, ". <b>Initial investment:</b> ", inr(D$meta$capital),
                ". <b>Formation (decision) date:</b> ", format(form_date, "%d-%b-%Y"), ". <b>Performance period:</b> ",
                format(min(eval_days[-1]), "%d-%b-%Y"), " to ", format(last_date, "%d-%b-%Y"), " (first to last NSE session; 31-Oct-2026 was a Saturday). ",
                "<b>Benchmark:</b> ", D$meta$benchmark, ". <b>Final strategy:</b> ", lab(chosen),
                ". <b>Status:</b> historical simulation / backtest.</div>"))
  })
  output$k_value <- renderText(inr(last(ov()$nav[, input$ov_strat])))
  output$k_pnl <- renderText(inr(as.numeric(last(ov()$nav[, input$ov_strat])) - D$meta$capital))
  output$k_cum <- renderText(pct(cumR(ov()$p)))
  output$k_bench <- renderText(pct(cumR(ov()$b)))
  output$k_active <- renderText(pct(cumR(ov()$p) - cumR(ov()$b)))
  output$ov_growth <- renderPlotly({
    nv <- ov()$nav
    plot_ly(x = index(nv)) |>
      add_lines(y = as.numeric(nv[, input$ov_strat]) / 1e5, name = lab(input$ov_strat), line = list(color = "black", width = 3)) |>
      add_lines(y = as.numeric(nv[, "NIFTY50"]) / 1e5, name = "NIFTY 50", line = list(color = "#777777", dash = "dash", width = 2)) |>
      lay("Growth of INR 20 lakh", "INR lakh")
  })
  output$ov_comment <- renderUI({
    o <- ov(); s <- input$ov_strat
    sl <- D$sims[[s]]$sleeve; contrib <- (as.numeric(last(sl)) - as.numeric(first(sl))) / D$meta$capital
    names(contrib) <- SH; best <- names(which.max(contrib)); worst <- names(which.min(contrib))
    act <- cumR(o$p) - cumR(o$b)
    HTML(paste0("<ul>",
      "<li>The ", lab(s), " portfolio returned <b>", pct(cumR(o$p)), "</b> against <b>", pct(cumR(o$b)), "</b> for the NIFTY 50, an active return of <b>",
      pct(act), "</b> (", ifelse(act >= 0, "outperformed", "underperformed"), ").</li>",
      "<li>Largest positive contributor: <b>", best, "</b> (", pct(max(contrib)), " of capital); largest drag: <b>", worst, "</b> (", pct(min(contrib)), ").</li>",
      "<li>Beta over the period was ", num(beta_f(o$p, o$b)), " and maximum drawdown ", pct(mdd(o$p)), " (NIFTY: ", pct(mdd(o$b)), ").</li>",
      "<li>The market fell during the window; a lower-beta mix limited, but did not prevent, losses. Three months is too short to judge a strategy with a horizon of more than three years.</li>",
      "<li>Principal risks: stock-specific shocks (healthcare and autos drove losses), rate and rupee pressure from crude oil, and estimation error in the optimised weights.</li></ul>"))
  })

  # ---- 2 Fundamentals
  output$fu_rank <- renderDT({
    r <- D$fund$ranking; m <- D$fund$mos
    df <- data.frame(Rank = r$Rank, Stock = r$Stock, Score = round(r$Weighted_Score, 2),
                     Price = round(m$Price_Formation[match(r$Stock, m$Stock)], 2),
                     Base_Value = round(m$Intrinsic_Base[match(r$Stock, m$Stock)], 0),
                     Margin_of_Safety = pct(m$MoS_Base[match(r$Stock, m$Stock)], 1),
                     Upside = pct(m$Upside_Base[match(r$Stock, m$Stock)], 1), Value_Test = r$Value_Test, Decision = r$Selection_Decision)
    dt(df)
  })
  output$fu_val <- renderPlotly({
    m <- D$fund$mos
    plot_ly(m, y = ~Stock) |>
      add_segments(x = ~Intrinsic_Conservative, xend = ~Intrinsic_Optimistic, yend = ~Stock, name = "Valuation range (cons.-opt.)",
                   line = list(color = "#AAAAAA", width = 10)) |>
      add_markers(x = ~Intrinsic_Base, name = "Base value", marker = list(color = "black", symbol = "line-ns-open", size = 18)) |>
      add_markers(x = ~Price_Formation, name = "Price 31-Jul-2026", marker = list(color = "black", symbol = "triangle-up", size = 11)) |>
      lay(NULL, NULL, "INR per share")
  })
  output$fu_profile <- renderUI({
    s <- input$fu_stock; q <- D$fund$scorecard[D$fund$scorecard$Stock == s, ]
    a <- D$fund$val_assump[D$fund$val_assump$Stock == s, ]
    HTML(paste0("<b>", ST$Name[ST$Short == s], "</b> (", ST$Ticker[ST$Short == s], ") - ", SEC[s], "<br>",
                "<b>Business:</b> ", q$Actual_Value[q$Criterion == "Business"], "<br><b>Governance/risk:</b> ",
                q$Actual_Value[q$Criterion == "Governance"], "<br><b>Valuation method:</b> ", a$Method[1],
                "<br><b>Cost of equity:</b> ", pct(a$Ke[1]), " (CAPM: 10y G-Sec 6.85% + beta x 6.5% ERP)"))
  })
  output$fu_score <- renderDT({
    q <- D$fund$scorecard[D$fund$scorecard$Stock == input$fu_stock, ]
    dt(data.frame(Criterion = q$Criterion, Weight = pct(q$Weight, 0), Metric = q$Metric, Actual = q$Actual_Value,
                  Rating = q$Rating, Weighted = round(q$Weighted_Score, 2), Rule = q$Scoring_Rule, Period = q$Data_Period,
                  Source = q$Source, Published = q$Publication_Date))
  })
  output$fu_ratios <- renderDT({
    g <- D$fund$growth
    dt(data.frame(Stock = g$Stock, Rev_CAGR = pct(g$Revenue_CAGR_FY22_26, 1), EPS_CAGR = pct(g$EPS_CAGR_FY22_26, 1),
                  ROE = pct(g$ROE_FY26, 1), ROCE = pct(g$ROCE_FY26, 0), ROA = pct(g$ROA_FY26, 2),
                  EBITDA_Margin = pct(g$EBITDA_Margin_FY26, 1), Net_Margin = pct(g$Net_Margin_FY26, 1),
                  Debt_Equity = num(g$Debt_to_Equity_FY26), Int_Cover = num(g$Interest_Coverage_FY26, 1),
                  CFO_PAT = num(g$CFO_to_PAT_4Y), PE = num(D$fund$mos$PE_Formation, 1), PB = num(D$fund$mos$PB_Formation, 2),
                  Div_Yield = pct(D$fund$mos$Dividend_Yield, 2)))
  })
  output$fu_univ <- renderDT({
    u <- D$fund$universe; u <- u[u$Sector %in% input$fu_sectors, ]
    validate(need(nrow(u) > 0, "Select at least one sector."))
    dt(data.frame(Stock = u$Stock, Company = u$Company, Sector = u$Sector, Price = round(u$Price_Formation, 1),
                  PE = num(u$PE, 1), PB = num(u$PB, 2), EV_EBITDA = num(u$EV_EBITDA, 1), EPS_CAGR = pct(u$EPS_CAGR, 1),
                  ROE = pct(u$ROE_FY26, 1), Debt_Equity = num(u$Debt_Equity), Screen_Score = num(u$Screen_Score),
                  Rank_in_Sector = u$Rank_In_Sector, Candidate = ifelse(u$Mandated_Candidate, "Selected", "")), pageLength = 19)
  })

  # ---- 3 Technical
  output$ta_chart <- renderPlotly({
    validate(need(input$ta_dates[2] > input$ta_dates[1], "End date must be after start date."))
    d <- D$indicators[[input$ta_stock]][paste0(input$ta_dates[1], "/", input$ta_dates[2])]
    validate(need(NROW(d) > 5, "Not enough data in the selected window."))
    e <- D$entry[D$entry$Stock == input$ta_stock, ]; x <- index(d)
    p1 <- plot_ly(x = x, type = "candlestick", open = as.numeric(d$Open), high = as.numeric(d$High), low = as.numeric(d$Low),
                  close = as.numeric(d$Close), name = "OHLC", increasing = list(line = list(color = "#444444"), fillcolor = "white"),
                  decreasing = list(line = list(color = "black"), fillcolor = "#555555"))
    ma <- input$ta_ma
    for (k in intersect(c("SMA20", "SMA50", "SMA200", "EMA20"), ma))
      p1 <- add_lines(p1, y = as.numeric(d[, k]), name = k, line = list(color = gray_pal[match(k, c("SMA20", "SMA50", "SMA200", "EMA20")) + 1],
                      dash = dashes[match(k, c("SMA20", "SMA50", "SMA200", "EMA20")) + 1], width = 1.5), inherit = FALSE, x = x)
    if ("Bollinger" %in% ma) {
      p1 <- add_lines(p1, x = x, y = as.numeric(d$BB_Upper), name = "BB upper", line = list(color = "#AAAAAA", width = 1), inherit = FALSE)
      p1 <- add_lines(p1, x = x, y = as.numeric(d$BB_Lower), name = "BB lower", line = list(color = "#AAAAAA", width = 1), inherit = FALSE, fill = "tonexty", fillcolor = "rgba(200,200,200,0.25)")
    }
    p1 <- add_markers(p1, x = as.Date(e$Simulated_Purchase_Date), y = e$Simulated_Purchase_Price, name = "Simulated purchase",
                      marker = list(symbol = "triangle-up", size = 13, color = "black"), inherit = FALSE)
    p2 <- plot_ly(x = x, y = as.numeric(d$RSI14), type = "scatter", mode = "lines", name = "RSI(14)", line = list(color = "black"))
    p3 <- plot_ly(x = x) |> add_bars(y = as.numeric(d$MACD_Hist), name = "MACD hist", marker = list(color = "#BBBBBB")) |>
      add_lines(y = as.numeric(d$MACD), name = "MACD", line = list(color = "black")) |>
      add_lines(y = as.numeric(d$MACD_Signal), name = "Signal", line = list(color = "#666666", dash = "dash"))
    p4 <- plot_ly(x = x) |> add_bars(y = as.numeric(d$Volume) / 1e6, name = "Volume (mn)", marker = list(color = "#999999")) |>
      add_lines(y = as.numeric(d$Vol_SMA20) / 1e6, name = "Vol SMA20", line = list(color = "black"))
    p5 <- plot_ly(x = x, y = as.numeric(d$ATR14), type = "scatter", mode = "lines", name = "ATR(14)", line = list(color = "#333333", dash = "dot"))
    subplot(p1, p2, p3, p4, p5, nrows = 5, shareX = TRUE, heights = c(0.44, 0.14, 0.14, 0.14, 0.14), titleY = TRUE) |>
      lay(paste(ST$Name[ST$Short == input$ta_stock], "- price, indicators and entry")) |>
      layout(xaxis = list(rangeslider = list(visible = FALSE)),
             shapes = list(list(type = "line", x0 = form_date, x1 = form_date, xref = "x", y0 = 0, y1 = 1, yref = "paper",
                                line = list(dash = "dash", color = "#777777"))),
             yaxis2 = list(title = "RSI", range = c(0, 100)), yaxis3 = list(title = "MACD"), yaxis4 = list(title = "Vol"), yaxis5 = list(title = "ATR"))
  })
  output$ta_entry <- renderDT({
    e <- D$entry
    dt(data.frame(Stock = e$Stock, Observation = e$Observation_Date, Close = e$Close_At_Observation, SMA50 = e$SMA50,
                  SMA200 = e$SMA200, RSI14 = e$RSI14, MACD = e$MACD, Signal_Line = e$MACD_Signal, ATR14 = e$ATR14,
                  Trend = e$Trend_At_Observation, Status = e$Signal_Status_At_Formation, Signal_Date = e$Signal_Date,
                  Purchase_Date = e$Simulated_Purchase_Date, Purchase_Price = e$Simulated_Purchase_Price, Reason = e$Reason,
                  Review_Flag = ifelse(e$Review_Flag_Triggered, "Yes", "No")))
  })

  # ---- 4 Construction
  output$pc_weights <- renderPlotly({
    W <- D$W; p <- plot_ly()
    for (j in seq_along(strategies)) p <- add_bars(p, x = rownames(W), y = W[, j] * 100, name = lab(strategies[j]),
      marker = list(color = gray_pal[j], line = list(color = "black", width = ifelse(strategies[j] == input$pc_strat, 2.5, 0.5))))
    lay(p, NULL, "Weight (%)") |> layout(barmode = "group", hovermode = "closest")
  })
  output$pc_frontier <- renderPlotly({
    f <- D$frontier; s <- D$opt_stats; mu <- D$opt_inputs$mu; sdv <- sqrt(diag(D$opt_inputs$cov))
    p <- plot_ly()
    for (k in unique(f$Set)) { g <- f[f$Set == k, ]; p <- add_lines(p, x = g$Volatility * 100, y = g$Return * 100, name = k,
      line = list(color = ifelse(grepl("Constrained", k), "black", "#888888"), dash = ifelse(grepl("Constrained", k), "solid", "dash"))) }
    p |> add_markers(x = sdv * 100, y = mu * 100, text = names(mu), name = "Stocks", marker = list(color = "white", line = list(color = "black", width = 1.5), size = 9)) |>
      add_markers(x = s$Volatility * 100, y = s$Expected_Return * 100, text = lab(s$Strategy), name = "Strategies",
                  marker = list(color = ifelse(s$Strategy == input$pc_strat, "black", "#888888"), symbol = "diamond", size = 12)) |>
      lay(NULL, "Expected return (% p.a.)", "Volatility (% p.a.)") |> layout(hovermode = "closest")
  })
  output$pc_table <- renderDT({
    W <- D$W; s <- input$pc_strat; tr <- D$sims[[s]]$trades
    dt(data.frame(Stock = rownames(W), Company = ST$Name, Sector = SEC[rownames(W)],
                  Equal_Weight = pct(W[, "Equal_Weight"]), Min_Variance = pct(W[, "Minimum_Variance"]),
                  Max_Sharpe = pct(W[, "Maximum_Sharpe"]), Risk_Parity = pct(W[, "Risk_Parity"]),
                  Selected = pct(W[, s]), Amount = inr(W[, s] * D$meta$capital),
                  Shares = tr$Shares[match(rownames(W), tr$Stock)], Buy_Price = round(tr$Price[match(rownames(W), tr$Stock)], 2),
                  Buy_Date = tr$Trade_Date[match(rownames(W), tr$Stock)]))
  })
  output$pc_stats <- renderDT({
    s <- D$opt_stats
    dt(data.frame(Strategy = lab(s$Strategy), Exp_Return = pct(s$Expected_Return), Volatility = pct(s$Volatility),
                  Sharpe = num(s$Sharpe), HHI = num(s$HHI, 3), Effective_N = num(s$Effective_N), Div_Ratio = num(s$Diversification_Ratio),
                  Max_Risk_Share = pct(s$Max_Risk_Share, 1)))
  })
  output$pc_hold <- renderDT({
    h <- D$holdout
    dt(data.frame(Strategy = lab(h$Strategy), Return = pct(h$Holdout_Return), Vol = pct(h$Holdout_Ann_Vol),
                  Sharpe = num(h$Holdout_Sharpe), MaxDD = pct(h$Holdout_MaxDD), Eff_N = num(h$Train_Effective_N),
                  Selected = ifelse(h$Strategy == chosen, "Yes", "")))
  })
  output$pc_sens <- renderDT({
    x <- D$sensitivity
    dt(data.frame(Strategy = lab(x$Strategy), Stock = x$Stock, Min = pct(x$Min_Weight), Max = pct(x$Max_Weight), Range_pp = num(x$Range * 100, 1)))
  })

  # ---- 5 Performance
  pf <- reactive(ret_range(input$pf_strat, input$pf_dates))
  output$pf_growth <- renderPlotly({
    o <- pf(); nv <- o$nav; base <- as.numeric(nv[1, ])
    plot_ly(x = index(nv)) |>
      add_lines(y = as.numeric(nv[, input$pf_strat]) / base[match(input$pf_strat, colnames(nv))] * 20, name = lab(input$pf_strat), line = list(color = "black", width = 3)) |>
      add_lines(y = as.numeric(nv[, "NIFTY50"]) / base[match("NIFTY50", colnames(nv))] * 20, name = "NIFTY 50", line = list(color = "#777777", dash = "dash")) |>
      lay("Growth of INR 20 lakh (rebased)", "INR lakh")
  })
  output$pf_cum <- renderPlotly({
    o <- pf(); cr <- apply(o$r, 2, function(x) cumprod(1 + x) - 1); p <- plot_ly(x = o$dates)
    for (j in seq_len(ncol(cr))) p <- add_lines(p, y = cr[, j] * 100, name = lab(colnames(cr)[j]),
      line = list(color = gray_pal[j], dash = dashes[j], width = ifelse(colnames(cr)[j] == input$pf_strat, 3, 1.5)))
    lay(p, "Cumulative return - all strategies", "%")
  })
  output$pf_period <- renderPlotly({
    o <- pf(); r <- o$r[, c(input$pf_strat, "NIFTY50")]
    ep <- endpoints(r, input$pf_freq); pr <- period.apply(r, ep, function(x) apply(x, 2, cumR))
    plot_ly(x = format(index(pr), "%d-%b")) |>
      add_bars(y = as.numeric(pr[, 1]) * 100, name = lab(input$pf_strat), marker = list(color = "#333333")) |>
      add_bars(y = as.numeric(pr[, 2]) * 100, name = "NIFTY 50", marker = list(color = "#BBBBBB")) |>
      lay(paste(ifelse(input$pf_freq == "months", "Monthly", "Weekly"), "returns (period end)"), "%") |> layout(barmode = "group")
  })
  output$pf_active <- renderPlotly({
    o <- pf(); rel <- (cumprod(1 + o$p) / cumprod(1 + o$b) - 1) * 100
    plot_ly(x = o$dates, y = rel, type = "scatter", mode = "lines", fill = "tozeroy", fillcolor = "rgba(120,120,120,0.3)",
            line = list(color = "black"), name = "Relative wealth") |> lay("Active performance: wealth relative to NIFTY 50", "%")
  })
  output$pf_stocks <- renderPlotly({
    validate(need(length(input$pf_stocks) > 0, "Select at least one stock."))
    r <- (px / stats::lag(px) - 1)[paste0(input$pf_dates[1], "/", input$pf_dates[2])][-1, input$pf_stocks, drop = FALSE]
    validate(need(NROW(r) > 2, "Range too short."))
    p <- plot_ly(x = index(r))
    for (j in seq_len(ncol(r))) p <- add_lines(p, y = (cumprod(1 + as.numeric(r[, j])) - 1) * 100, name = colnames(r)[j],
                                               line = list(color = gray_pal[j], dash = dashes[j]))
    lay(p, "Individual stock cumulative returns (adjusted prices)", "%")
  })
  output$pf_table <- renderDT({
    o <- pf(); nv <- o$nav[, input$pf_strat]
    dt(data.frame(Measure = c("Start value", "End value", "Profit / loss", "Portfolio return", "NIFTY 50 return", "Active return",
                              "Annualised return", "Tracking error", "Best day", "Worst day", "Positive days", "Negative days", "Sessions"),
                  Value = c(inr(first(nv)), inr(last(nv)), inr(as.numeric(last(nv)) - as.numeric(first(nv))), pct(cumR(o$p)), pct(cumR(o$b)),
                            pct(cumR(o$p) - cumR(o$b)), pct(annR(o$p)), pct(te_f(o$p, o$b)),
                            paste(pct(max(o$p)), "on", o$dates[which.max(o$p)]), paste(pct(min(o$p)), "on", o$dates[which.min(o$p)]),
                            sum(o$p > 0), sum(o$p < 0), length(o$p))), pageLength = 13)
  })

  # ---- 6 Risk
  rk <- reactive(ret_range(input$rk_strat, input$rk_dates))
  output$rk_vol <- renderText(paste0(pct(annSD(rk()$p)), " (NIFTY ", pct(annSD(rk()$b)), ")"))
  output$rk_beta <- renderText(num(beta_f(rk()$p, rk()$b)))
  output$rk_mdd <- renderText(paste0(pct(mdd(rk()$p)), " / ", dd_dur(rk()$p), " sessions"))
  output$rk_dd <- renderText(pct(dd_dev(rk()$p)))
  output$rk_effn <- renderText(num(1 / sum(D$W[, input$rk_strat]^2)))
  output$rk_hhi <- renderText(num(sum(D$W[, input$rk_strat]^2), 3))
  output$rk_draw <- renderPlotly({
    o <- rk()
    plot_ly(x = o$dates) |> add_lines(y = dd_series(o$p) * 100, name = lab(input$rk_strat), fill = "tozeroy",
                                      fillcolor = "rgba(150,150,150,0.35)", line = list(color = "black")) |>
      add_lines(y = dd_series(o$b) * 100, name = "NIFTY 50", line = list(color = "#777777", dash = "dash")) |> lay("Drawdown from peak", "%")
  })
  output$rk_heat <- renderPlotly({
    R <- if (input$rk_corr == "est") est_r[, SH] else (px / stats::lag(px) - 1)[paste0(input$rk_dates[1], "/", input$rk_dates[2])][-1, SH]
    cm <- round(cor(coredata(R)), 2)
    plot_ly(x = SH, y = SH, z = cm, type = "heatmap", colorscale = list(c(0, "#FFFFFF"), c(1, "#222222")), zmin = -0.2, zmax = 1,
            text = cm, texttemplate = "%{text}") |> lay(paste("Correlation -", ifelse(input$rk_corr == "est", "estimation window", "selected evaluation range"))) |>
      layout(hovermode = "closest")
  })
  output$rk_roll <- renderPlotly({
    o <- rk(); validate(need(length(o$p) >= 25, "Need at least 25 sessions for a 21-day rolling window."))
    rp <- zoo::rollapply(o$p, 21, sd, align = "right") * sqrt(TD) * 100; rb <- zoo::rollapply(o$b, 21, sd, align = "right") * sqrt(TD) * 100
    plot_ly(x = tail(o$dates, length(rp))) |> add_lines(y = rp, name = lab(input$rk_strat), line = list(color = "black")) |>
      add_lines(y = rb, name = "NIFTY 50", line = list(color = "#777777", dash = "dash")) |> lay("Rolling 21-session volatility", "% p.a.")
  })
  output$rk_rc <- renderPlotly({
    w <- D$W[, input$rk_strat]; S <- cov(coredata(est_r[, SH])); sig <- sqrt(as.numeric(t(w) %*% S %*% w))
    rc <- w * as.numeric(S %*% w) / sig / sig
    plot_ly(x = SH) |> add_bars(y = w * 100, name = "Weight", marker = list(color = "#CCCCCC")) |>
      add_bars(y = rc * 100, name = "Share of volatility", marker = list(color = "#333333")) |>
      lay("Weight vs risk contribution", "%") |> layout(barmode = "group", hovermode = "closest")
  })

  # ---- 7 Risk-adjusted
  ra <- reactive({
    o <- ret_range(strategies[1], input$ra_dates); r <- o$r
    do.call(rbind, lapply(colnames(r), function(j) {
      p <- as.numeric(r[, j]); b <- as.numeric(r[, "NIFTY50"]); isb <- j == "NIFTY50"
      data.frame(Portfolio = lab(j), Return = cumR(p), Ann_Return = annR(p), Ann_SD = annSD(p), Beta = beta_f(p, b),
                 Sharpe = sharpe(p), Sortino = sortino(p), Treynor = treynor(p, b),
                 Information_Ratio = if (isb) NA else ir_f(p, b), M2 = m2_f(p, b), M2_Alpha = m2_f(p, b) - annR(b),
                 Jensens_Alpha = if (isb) 0 else alpha_f(p, b), Tracking_Error = if (isb) 0 else te_f(p, b))
    }))
  })
  output$ra_table <- renderDT({
    x <- ra()
    dt(data.frame(Portfolio = x$Portfolio, Return = pct(x$Return), Ann_Return = pct(x$Ann_Return), Ann_SD = pct(x$Ann_SD),
                  Beta = num(x$Beta), Sharpe = num(x$Sharpe), Sortino = num(x$Sortino), Treynor = pct(x$Treynor),
                  Info_Ratio = num(x$Information_Ratio), M2 = pct(x$M2), M2_Alpha = pct(x$M2_Alpha),
                  Jensen_Alpha = pct(x$Jensens_Alpha), Tracking_Error = pct(x$Tracking_Error)))
  })
  output$ra_plot <- renderPlotly({
    x <- ra(); p <- plot_ly()
    for (m in c("Sharpe", "Sortino", "Information_Ratio")) p <- add_bars(p, x = x$Portfolio, y = x[[m]], name = gsub("_", " ", m),
      marker = list(color = gray_pal[match(m, c("Sharpe", "Sortino", "Information_Ratio")) + 1]))
    lay(p, "Risk-adjusted ratios (selected range)", "Ratio") |> layout(barmode = "group", hovermode = "closest")
  })
  output$ra_defs <- renderDT({
    dt(data.frame(
      Measure = c("Sharpe ratio", "Sortino ratio", "Treynor ratio", "Information ratio", "M-squared (M2)", "Jensen's alpha", "Beta", "Tracking error"),
      Formula = c("(annualised Rp - Rf) / annualised SD of excess returns", "(annualised Rp - Rf) / downside deviation (MAR = daily Rf)",
                  "(annualised Rp - Rf) / beta", "(annualised Rp - annualised Rb) / tracking error", "Rf + Sharpe_p x SD_benchmark",
                  "mean(Rp-Rf) - beta x mean(Rb-Rf), x 252", "cov(Rp-Rf, Rb-Rf) / var(Rb-Rf)", "SD(Rp - Rb) x sqrt(252)"),
      Units = c("ratio (per unit of total risk)", "ratio (per unit of downside risk)", "% per unit of beta", "ratio", "% p.a.", "% p.a.", "number", "% p.a."),
      Interpretation = c("Excess return per unit of total volatility", "Penalises only harmful volatility", "Excess return per unit of market risk",
                         "Consistency of active return", "Return at the benchmark's volatility - directly comparable to the benchmark",
                         "Return above the CAPM prediction; single-factor, short sample", "Sensitivity to NIFTY moves", "Volatility of active return")),
      pageLength = 8)
  })

  # ---- 8 Tail risk
  output$tr_table <- renderDT({
    p <- as.numeric(input$tr_conf); h <- sqrt(input$tr_h); w <- D$W[, input$tr_strat]
    if (input$tr_win == "est") {
      R <- est_r
      g <- w; rp <- numeric(NROW(R)); for (t in seq_len(NROW(R))) { rr <- as.numeric(R[t, SH]); rp[t] <- sum(g * rr); g <- g * (1 + rr) / sum(g * (1 + rr)) }
      rb <- as.numeric(R[, "NIFTY50"]); lbl <- "01-Aug-2024 to 31-Jul-2026 (back-cast of target weights)"
    } else {
      o <- ret_range(input$tr_strat, c(min(eval_days), last_date)); rp <- o$p; rb <- o$b; lbl <- "Evaluation period (actual NAV)"
    }
    mk <- function(r) c(var_h(r, p), es_h(r, p), var_g(r, p), es_g(r, p), var_cf(r, p)) * h
    v1 <- mk(rp); v2 <- mk(rb)
    dt(data.frame(Measure = c("Historical VaR", "Historical ES", "Gaussian VaR", "Gaussian ES", "Cornish-Fisher VaR"),
                  Portfolio = pct(v1), Portfolio_INR = inr(v1 * D$meta$capital), NIFTY50 = pct(v2),
                  Confidence = paste0(p * 100, "%"), Horizon = paste(input$tr_h, "day(s)"), Sample = lbl,
                  Observations = length(rp), Obs_In_Tail = floor(length(rp) * (1 - p))), pageLength = 5)
  })
  output$tr_hist <- renderPlotly({
    p <- as.numeric(input$tr_conf); w <- D$W[, input$tr_strat]
    if (input$tr_win == "est") { R <- est_r; g <- w; rp <- numeric(NROW(R))
      for (t in seq_len(NROW(R))) { rr <- as.numeric(R[t, SH]); rp[t] <- sum(g * rr); g <- g * (1 + rr) / sum(g * (1 + rr)) }
    } else rp <- ret_range(input$tr_strat, c(min(eval_days), last_date))$p
    v <- var_h(rp, p); e <- es_h(rp, p)
    plot_ly(x = rp * 100, type = "histogram", nbinsx = 50, marker = list(color = "#BBBBBB", line = list(color = "white", width = 0.5)), name = "Daily returns") |>
      lay("Distribution of daily returns with VaR and ES", "Frequency", "Daily return (%)") |>
      layout(hovermode = "closest", shapes = list(
        list(type = "line", x0 = -v * 100, x1 = -v * 100, y0 = 0, y1 = 1, yref = "paper", line = list(color = "black", width = 2)),
        list(type = "line", x0 = -e * 100, x1 = -e * 100, y0 = 0, y1 = 1, yref = "paper", line = list(color = "black", dash = "dash", width = 2))),
        annotations = list(list(x = -v * 100, y = 1, yref = "paper", text = "VaR", showarrow = FALSE, xanchor = "left"),
                           list(x = -e * 100, y = 0.92, yref = "paper", text = "ES", showarrow = FALSE, xanchor = "right")))
  })

  # ---- 9 Attribution
  at <- reactive({
    s <- input$at_strat; sl <- D$sims[[s]]$sleeve
    c_inr <- as.numeric(last(sl)) - as.numeric(first(sl)); names(c_inr) <- SH
    data.frame(Stock = SH, Sector = SEC[SH], Weight = D$W[SH, s], PnL = c_inr, Contribution = c_inr / D$meta$capital)
  })
  output$at_bar <- renderPlotly({
    x <- at(); x <- x[x$Sector %in% input$at_sectors, ]; validate(need(nrow(x) > 0, "Select at least one sector."))
    plot_ly(x = x$Stock, y = x$Contribution * 100, type = "bar", marker = list(color = ifelse(x$Contribution >= 0, "#333333", "#AAAAAA")),
            text = inr(x$PnL), name = "Contribution") |> lay("Contribution to portfolio return (pp)", "percentage points") |> layout(hovermode = "closest")
  })
  output$at_cum <- renderPlotly({
    s <- input$at_strat; sl <- D$sims[[s]]$sleeve; cc <- sweep(coredata(sl), 2, as.numeric(first(sl))) / D$meta$capital * 100
    keep <- SH[SEC[SH] %in% input$at_sectors]; validate(need(length(keep) > 0, "Select at least one sector."))
    p <- plot_ly(x = index(sl))
    for (j in seq_along(keep)) p <- add_lines(p, y = cc[, keep[j]], name = keep[j], line = list(color = gray_pal[j], dash = dashes[j]))
    lay(p, "Cumulative contribution over time", "pp")
  })
  output$at_table <- renderDT({
    x <- at(); x <- x[x$Sector %in% input$at_sectors, ]
    dt(data.frame(Stock = x$Stock, Sector = x$Sector, Weight = pct(x$Weight), PnL = inr(x$PnL), Contribution_pp = num(x$Contribution * 100, 3),
                  Share_of_Total = pct(x$Contribution / sum(at()$Contribution), 1)))
  })
  output$at_recon <- renderUI({
    x <- at(); s <- input$at_strat; pr <- as.numeric(last(nav_all[, s])) / D$meta$capital - 1
    HTML(paste0("<div class='note'>Reconciliation: sum of stock contributions = ", pct(sum(x$Contribution), 4), "; portfolio return from NAV = ",
                pct(pr, 4), "; difference = ", formatC(sum(x$Contribution) - pr, format = "e", digits = 2),
                ". Largest positive contributor: <b>", x$Stock[which.max(x$Contribution)], "</b>; largest negative: <b>", x$Stock[which.min(x$Contribution)], "</b>.</div>"))
  })
  output$at_brinson <- renderDT({
    validate(need(!is.null(D$brinson), "Brinson attribution not available: benchmark sector inputs missing (stock contribution shown above)."))
    b <- D$brinson$table
    dt(data.frame(Sector = b$Sector, Proxy = b$Proxy_Index, W_Port = pct(b$W_Port), W_Bench = pct(b$W_Bench), R_Port = pct(b$R_Port),
                  R_Bench = pct(b$R_Bench), Allocation_pp = num(b$Allocation * 100, 3), Selection_pp = num(b$Selection * 100, 3),
                  Interaction_pp = num(b$Interaction * 100, 3), Total_pp = num(b$Total * 100, 3)))
  })
  output$at_bcheck <- renderUI({
    if (is.null(D$brinson)) return(NULL); k <- D$brinson$check
    HTML(paste0("<div class='note'>Final strategy (", lab(chosen), "): portfolio ", pct(k$Portfolio_Return), " vs NIFTY 50 ", pct(k$Actual_NIFTY50_Return),
                "; active ", pct(k$Active_Return), " = allocation ", pct(k$Allocation), " + selection ", pct(k$Selection), " + interaction ",
                pct(k$Interaction), "; residual ", formatC(k$Reconciliation_Residual, format = "e", digits = 1),
                ". Sector returns are index proxies, so read the split as indicative.</div>"))
  })

  # ---- 10 Forecasts & scenarios
  sc <- reactive({
    b <- sapply(SH, function(s) beta_f(as.numeric(est_r[, s]), as.numeric(est_r[, "NIFTY50"])))
    w <- D$W[SH, chosen]; bp <- sum(w * b); v0 <- as.numeric(last(nav_all[, chosen])); m <- input$sc_move / 100
    list(b = b, bp = bp, v0 = v0, m = m, w = w)
  })
  output$sc_beta <- renderText(num(sc()$bp))
  output$sc_imp <- renderText(inr(sc()$v0 * sc()$bp * sc()$m))
  output$sc_val <- renderText(inr(sc()$v0 * (1 + sc()$bp * sc()$m)))
  output$sc_table <- renderDT({
    x <- sc()
    dt(data.frame(Stock = SH, Weight = pct(x$w), Beta_24m = num(x$b), Stock_Move = pct(x$b * x$m), INR_Impact = inr(x$b * x$m * x$w * x$v0)), pageLength = 5)
  })
  output$fc_ewma <- renderDT({ x <- D$forecast$mean_ewma$oos
    dt(data.frame(Series = x$Series, HistMean_3M = pct(x$HistMean_3M_Forecast), Realised_3M = pct(x$Realised_3M_Return),
                  Hist_SD = pct(x$HistSD_Ann_Forecast), EWMA_SD = pct(x$EWMA_Ann_Forecast), Realised_SD = pct(x$Realised_SD_Ann_AugOct)), pageLength = 3) })
  output$fc_garch <- renderDT({ g <- D$forecast$garch$info; o <- D$forecast$garch$oos
    dt(data.frame(Item = c("Engine", "Alpha", "Beta", "Persistence", "Long-run vol", "Forecast vol Aug-Oct (from 31-Jul)", "Realised vol Aug-Oct"),
                  Value = c(g$Engine, num(g$Alpha, 3), num(g$Beta, 3), num(g$Persistence, 3), pct(g$LongRun_Ann_Vol),
                            pct(o$Forecast_Avg_Ann_Vol_AugOct), pct(o$Realised_Ann_Vol_AugOct))), pageLength = 7) })
  output$fc_arima <- renderDT({ a <- D$forecast$arima
    dt(data.frame(Item = c("Model (train)", "Ljung-Box p", "RMSE model", "RMSE zero-return", "30-day expected return (refit)"),
                  Value = c(a$info$Model, num(a$info$LjungBox_P, 3), formatC(a$accuracy$RMSE[1], format = "e", digits = 3),
                            formatC(a$accuracy$RMSE[2], format = "e", digits = 3), pct(a$summary$Cum_30D_Expected_Return))), pageLength = 5) })
  output$fc_garch_plot <- renderPlotly({ f <- D$forecast$garch$forecast
    plot_ly(x = f$Step, y = f$Annualised_Vol * 100, type = "scatter", mode = "lines+markers", line = list(color = "black"),
            marker = list(color = "black", size = 4), name = "GARCH forecast") |> lay("GARCH 30-day volatility forecast (from 30-Oct-2026)", "% p.a.", "Days ahead") })
  # ---- Stock selection
  output$sel_funnel <- renderPlotly({
    st <- c("1. Sectors reviewed", "2. NIFTY 50 companies screened", "3. Candidate sectors kept", "4. Final companies", "5. Passed value test (MoS >= 15%)")
    n <- c(nrow(D$sector_screen), nrow(D$fund$universe), length(unique(ST$Sector)), length(SH), sum(D$fund$mos$MoS_Base >= 0.15))
    plot_ly(x = n, y = factor(st, levels = rev(st)), type = "bar", orientation = "h", text = n, textposition = "auto",
            marker = list(color = c("#5A6F96", NAVY, "#3B5583", NAVY, "#AAB6CC"))) |>
      lay(NULL, NULL, "Count") |> layout(hovermode = "closest", yaxis = list(title = ""))
  })
  output$sel_sector <- renderPlotly({
    s <- D$sector_screen
    s$Score <- 0.25 * s$Structural_Growth + 0.15 * s$Low_Cyclicality + 0.2 * s$Earnings_Visibility + 0.1 * s$Competition + 0.1 * s$Regulatory_Risk + 0.2 * s$Valuation_Opportunity
    s <- s[order(s$Score), ]
    plot_ly(s, x = ~Score, y = ~factor(Sector, levels = Sector), type = "bar", orientation = "h", text = ~Decision,
            marker = list(color = ifelse(grepl("^Selected", s$Decision), NAVY, "#B0B7C3"))) |>
      lay(NULL, NULL, "Weighted sector score (1-5)") |> layout(hovermode = "closest", yaxis = list(title = ""))
  })
  output$sel_univ <- renderPlotly({
    u <- D$fund$universe; u <- u[order(u$Sector, -u$Screen_Score), ]
    plot_ly(u, x = ~factor(Stock, levels = Stock), y = ~Screen_Score, type = "bar", color = ~Mandated_Candidate,
            colors = c("#B0B7C3", NAVY), text = ~paste0(Company, " | ", Sector, " | P/E ", round(PE, 1), "x | ROE ", round(100 * ROE_FY26, 1), "%")) |>
      lay(NULL, "Screen score (1-5)") |> layout(hovermode = "closest", showlegend = FALSE, xaxis = list(title = "", tickangle = -45))
  })
  output$sel_why <- renderDT({
    q <- D$qualitative; m <- D$fund$mos; g <- D$fund$growth
    dt(data.frame(Company = ST$Name, Sector = ST$Sector, Moat = q$Business_Evidence[match(SH, q$Stock)],
                  EPS_CAGR = pct(g$EPS_CAGR_FY22_26[match(SH, g$Stock)], 1), ROE = pct(g$ROE_FY26[match(SH, g$Stock)], 1),
                  Value_Test = m$Value_Test[match(SH, m$Stock)], Main_Risk = q$Governance_Evidence[match(SH, q$Stock)]), pageLength = 5)
  })
  # ---- Methodology & data
  output$me_text <- renderUI(HTML(paste0(
    "<ol><li><b>Estimation window:</b> ", format(as.Date(D$meta$estim[1]), "%d-%b-%Y"), " to ", format(as.Date(D$meta$estim[2]), "%d-%b-%Y"), " (24 months of daily data).</li>",
    "<li><b>Formation date:</b> ", format(form_date, "%d-%b-%Y"), " close - all selection, valuation and weights use information published by then.</li>",
    "<li><b>Entry:</b> technical rule, next-session open, integer shares, 0.15% one-way cost, waiting cash earns the T-bill rate.</li>",
    "<li><b>Evaluation:</b> ", format(min(eval_days[-1]), "%d-%b-%Y"), " to ", format(last_date, "%d-%b-%Y"), ", buy-and-hold, benchmark NIFTY 50 price index.</li>",
    "<li><b>Risk-free:</b> ", pct(RFA, 4), " (RBI 91-day T-bill, 29-Jul-2026), daily = (1+Rf)^(1/252)-1.</li>",
    "<li><b>Reproduce:</b> source('scripts/Run_All.R'); shiny::runApp('app').</li></ol>")))
  output$me_src <- renderDT(dt(D$sources, pageLength = 8))
  output$dl_nav <- downloadHandler(function() "Daily_NAV_All_Strategies.csv",
    function(f) write.csv(data.frame(Date = index(nav_all), coredata(nav_all)), f, row.names = FALSE))
  output$dl_w <- downloadHandler(function() "Weights_and_Holdings.csv", function(f) {
    tr <- D$sims[[chosen]]$trades
    write.csv(data.frame(Stock = rownames(D$W), D$W, Shares = tr$Shares[match(rownames(D$W), tr$Stock)],
                         Buy_Date = tr$Trade_Date[match(rownames(D$W), tr$Stock)], Buy_Price = tr$Price[match(rownames(D$W), tr$Stock)]), f, row.names = FALSE) })
  output$dl_fund <- downloadHandler(function() "Scorecard_and_Valuation.csv", function(f) write.csv(D$fund$mos, f, row.names = FALSE))
}

shinyApp(ui, server)

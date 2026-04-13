# =============================================================================
# AusHealthXplore — Academic-Level Shiny Dashboard
# =============================================================================

library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(plotly)
library(DT)
library(dplyr)
library(ggplot2)
library(readr)
library(stringr)
library(tidyr)
library(scales)
library(broom)

# ── Load data ──────────────────────────────────────────────────────────────────
australia_data_cleaned_long <- read_csv("filtered_indicators.csv")

# ── Category helper ────────────────────────────────────────────────────────────
categorize_series <- function(series_name) {
  s <- tolower(series_name)
  if (any(str_detect(s, c("fertility","birth rate","death rate","dependency","age",
                          "population","mortality","life expectancy")))) return("Demographic")
  if (any(str_detect(s, c("hiv","diabetes","cause of death","incidence","prevalence",
                          "antiretroviral")))) return("Disease")
  if (any(str_detect(s, c("contraceptive","births attended",
                          "completeness of death registration",
                          "community health workers","health staff")))) return("Health-related")
  if (any(str_detect(s, c("health expenditure","access to","health worker",
                          "antiretroviral","births attended",
                          "community health")))) return("Healthcare")
  return("Other")
}

australia_data_cleaned_long <- australia_data_cleaned_long %>%
  mutate(category = sapply(series_name, categorize_series))

# ── Colour palette ─────────────────────────────────────────────────────────────
COL_NAV   <- "#0D1B2A"
COL_PANEL <- "#162032"
COL_CARD  <- "#1E2D42"
COL_BORD  <- "#2E4057"
COL_ACC1  <- "#E8B84B"
COL_ACC2  <- "#4ECDC4"
COL_ACC3  <- "#FF6B6B"
COL_ACC4  <- "#A8D8EA"
COL_TXT   <- "#DDE6F0"
COL_MUTED <- "#7A92A9"

cat_colors <- c(
  Demographic      = COL_ACC1,
  Disease          = COL_ACC3,
  `Health-related` = COL_ACC2,
  Healthcare       = COL_ACC4,
  Other            = "#8899AA"
)

# ── Shared ggplot theme ────────────────────────────────────────────────────────
theme_academic <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background  = element_rect(fill = COL_PANEL, color = NA),
      panel.background = element_rect(fill = COL_CARD,  color = NA),
      panel.grid.major = element_line(color = COL_BORD, linewidth = 0.35),
      panel.grid.minor = element_blank(),
      panel.border     = element_rect(color = COL_BORD, fill = NA, linewidth = 0.6),
      axis.text        = element_text(color = COL_MUTED, size = 10),
      axis.title       = element_text(color = COL_TXT,   size = 11, face = "bold"),
      plot.title       = element_text(color = COL_TXT,   size = 13, face = "bold",
                                      margin = margin(b = 6)),
      plot.subtitle    = element_text(color = COL_MUTED, size = 10,
                                      margin = margin(b = 8)),
      legend.background = element_rect(fill = COL_CARD, color = NA),
      legend.text      = element_text(color = COL_TXT,  size = 10),
      legend.title     = element_text(color = COL_ACC1, size = 10, face = "bold"),
      strip.background = element_rect(fill = COL_NAV,   color = NA),
      strip.text       = element_text(color = COL_ACC1, face = "bold"),
      plot.margin      = margin(10, 14, 10, 10)
    )
}

# ── Plotting helpers ───────────────────────────────────────────────────────────

plot_trend_academic <- function(data, indicator_name,
                                show_ci = TRUE, show_loess = TRUE,
                                show_lm = TRUE, mark_outliers = TRUE) {
  if (nrow(data) == 0)
    return(ggplot() + theme_void() +
             labs(title = "No data available for this selection."))
  
  p <- ggplot(data, aes(x = year, y = value))
  
  if (show_loess && nrow(data) >= 5)
    p <- p + geom_smooth(method = "loess", color = COL_ACC2,
                         fill = paste0(COL_ACC2, "33"), se = show_ci,
                         linewidth = 0.8, linetype = "dashed",
                         alpha = 0.6, span = 0.75)
  
  if (show_lm && nrow(data) >= 3) {
    lm_fit    <- lm(value ~ year, data = data)
    r2        <- round(summary(lm_fit)$r.squared, 3)
    slope     <- round(coef(lm_fit)[["year"]], 4)
    direction <- if (slope > 0) "↑ increasing" else "↓ decreasing"
    p <- p +
      geom_smooth(method = "lm", color = COL_ACC1,
                  fill = paste0(COL_ACC1, "22"), se = show_ci,
                  linewidth = 1, alpha = 0.4) +
      labs(subtitle = sprintf("OLS: slope = %s/yr  |  R² = %s  |  trend: %s",
                              format(slope, big.mark = ","), r2, direction))
  }
  
  if (mark_outliers && nrow(data) >= 5) {
    Q1  <- quantile(data$value, 0.25, na.rm = TRUE)
    Q3  <- quantile(data$value, 0.75, na.rm = TRUE)
    IQR <- Q3 - Q1
    outliers <- data %>% filter(value < Q1 - 1.5 * IQR | value > Q3 + 1.5 * IQR)
    if (nrow(outliers) > 0)
      p <- p + geom_point(data = outliers, aes(x = year, y = value),
                          color = COL_ACC3, size = 4, shape = 8, stroke = 1.2)
  }
  
  p +
    geom_line(color = COL_ACC4, linewidth = 1.1, alpha = 0.9) +
    geom_point(color = COL_ACC4, size = 2.2, alpha = 0.85) +
    labs(title   = indicator_name, x = "Year", y = "Value",
         caption = "★ outliers (1.5×IQR rule)  |  shaded band = 95 % CI") +
    theme_academic()
}

plot_multi_normalised <- function(data, indicators) {
  if (length(indicators) == 0 || nrow(data) == 0)
    return(ggplot() + theme_void())
  
  df <- data %>%
    filter(series_name %in% indicators) %>%
    group_by(series_name) %>%
    mutate(z_value = as.numeric(scale(value))) %>%
    ungroup()
  
  ggplot(df, aes(x = year, y = z_value, color = series_name)) +
    geom_line(linewidth = 1, alpha = 0.85) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c(COL_ACC1, COL_ACC2, COL_ACC3, COL_ACC4)) +
    labs(title    = "Normalised Multi-Indicator Overlay (z-scores)",
         subtitle = "All series rescaled to mean=0, SD=1 for direct comparison",
         x = "Year", y = "Z-score", color = "Indicator") +
    theme_academic()
}

plot_corr_heatmap <- function(data, category_filter = NULL) {
  df <- data
  if (!is.null(category_filter))
    df <- df %>% filter(category %in% category_filter)
  
  wide <- df %>%
    select(year, series_name, value) %>%
    pivot_wider(names_from = series_name, values_from = value, values_fn = mean)
  
  num_cols <- wide %>% select(-year) %>%
    select(where(~ sum(!is.na(.)) >= 5))
  
  if (ncol(num_cols) < 2)
    return(ggplot() + theme_void() +
             labs(title = "Need >= 2 indicators with sufficient data for correlation."))
  
  corr_mat <- cor(num_cols, use = "pairwise.complete.obs")
  corr_df  <- as.data.frame(as.table(corr_mat)) %>%
    rename(Var1 = Var1, Var2 = Var2, corr = Freq) %>%
    mutate(across(c(Var1, Var2), ~ str_trunc(., 28)))
  
  ggplot(corr_df, aes(Var1, Var2, fill = corr)) +
    geom_tile(color = COL_BORD, linewidth = 0.3) +
    geom_text(aes(label = round(corr, 2)),
              color = ifelse(abs(corr_df$corr) > 0.5, COL_NAV, COL_TXT),
              size = 2.8, fontface = "bold") +
    scale_fill_gradient2(low = COL_ACC3, mid = COL_CARD, high = COL_ACC2,
                         midpoint = 0, limits = c(-1, 1), name = "Pearson r") +
    labs(title    = "Pairwise Pearson Correlation Matrix",
         subtitle = if (!is.null(category_filter))
           paste("Category:", paste(category_filter, collapse = ", "))
         else "All categories",
         x = NULL, y = NULL) +
    theme_academic() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          axis.text.y = element_text(size = 8))
}

plot_age_structure <- function(data) {
  if (nrow(data) == 0)
    return(ggplot() + theme_void() + labs(title = "No data available"))
  ggplot(data, aes(x = reorder(series_name, value), y = value, fill = series_name)) +
    geom_col(alpha = 0.9, width = 0.7) +
    geom_text(aes(label = round(value, 1)), hjust = -0.15,
              color = COL_TXT, size = 3.5, fontface = "bold") +
    coord_flip() +
    scale_fill_manual(values = c(COL_ACC1, COL_ACC2, COL_ACC3, COL_ACC4,
                                 "#C49FDE", "#90EE90")) +
    labs(title = "Age Dependency Ratios (latest year)", x = NULL, y = "Ratio (%)") +
    theme_academic() +
    theme(legend.position = "none", panel.grid.major.y = element_blank())
}

plot_disease_burden <- function(data) {
  if (nrow(data) == 0)
    return(ggplot() + theme_void() + labs(title = "No data available"))
  ggplot(data, aes(x = year, y = value, color = series_name, group = series_name)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c(COL_ACC3, COL_ACC1, COL_ACC2, COL_ACC4,
                                  "#C49FDE", "#90EE90")) +
    labs(title = "Cause of Death Trends", x = "Year",
         y = "% of total deaths", color = "Cause category") +
    theme_academic()
}

compute_yoy <- function(data, indicator) {
  data %>%
    filter(series_name == indicator) %>%
    arrange(year) %>%
    mutate(
      yoy_change = (value - lag(value)) / lag(value) * 100,
      direction  = case_when(
        yoy_change >  0 ~ "▲",
        yoy_change <  0 ~ "▼",
        TRUE            ~ "—"
      )
    ) %>%
    select(year, value, yoy_change, direction) %>%
    rename(Year = year, Value = value, `YoY Δ (%)` = yoy_change, Dir = direction)
}

desc_stats <- function(data, indicator) {
  d    <- data %>% filter(series_name == indicator) %>% pull(value)
  lm_s <- if (length(na.omit(d)) >= 3) {
    fit <- lm(value ~ year, data = data %>% filter(series_name == indicator))
    round(coef(fit)[["year"]], 4)
  } else NA_real_
  
  tibble(
    Statistic = c("N (obs)","Mean","Std. Dev.","Median","Min","Max",
                  "25th pct","75th pct","OLS slope / yr"),
    Value = c(
      sum(!is.na(d)),
      round(mean(d,   na.rm = TRUE), 3),
      round(sd(d,     na.rm = TRUE), 3),
      round(median(d, na.rm = TRUE), 3),
      round(min(d,    na.rm = TRUE), 3),
      round(max(d,    na.rm = TRUE), 3),
      round(quantile(d, 0.25, na.rm = TRUE), 3),
      round(quantile(d, 0.75, na.rm = TRUE), 3),
      ifelse(is.na(lm_s), "N/A", as.character(lm_s))
    )
  )
}

# ── Custom CSS ─────────────────────────────────────────────────────────────────
custom_css <- paste0("
/* ── Base ── */
body, .wrapper { background: ", COL_NAV, " !important; }
.skin-blue .main-header .navbar,
.skin-blue .main-header .logo { background: ", COL_NAV, " !important;
                                  border-bottom: 1px solid ", COL_BORD, "; }
.skin-blue .main-sidebar { background: ", COL_NAV, " !important; }
.skin-blue .sidebar-menu > li.active > a,
.skin-blue .sidebar-menu > li:hover > a { background: ", COL_PANEL, " !important;
                                           border-left: 3px solid ", COL_ACC1, " !important; }
.skin-blue .sidebar-menu > li > a        { color: ", COL_MUTED, " !important; font-size: 13px; }
.skin-blue .sidebar-menu > li.active > a { color: ", COL_ACC1,  " !important; }

/* ── Boxes ── */
.box { background: ", COL_PANEL, " !important; border-top: none !important;
       border: 1px solid ", COL_BORD, " !important; border-radius: 6px; }
.box-header { background: ", COL_CARD, " !important;
              border-bottom: 1px solid ", COL_BORD, " !important; }
.box-header .box-title { color: ", COL_TXT, " !important;
                          font-family: 'Georgia', serif; font-size: 14px;
                          letter-spacing: 0.4px; }

/* ── Value boxes ── */
.small-box { border-radius: 6px !important; border: 1px solid ", COL_BORD, " !important; }
.small-box h3 { font-family: 'Georgia', serif; font-size: 2rem !important; }
.small-box p  { font-size: 13px !important; }

/* ── Sidebar sliders & selects ── */
.irs--shiny .irs-bar { background: ", COL_ACC1, " !important;
                        border-top: 1px solid ", COL_ACC1, " !important;
                        border-bottom: 1px solid ", COL_ACC1, " !important; }
.irs--shiny .irs-handle { background: ", COL_ACC1, " !important;
                           border: 2px solid ", COL_ACC1, " !important; }
.irs--shiny .irs-from, .irs--shiny .irs-to,
.irs--shiny .irs-single { background: ", COL_ACC1, " !important; }
.irs--shiny .irs-line   { background: ", COL_BORD, " !important; }
.selectize-input { background: ", COL_CARD,  " !important;
                   border: 1px solid ", COL_BORD, " !important;
                   color: ", COL_TXT, " !important; }
.selectize-dropdown { background: ", COL_PANEL, " !important;
                      border: 1px solid ", COL_BORD, " !important;
                      color: ", COL_TXT, " !important; }

/* ── DT tables ── */
table.dataTable tbody tr       { background: ", COL_CARD, " !important;
                                  color: ", COL_TXT, " !important; }
table.dataTable tbody tr:hover { background: ", COL_BORD, " !important; }
table.dataTable thead th       { background: ", COL_NAV,  " !important;
                                  color: ", COL_ACC1, " !important;
                                  border-bottom: 2px solid ", COL_ACC1, " !important; }
.dataTables_wrapper .dataTables_filter input,
.dataTables_wrapper select { background: ", COL_CARD, " !important;
                              border: 1px solid ", COL_BORD, " !important;
                              color: ", COL_TXT, " !important; }
.dataTables_wrapper .dataTables_info,
.dataTables_wrapper .dataTables_length label,
.dataTables_wrapper .dataTables_filter label { color: ", COL_MUTED, " !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button { color: ", COL_MUTED, " !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current,
.dataTables_wrapper .dataTables_paginate .paginate_button:hover {
  background: ", COL_ACC1, " !important; color: ", COL_NAV, " !important; }

/* ── Descriptive statistics renderTable — force white text ── */
.shiny-html-output table td,
.shiny-html-output table th { color: #FFFFFF !important; font-weight: 500 !important; }

/* ── Tab content ── */
.tab-content { background: transparent !important; }

/* ── Download buttons ── */
.btn-default { background: ", COL_CARD, " !important; color: ", COL_TXT, " !important;
               border: 1px solid ", COL_BORD, " !important; border-radius: 4px;
               font-size: 12px; padding: 4px 10px; }
.btn-default:hover { background: ", paste0(COL_ACC1, "33"), " !important; }

/* ── Sidebar section labels ── */
.sidebar-heading { color: ", COL_ACC1, "; font-size: 11px; font-weight: 700;
                   letter-spacing: 1.2px; text-transform: uppercase;
                   padding: 12px 15px 4px; }

/* ── Misc ── */
.content-wrapper { background: ", COL_NAV, " !important; }
h1,h2,h3,h4 { color: ", COL_TXT, " !important; }
label        { color: ", COL_TXT, " !important; font-size: 12px; }
")

# ── UI ─────────────────────────────────────────────────────────────────────────
ui <- dashboardPage(
  skin  = "blue",
  title = "AusHealthXplore",
  
  dashboardHeader(
    title = tags$span(
      style = sprintf("font-family:'Georgia',serif; color:%s;
                       font-size:20px; letter-spacing:1px;", COL_ACC1),
      "AusHealthXplore"
    ),
    titleWidth = 260
  ),
  
  dashboardSidebar(
    width = 260,
    tags$head(tags$style(HTML(custom_css))),
    
    sidebarMenu(
      id = "tabs",
      menuItem("Overview",            tabName = "overview",     icon = icon("chart-line")),
      menuItem("Demographic Trends",  tabName = "demographics", icon = icon("users")),
      menuItem("Disease Surveillance",tabName = "disease",      icon = icon("virus")),
      menuItem("Health Events",       tabName = "healthevents", icon = icon("heartbeat")),
      menuItem("Healthcare Access",   tabName = "healthcare",   icon = icon("hospital")),
      menuItem("Comparative Analysis",tabName = "comparative",  icon = icon("layer-group")),
      menuItem("Data Explorer",       tabName = "explorer",     icon = icon("table"))
    ),
    
    tags$div(class = "sidebar-heading", "Global filters"),
    sliderInput("year_range", "Year range:",
                min = 1960, max = 2025, value = c(2000, 2025), sep = ""),
    
    tags$div(class = "sidebar-heading", "Indicator selectors"),
    selectInput("demo_indicator",        "Demographic:",    choices = NULL, width = "100%"),
    selectInput("disease_indicator",     "Disease:",        choices = NULL, width = "100%"),
    selectInput("healthevent_indicator", "Health-related:", choices = NULL, width = "100%"),
    selectInput("healthcare_indicator",  "Healthcare:",     choices = NULL, width = "100%"),
    
    tags$div(class = "sidebar-heading", "Plot options"),
    checkboxInput("show_ci",       "Show 95% CI bands",  value = TRUE),
    checkboxInput("show_loess",    "Show LOESS smoother", value = TRUE),
    checkboxInput("show_lm",       "Show OLS trend",      value = TRUE),
    checkboxInput("mark_outliers", "Flag outliers (IQR)", value = TRUE),
    
    actionButton("update_btn", "Update dashboard",
                 icon  = icon("sync"),
                 style = sprintf(
                   "width:90%%; margin:10px 5%%;
                    background:%s; color:%s; border:none;
                    border-radius:4px; font-weight:700;",
                   COL_ACC1, COL_NAV))
  ),
  
  dashboardBody(
    tabItems(
      
      # ── Overview ─────────────────────────────────────────────────────────────
      tabItem(
        tabName = "overview",
        fluidRow(
          valueBoxOutput("vb_indicators",   width = 3),
          valueBoxOutput("vb_years",        width = 3),
          valueBoxOutput("vb_completeness", width = 3),
          valueBoxOutput("vb_categories",   width = 3)
        ),
        fluidRow(
          box(title = "Data Coverage by Category",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("overview_bubble", height = 320)),
          box(title = "Summary: Indicators per Category",
              status = "primary", solidHeader = TRUE, width = 6,
              tableOutput("category_table"),
              tags$small(
                style = sprintf("color:%s; font-style:italic;", COL_MUTED),
                "Table shows number of distinct indicators and average data completeness per category."
              ))
        )
      ),
      
      # ── Demographic ──────────────────────────────────────────────────────────
      tabItem(
        tabName = "demographics",
        fluidRow(
          box(title = "Trend Analysis — Selected Demographic Indicator",
              status = "primary", solidHeader = TRUE, width = 8,
              plotlyOutput("demo_trend", height = 340),
              downloadButton("dl_demo_trend", "Export plot (JPEG)"),
              downloadButton("dl_demo_csv",   "Export data (CSV)")),
          box(title = "Descriptive Statistics",
              status = "info", solidHeader = TRUE, width = 4,
              tableOutput("demo_stats"),
              tags$hr(style = sprintf("border-color:%s;", COL_BORD)),
              tags$small(style = sprintf("color:%s;", COL_ACC1), "★ = IQR outlier"))
        ),
        fluidRow(
          box(title = "Age Dependency Structure (latest available year)",
              status = "primary", solidHeader = TRUE, width = 7,
              plotlyOutput("age_pyramid", height = 360),
              downloadButton("dl_age_pyramid", "Export plot (JPEG)")),
          box(title = "Year-over-Year % Change",
              status = "info", solidHeader = TRUE, width = 5,
              DTOutput("demo_yoy_table"))
        )
      ),
      
      # ── Disease ──────────────────────────────────────────────────────────────
      tabItem(
        tabName = "disease",
        fluidRow(
          box(title = "Trend Analysis — Selected Disease Indicator",
              status = "danger", solidHeader = TRUE, width = 8,
              plotlyOutput("disease_trend", height = 340),
              downloadButton("dl_disease_trend", "Export plot (JPEG)"),
              downloadButton("dl_disease_csv",   "Export data (CSV)")),
          box(title = "Descriptive Statistics",
              status = "info", solidHeader = TRUE, width = 4,
              tableOutput("disease_stats"))
        ),
        fluidRow(
          box(title = "Cause of Death Trends",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("disease_burden", height = 360),
              downloadButton("dl_disease_burden", "Export plot (JPEG)"))
        )
      ),
      
      # ── Health Events ─────────────────────────────────────────────────────────
      tabItem(
        tabName = "healthevents",
        fluidRow(
          box(title = "Trend Analysis — Selected Health-related Indicator",
              status = "info", solidHeader = TRUE, width = 8,
              plotlyOutput("healthevent_trend", height = 340),
              downloadButton("dl_healthevent_trend", "Export plot (JPEG)"),
              downloadButton("dl_healthevent_csv",   "Export data (CSV)")),
          box(title = "Descriptive Statistics",
              status = "info", solidHeader = TRUE, width = 4,
              tableOutput("healthevent_stats"))
        ),
        fluidRow(
          box(title = "Year-over-Year % Change",
              status = "primary", solidHeader = TRUE, width = 12,
              DTOutput("healthevent_yoy_table"))
        )
      ),
      
      # ── Healthcare ────────────────────────────────────────────────────────────
      tabItem(
        tabName = "healthcare",
        fluidRow(
          box(title = "Trend Analysis — Selected Healthcare Indicator",
              status = "primary", solidHeader = TRUE, width = 8,
              plotlyOutput("healthcare_trend", height = 340),
              downloadButton("dl_healthcare_trend", "Export plot (JPEG)"),
              downloadButton("dl_healthcare_csv",   "Export data (CSV)")),
          box(title = "Descriptive Statistics",
              status = "info", solidHeader = TRUE, width = 4,
              tableOutput("healthcare_stats"))
        )
      ),
      
      # ── Comparative Analysis ──────────────────────────────────────────────────
      tabItem(
        tabName = "comparative",
        fluidRow(
          box(title = "Multi-indicator Normalised Overlay",
              status = "primary", solidHeader = TRUE, width = 12,
              tags$p(style = sprintf("color:%s; font-size:12px;", COL_MUTED),
                     "Select up to 3 indicators from any category for direct temporal
                      comparison. Values are z-score normalised (mean = 0, SD = 1)."),
              fluidRow(
                column(4, selectInput("multi_ind1", "Indicator 1:", choices = NULL, width = "100%")),
                column(4, selectInput("multi_ind2", "Indicator 2:", choices = NULL, width = "100%")),
                column(4, selectInput("multi_ind3", "Indicator 3:", choices = NULL, width = "100%"))
              ),
              plotlyOutput("multi_overlay", height = 360),
              downloadButton("dl_multi_overlay", "Export plot (JPEG)"))
        ),
        fluidRow(
          box(title = "Pairwise Correlation Matrix",
              status = "info", solidHeader = TRUE, width = 12,
              fluidRow(
                column(6,
                       checkboxGroupInput("corr_cats", "Filter by category:",
                                          choices  = c("Demographic","Disease",
                                                       "Health-related","Healthcare","Other"),
                                          selected = c("Demographic","Disease"),
                                          inline   = TRUE)),
                column(6,
                       tags$p(style = sprintf("color:%s; font-size:12px; margin-top:8px;",
                                              COL_MUTED),
                              "Pearson r across all years with pairwise-complete observations.
                               Red = negative, teal = positive correlation."))
              ),
              plotlyOutput("corr_matrix", height = 480),
              downloadButton("dl_corr_matrix", "Export plot (JPEG)"))
        )
      ),
      
      # ── Data Explorer ─────────────────────────────────────────────────────────
      tabItem(
        tabName = "explorer",
        fluidRow(
          box(title = "Raw Data Table",
              status = "primary", solidHeader = TRUE, width = 12,
              DTOutput("data_table"),
              downloadButton("download_data", "Download full dataset (CSV)"))
        ),
        fluidRow(
          box(title = "Data Quality Report — per indicator",
              status = "info", solidHeader = TRUE, width = 12,
              DTOutput("quality_report"))
        )
      )
    )
  )
)

# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  df_full <- reactiveVal(australia_data_cleaned_long)
  
  # ── Populate dropdowns ───────────────────────────────────────────────────────
  observe({
    df      <- df_full()
    demo_ch <- df %>% filter(category == "Demographic")    %>% pull(series_name) %>% unique() %>% sort()
    dis_ch  <- df %>% filter(category == "Disease")        %>% pull(series_name) %>% unique() %>% sort()
    hev_ch  <- df %>% filter(category == "Health-related") %>% pull(series_name) %>% unique() %>% sort()
    care_ch <- df %>% filter(category == "Healthcare")     %>% pull(series_name) %>% unique() %>% sort()
    all_ch  <- df %>% pull(series_name) %>% unique() %>% sort()
    
    updateSelectInput(session, "demo_indicator",        choices = demo_ch,  selected = demo_ch[1])
    updateSelectInput(session, "disease_indicator",     choices = dis_ch,   selected = dis_ch[1])
    updateSelectInput(session, "healthevent_indicator", choices = hev_ch,   selected = hev_ch[1])
    updateSelectInput(session, "healthcare_indicator",  choices = care_ch,  selected = care_ch[1])
    updateSelectInput(session, "multi_ind1", choices = c("(none)" = "", all_ch), selected = all_ch[1])
    updateSelectInput(session, "multi_ind2", choices = c("(none)" = "", all_ch), selected = all_ch[2])
    updateSelectInput(session, "multi_ind3", choices = c("(none)" = "", all_ch), selected = "")
  })
  
  # ── Helpers ──────────────────────────────────────────────────────────────────
  yr <- reactive(input$year_range)
  
  get_filtered <- function(indicator) {
    req(indicator)
    df_full() %>%
      filter(series_name == indicator,
             year >= yr()[1], year <= yr()[2]) %>%
      arrange(year)
  }
  
  # ── Overview ─────────────────────────────────────────────────────────────────
  output$vb_indicators <- renderValueBox({
    valueBox(length(unique(df_full()$series_name)), "Health indicators",
             icon = icon("heartbeat"), color = "light-blue")
  })
  output$vb_years <- renderValueBox({
    r <- range(df_full()$year, na.rm = TRUE)
    valueBox(paste(r[1], "–", r[2]), "Time span",
             icon = icon("calendar"), color = "green")
  })
  output$vb_completeness <- renderValueBox({
    q <- round(mean(!is.na(df_full()$value)) * 100, 1)
    valueBox(paste0(q, "%"), "Overall completeness",
             icon  = icon("check-double"),
             color = if (q >= 80) "green" else if (q >= 50) "yellow" else "red")
  })
  output$vb_categories <- renderValueBox({
    valueBox(length(unique(df_full()$category)), "Categories",
             icon = icon("layer-group"), color = "purple")
  })
  
  output$overview_bubble <- renderPlotly({
    df_sum <- df_full() %>%
      group_by(category) %>%
      summarise(n_ind        = n_distinct(series_name),
                completeness = round(mean(!is.na(value)) * 100, 1),
                .groups = "drop")
    p <- ggplot(df_sum,
                aes(x = category, y = completeness, size = n_ind,
                    color = category,
                    text  = paste0(category, "\n", n_ind,
                                   " indicators\n", completeness, "% complete"))) +
      geom_point(alpha = 0.85) +
      scale_size_continuous(range = c(8, 28)) +
      scale_color_manual(values = cat_colors) +
      scale_y_continuous(limits = c(0, 105)) +
      labs(x = NULL, y = "Data completeness (%)", size = "No. indicators") +
      theme_academic() +
      theme(legend.position = "none")
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$category_table <- renderUI({
    tbl <- df_full() %>%
      group_by(Category = category) %>%
      summarise(`Indicators`       = n_distinct(series_name),
                `Completeness (%)` = round(mean(!is.na(value)) * 100, 1),
                `Year span`        = paste(min(year, na.rm = TRUE), "–",
                                           max(year, na.rm = TRUE)),
                .groups = "drop") %>%
      arrange(desc(Indicators))
    
    tags$div(
      style = "background-color: black; padding: 10px; border-radius: 5px;",
      renderTable(
        tbl,
        bordered = TRUE,
        striped = FALSE,
        hover = TRUE,
        rownames = FALSE
      )
    )
  })
  # ── Demographic ──────────────────────────────────────────────────────────────
  demo_d <- reactive({ get_filtered(input$demo_indicator) })
  
  output$demo_trend <- renderPlotly({
    p <- plot_trend_academic(demo_d(), input$demo_indicator,
                             input$show_ci, input$show_loess,
                             input$show_lm, input$mark_outliers)
    ggplotly(p, tooltip = c("x","y")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$demo_stats <- renderTable({
    desc_stats(df_full(), input$demo_indicator)
  }, bordered = TRUE, rownames = FALSE,
  style = sprintf("background:%s; color:#FFFFFF; font-size:12px; font-weight:500;", COL_CARD))
  
  output$age_pyramid <- renderPlotly({
    dep <- df_full() %>%
      filter(str_detect(series_name, "dependency ratio"),
             year == max(year[!is.na(value)], na.rm = TRUE))
    p <- plot_age_structure(dep)
    ggplotly(p, tooltip = c("x","y")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$demo_yoy_table <- renderDT({
    df <- compute_yoy(df_full() %>% filter(year >= yr()[1], year <= yr()[2]),
                      input$demo_indicator)
    datatable(df, options = list(pageLength = 8, dom = "tp"), rownames = FALSE) %>%
      formatRound(c("Value","YoY Δ (%)"), digits = 3) %>%
      formatStyle("Dir", color = styleEqual(c("▲","▼","—"),
                                            c(COL_ACC2, COL_ACC3, COL_MUTED)))
  })
  
  # ── Disease ───────────────────────────────────────────────────────────────────
  disease_d <- reactive({ get_filtered(input$disease_indicator) })
  
  output$disease_trend <- renderPlotly({
    p <- plot_trend_academic(disease_d(), input$disease_indicator,
                             input$show_ci, input$show_loess,
                             input$show_lm, input$mark_outliers)
    ggplotly(p, tooltip = c("x","y")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$disease_stats <- renderTable({
    desc_stats(df_full(), input$disease_indicator)
  }, bordered = TRUE, rownames = FALSE,
  style = sprintf("background:%s; color:#FFFFFF; font-size:12px; font-weight:500;", COL_CARD))
  
  output$disease_burden <- renderPlotly({
    cause_d <- df_full() %>%
      filter(str_detect(series_name, "Cause of death"),
             year >= yr()[1], year <= yr()[2])
    ggplotly(plot_disease_burden(cause_d), tooltip = c("x","y","color")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  # ── Health Events ─────────────────────────────────────────────────────────────
  healthevent_d <- reactive({ get_filtered(input$healthevent_indicator) })
  
  output$healthevent_trend <- renderPlotly({
    p <- plot_trend_academic(healthevent_d(), input$healthevent_indicator,
                             input$show_ci, input$show_loess,
                             input$show_lm, input$mark_outliers)
    ggplotly(p, tooltip = c("x","y")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$healthevent_stats <- renderTable({
    desc_stats(df_full(), input$healthevent_indicator)
  }, bordered = TRUE, rownames = FALSE,
  style = sprintf("background:%s; color:#FFFFFF; font-size:12px; font-weight:500;", COL_CARD))
  
  output$healthevent_yoy_table <- renderDT({
    df <- compute_yoy(df_full() %>% filter(year >= yr()[1], year <= yr()[2]),
                      input$healthevent_indicator)
    datatable(df, options = list(pageLength = 10, dom = "tp"), rownames = FALSE) %>%
      formatRound(c("Value","YoY Δ (%)"), digits = 3) %>%
      formatStyle("Dir", color = styleEqual(c("▲","▼","—"),
                                            c(COL_ACC2, COL_ACC3, COL_MUTED)))
  })
  
  # ── Healthcare ────────────────────────────────────────────────────────────────
  healthcare_d <- reactive({ get_filtered(input$healthcare_indicator) })
  
  output$healthcare_trend <- renderPlotly({
    p <- plot_trend_academic(healthcare_d(), input$healthcare_indicator,
                             input$show_ci, input$show_loess,
                             input$show_lm, input$mark_outliers)
    ggplotly(p, tooltip = c("x","y")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$healthcare_stats <- renderTable({
    desc_stats(df_full(), input$healthcare_indicator)
  }, bordered = TRUE, rownames = FALSE,
  style = sprintf("background:%s; color:#FFFFFF; font-size:12px; font-weight:500;", COL_CARD))
  
  # ── Comparative Analysis ──────────────────────────────────────────────────────
  output$multi_overlay <- renderPlotly({
    selected <- c(input$multi_ind1, input$multi_ind2, input$multi_ind3)
    selected <- selected[selected != ""]
    df <- df_full() %>% filter(year >= yr()[1], year <= yr()[2])
    p  <- plot_multi_normalised(df, selected)
    ggplotly(p, tooltip = c("x","y","color")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  output$corr_matrix <- renderPlotly({
    req(length(input$corr_cats) >= 1)
    df <- df_full() %>% filter(year >= yr()[1], year <= yr()[2])
    p  <- plot_corr_heatmap(df, input$corr_cats)
    ggplotly(p, tooltip = c("x","y","fill")) %>%
      layout(paper_bgcolor = COL_PANEL, plot_bgcolor = COL_CARD,
             font = list(color = COL_TXT))
  })
  
  # ── Data Explorer ─────────────────────────────────────────────────────────────
  output$data_table <- renderDT({
    datatable(
      df_full() %>% select(-category),
      options    = list(pageLength = 12, scrollX = TRUE,
                        dom = "Bfrtip", buttons = c("copy","csv","excel")),
      extensions = "Buttons",
      rownames   = FALSE
    )
  })
  
  output$quality_report <- renderDT({
    df_qr <- df_full() %>%
      filter(year >= yr()[1], year <= yr()[2]) %>%
      group_by(`Indicator` = series_name, Category = category) %>%
      summarise(
        `N obs`        = sum(!is.na(value)),
        `First yr`     = min(year, na.rm = TRUE),
        `Last yr`      = max(year, na.rm = TRUE),
        `Complete (%)`  = round(mean(!is.na(value)) * 100, 1),
        `Mean`         = round(mean(value, na.rm = TRUE), 3),
        `SD`           = round(sd(value,   na.rm = TRUE), 3),
        .groups = "drop"
      ) %>%
      arrange(desc(`Complete (%)`))
    
    datatable(df_qr, options = list(pageLength = 15, scrollX = TRUE),
              rownames = FALSE) %>%
      formatStyle("Complete (%)",
                  background         = styleColorBar(c(0, 100), COL_ACC2),
                  backgroundSize     = "98% 88%",
                  backgroundRepeat   = "no-repeat",
                  backgroundPosition = "center")
  })
  
  # ── Download Handlers ─────────────────────────────────────────────────────────
  make_jpeg_dl <- function(output_id, filename, plot_fn) {
    output[[output_id]] <- downloadHandler(
      filename = function() filename,
      content  = function(file) {
        ggsave(file, plot = plot_fn(), device = "jpeg",
               width = 10, height = 6, dpi = 300)
      }
    )
  }
  
  make_csv_dl <- function(output_id, filename, data_fn) {
    output[[output_id]] <- downloadHandler(
      filename = function() filename,
      content  = function(file) write.csv(data_fn(), file, row.names = FALSE)
    )
  }
  
  make_jpeg_dl("dl_demo_trend", "demographic_trend.jpg",
               function() plot_trend_academic(demo_d(), input$demo_indicator,
                                              input$show_ci, input$show_loess,
                                              input$show_lm, input$mark_outliers))
  make_csv_dl("dl_demo_csv", "demographic_data.csv", function() demo_d())
  
  make_jpeg_dl("dl_age_pyramid", "age_pyramid.jpg",
               function() {
                 dep <- df_full() %>%
                   filter(str_detect(series_name, "dependency ratio"),
                          year == max(year[!is.na(value)], na.rm = TRUE))
                 plot_age_structure(dep)
               })
  
  make_jpeg_dl("dl_disease_trend", "disease_trend.jpg",
               function() plot_trend_academic(disease_d(), input$disease_indicator,
                                              input$show_ci, input$show_loess,
                                              input$show_lm, input$mark_outliers))
  make_csv_dl("dl_disease_csv", "disease_data.csv", function() disease_d())
  
  make_jpeg_dl("dl_disease_burden", "disease_burden.jpg",
               function() {
                 cause_d <- df_full() %>%
                   filter(str_detect(series_name, "Cause of death"),
                          year >= yr()[1], year <= yr()[2])
                 plot_disease_burden(cause_d)
               })
  
  make_jpeg_dl("dl_healthevent_trend", "healthevent_trend.jpg",
               function() plot_trend_academic(healthevent_d(), input$healthevent_indicator,
                                              input$show_ci, input$show_loess,
                                              input$show_lm, input$mark_outliers))
  make_csv_dl("dl_healthevent_csv", "healthevent_data.csv", function() healthevent_d())
  
  make_jpeg_dl("dl_healthcare_trend", "healthcare_trend.jpg",
               function() plot_trend_academic(healthcare_d(), input$healthcare_indicator,
                                              input$show_ci, input$show_loess,
                                              input$show_lm, input$mark_outliers))
  make_csv_dl("dl_healthcare_csv", "healthcare_data.csv", function() healthcare_d())
  
  make_jpeg_dl("dl_multi_overlay", "multi_indicator_overlay.jpg",
               function() {
                 selected <- c(input$multi_ind1, input$multi_ind2, input$multi_ind3)
                 selected <- selected[selected != ""]
                 df <- df_full() %>% filter(year >= yr()[1], year <= yr()[2])
                 plot_multi_normalised(df, selected)
               })
  
  make_jpeg_dl("dl_corr_matrix", "correlation_matrix.jpg",
               function() {
                 df <- df_full() %>% filter(year >= yr()[1], year <= yr()[2])
                 plot_corr_heatmap(df, input$corr_cats)
               })
  
  output$download_data <- downloadHandler(
    filename = function() paste0("australia_health_data_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(df_full() %>% select(-category),
                                        file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)

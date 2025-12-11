# app.R - Dark-Neon Internship Feedback Dashboard (full corrected)
library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)
library(tidytext)
library(scales)

# -------------------------
# CONFIG
# -------------------------
default_path <- NULL

# neon palette
NEON_BG <- "#071220"
NEON_CARD <- "#0b1420"
NEON_TEXT <- "#E6F7FF"
NEON_ACCENT1 <- "#00FFF0"
NEON_ACCENT2 <- "#FF4D9E"
NEON_ACCENT3 <- "#9B7CFF"
NEON_MUTED <- "#68D1C6"

# -------------------------
# Safe CSV read + normalize
# -------------------------
safe_read <- function(path) {
  df <- read_csv(path, show_col_types = FALSE)
  names(df) <- names(df) %>%
    tolower() %>%
    str_replace_all("\\s+", "_") %>%
    str_replace_all("\\.", "_")
  df
}

# -------------------------
# sentiment + ngram helpers
# -------------------------
calc_sentiment_from_comments <- function(comments_vector) {
  if (length(comments_vector) == 0) return(list(overall = 0, words = tibble(), bigrams = tibble()))
  if (length(comments_vector) > 2000) comments_vector <- sample(comments_vector, 2000)
  tidy_text <- tibble(comments = comments_vector) %>%
    unnest_tokens(word, comments) %>%
    anti_join(tidytext::stop_words, by = "word")
  if (nrow(tidy_text) == 0) return(list(overall = 0, words = tibble(), bigrams = tibble()))
  afinn <- tidytext::get_sentiments("afinn")
  sent_scores <- tidy_text %>% inner_join(afinn, by = "word")
  overall <- ifelse(nrow(sent_scores) == 0, 0, mean(sent_scores$value, na.rm = TRUE))
  top_words <- tidy_text %>% count(word, sort = TRUE) %>% slice_max(n, n = 40, with_ties = FALSE)
  bigrams <- tibble(text = comments_vector) %>%
    unnest_tokens(bigram, text, token = "ngrams", n = 2) %>%
    separate(bigram, into = c("w1", "w2"), sep = " ") %>%
    filter(!w1 %in% tidytext::stop_words$word, !w2 %in% tidytext::stop_words$word) %>%
    mutate(bigram = paste(w1, w2)) %>%
    count(bigram, sort = TRUE)
  list(overall = overall, words = top_words, bigrams = bigrams)
}

# -------------------------
# UI (dark-neon) with sidebar fix - using tags$div instead of box() in sidebar
# -------------------------
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = span(style = "font-weight:700; color: white;", "Internship Feedback — Neon"), titleWidth = 320),
  dashboardSidebar(
    width = 320,
    tags$style(HTML(sprintf("
      .main-sidebar { background: linear-gradient(180deg, %s 0%%, %s 100%%) !important; }
      .sidebar .user-panel > .info { color: %s; }
      .sidebar .sidebar-menu > li > a { color: %s; }
      .sidebar .sidebar-menu > li > a:hover { color: %s; background: rgba(255,255,255,0.02); }
      .skin-black .main-header .navbar { background:%s; border-bottom: 1px solid rgba(255,255,255,0.04); }
    ", NEON_BG, NEON_CARD, NEON_TEXT, NEON_TEXT, NEON_ACCENT1, NEON_BG))),
    sidebarMenu(
      menuItem("Dashboard", tabName = "dash", icon = icon("tachometer-alt")),
      menuItem("Raw Table", tabName = "table", icon = icon("table")),
      menuItem("About", tabName = "about", icon = icon("info-circle"))
    ),
    hr(),
    fileInput("file1", "Upload cleaned CSV (optional)", accept = c(".csv")),
    actionButton("run_text", "Compute text analysis", icon = icon("play"), class = "btn-primary"),
    br(), br(),
    
    # ---------- sidebar controls replaced with tags$div (fixes blank strip) ----------
    tags$div(
      style = paste0(
        "padding:12px; margin-bottom:12px; border-radius:8px;",
        "background: linear-gradient(180deg, rgba(255,255,255,0.02), rgba(255,255,255,0.01));"
      ),
      tags$div(style = sprintf("color:%s; font-weight:700; margin-bottom:8px;", NEON_TEXT), "Plot controls"),
      selectInput("layout_preset", "Layout preset", choices = c("Compact", "Detailed", "Explorer"), selected = "Detailed"),
      checkboxGroupInput("plots_manual", "Show plots", choices = c(
        "Rating Distribution" = "rating_hist",
        "Avg Rating Over Time" = "rating_time",
        "Company Comparison" = "company_bar",
        "Violin/Box by Company" = "violin_box",
        "Treemap Company->Role" = "treemap",
        "Radar (company metrics)" = "radar",
        "ECDF (cumulative)" = "ecdf",
        "Corr Heatmap" = "corr",
        "Density per company" = "density",
        "Top Words" = "word_bar",
        "Top Bigrams" = "bigram_bar",
        "Hours vs Rating" = "hours_scatter",
        "Rating Heatmap" = "heatmap",
        "Recent Comments" = "comments_table"
      ), selected = c("rating_hist", "rating_time", "company_bar")),
      numericInput("top_n_words", "Top N words/bigrams", value = 20, min = 5, max = 100, step = 1),
      numericInput("top_n_companies", "Top N companies (for group plots)", value = 8, min = 3, max = 30, step = 1),
      checkboxInput("smooth_time", "Smooth time series", value = FALSE),
      conditionalPanel(condition = "input.smooth_time == true",
                       numericInput("smooth_window", "Smoothing window (months)", value = 3, min = 1, max = 12, step = 1)),
      selectInput("company_group_by", "Group by", choices = c("company", "department"), selected = "company")
    ),
    hr(),
    
    uiOutput("date_ui"),
    uiOutput("company_ui"),
    uiOutput("dept_ui"),
    uiOutput("role_ui"),
    actionButton("reset_filters", "Reset filters"),
    br(), br(),
    downloadButton("download_csv", "Download filtered CSV")
  ),
  
  dashboardBody(
    # Additional CSS fixes to avoid blank strip & z-index issues
    tags$head(
      tags$style(HTML(sprintf("
        body, .content-wrapper, .right-side, .main-sidebar { background: %s !important; color: %s; }
        .box { background: %s; border: 1px solid rgba(255,255,255,0.03); box-shadow: 0 10px 30px rgba(0,0,0,0.6); border-radius: 10px; color:%s; }
        .box .box-title { color:%s; font-weight:700; }
        .small-box { background: linear-gradient(90deg, rgba(255,255,255,0.02), rgba(255,255,255,0.01)); color:%s; border-radius:10px; }
        .main-header .logo { background: linear-gradient(90deg, %s, %s); }
        .dataTables_wrapper .dataTables_paginate .paginate_button { color: %s !important; }
        .control-label { color: %s; }
        .form-control, .selectize-control.single .selectize-input { background: rgba(255,255,255,0.02); color: %s; border: 1px solid rgba(255,255,255,0.03); }
        /* Fix for sidebar/content blank strip */
        .main-sidebar { z-index: 1050 !important; overflow-y: auto; min-width: 300px !important; max-width: 380px !important; }
        .content-wrapper { z-index: 100 !important; overflow-x: hidden !important; }
      ", NEON_BG, NEON_TEXT, NEON_CARD, NEON_TEXT, NEON_ACCENT1, NEON_TEXT, NEON_ACCENT1, NEON_ACCENT2, NEON_TEXT, NEON_TEXT, NEON_TEXT)))
    ),
    
    tabItems(
      tabItem(tabName = "dash",
              fluidRow(
                valueBoxOutput("vbox_count", width = 3),
                valueBoxOutput("vbox_avg_rating", width = 3),
                valueBoxOutput("vbox_sentiment", width = 3),
                valueBoxOutput("vbox_recommend", width = 3)
              ),
              fluidRow(
                column(width = 6, uiOutput("ui_rating_hist_box")),
                column(width = 6, uiOutput("ui_rating_time_box"))
              ),
              fluidRow(
                column(width = 6, uiOutput("ui_company_bar_box")),
                column(width = 6, uiOutput("ui_violin_box_box"))
              ),
              fluidRow(
                column(width = 6, uiOutput("ui_treemap_box")),
                column(width = 6, uiOutput("ui_radar_box"))
              ),
              fluidRow(
                column(width = 6, uiOutput("ui_ecdf_box")),
                column(width = 6, uiOutput("ui_corr_box"))
              ),
              fluidRow(
                column(width = 6, uiOutput("ui_density_box")),
                column(width = 6, uiOutput("ui_hours_scatter_box"))
              ),
              fluidRow(
                uiOutput("ui_word_bigram_box")
              ),
              fluidRow(
                uiOutput("ui_heatmap_box")
              ),
              fluidRow(
                uiOutput("ui_comments_table_box")
              ),
              fluidRow(
                box(title = "Debug - quick check (remove after)", width = 12, status = "warning",
                    verbatimTextOutput("debug_info"), DTOutput("debug_head"))
              )
      ),
      tabItem(tabName = "table",
              fluidRow(box(width = 12, DTOutput("full_table")))
      ),
      tabItem(tabName = "about",
              box(title = "About", width = 12,
                  p(style = sprintf("color:%s;", NEON_TEXT), "Internship Experience Feedback Dashboard - Dark Neon + many plots."),
                  p(style = sprintf("color:%s;", NEON_TEXT), "Upload your cleaned CSV or set default_path at top of app.R for auto-load."),
                  p(style = sprintf("color:%s;", NEON_TEXT), "Expected columns (case-insensitive): intern_id, name, department, company, role, start_date, end_date, overall_rating, hours_per_week, stipend, comments, would_recommend.")
              )
      )
    )
  )
)

# -------------------------
# Server
# -------------------------
server <- function(input, output, session) {
  
  # Layout preset behavior
  observeEvent(input$layout_preset, {
    preset <- input$layout_preset
    if (preset == "Compact") {
      updateCheckboxGroupInput(session, "plots_manual", selected = c("rating_hist", "company_bar", "word_bar"))
    } else if (preset == "Detailed") {
      updateCheckboxGroupInput(session, "plots_manual", selected = c("rating_hist", "rating_time", "company_bar", "violin_box", "ecdf", "corr", "word_bar", "hours_scatter"))
    } else if (preset == "Explorer") {
      updateCheckboxGroupInput(session, "plots_manual", selected = c("rating_hist", "rating_time", "company_bar", "violin_box", "treemap", "radar", "ecdf", "corr", "density", "word_bar", "bigram_bar", "hours_scatter", "heatmap", "comments_table"))
    }
  }, ignoreInit = TRUE)
  
  # Upload preview
  observeEvent(input$file1, {
    req(input$file1)
    try({
      cat("=== Uploaded file path ===\n"); print(input$file1$datapath)
      tmp <- read.csv(input$file1$datapath, nrows = 6, stringsAsFactors = FALSE, check.names = FALSE)
      cat("=== Column names in uploaded file ===\n"); print(colnames(tmp))
      cat("=== First rows preview ===\n"); print(tmp)
      showNotification("Uploaded file preview printed to Console (RStudio).", type = "message", duration = 4)
    }, silent = TRUE)
  })
  
  # Load data (upload or default)
  raw_data <- reactive({
    if (!is.null(input$file1)) {
      tryCatch({ safe_read(input$file1$datapath) }, error = function(e) { showNotification("Error reading uploaded file.", type = "error"); tibble() })
    } else if (!is.null(default_path) && file.exists(default_path)) {
      tryCatch({ safe_read(default_path) }, error = function(e) { showNotification("Error reading default_path.", type = "error"); tibble() })
    } else tibble()
  })
  
  # Data prep
  data_prep <- reactive({
    df <- raw_data()
    if (is.null(df) || nrow(df) == 0) return(tibble())
    names(df) <- names(df) %>% tolower() %>% str_replace_all("\\s+", "_") %>% str_replace_all("\\.", "_")
    colmap <- list(
      overall_rating = c("overall_rating","rating","rating_overall","overall","overallrating"),
      start_date = c("start_date","startdate","internship_start","date_start","from_date"),
      end_date = c("end_date","enddate","internship_end","date_end","to_date"),
      comments = c("comments","comment","feedback","feedback_text","remarks"),
      hours_per_week = c("hours_per_week","hours","work_hours","hours_week","hoursperweek"),
      company = c("company","company_name","employer","organization","org"),
      would_recommend = c("would_recommend","recommend","recommendation","would_you_recommend")
    )
    for (target in names(colmap)) {
      alts <- colmap[[target]]
      present <- intersect(tolower(names(df)), tolower(alts))
      if (length(present) > 0 && !(target %in% names(df))) {
        old <- names(df)[tolower(names(df)) == present[1]]
        names(df)[names(df) == old] <- target
      }
    }
    if ("start_date" %in% names(df)) df$start_date <- parse_date_time(df$start_date, orders = c("dmy","ymd","mdy","dmy HMS","ymd HMS"), quiet = TRUE)
    if ("end_date" %in% names(df)) df$end_date <- parse_date_time(df$end_date, orders = c("dmy","ymd","mdy","dmy HMS","ymd HMS"), quiet = TRUE)
    missing_both <- which(is.na(df$start_date) & is.na(df$end_date))
    if (length(missing_both) > 0) {
      for (i in missing_both) {
        start <- as_datetime("2023-01-01") + days(sample(0:600, 1))
        df$start_date[i] <- start; df$end_date[i] <- start + days(sample(30:90, 1))
      }
    }
    idx_end_missing <- which(!is.na(df$start_date) & is.na(df$end_date))
    if (length(idx_end_missing) > 0) df$end_date[idx_end_missing] <- df$start_date[idx_end_missing] + days(60)
    idx_start_missing <- which(is.na(df$start_date) & !is.na(df$end_date))
    if (length(idx_start_missing) > 0) df$start_date[idx_start_missing] <- df$end_date[idx_start_missing] - days(60)
    bad_order <- which(df$end_date < df$start_date)
    if (length(bad_order) > 0) df$end_date[bad_order] <- df$start_date[bad_order] + days(60)
    if ("overall_rating" %in% names(df)) df$overall_rating <- as.numeric(gsub("[^0-9.-]","", as.character(df$overall_rating)))
    if ("hours_per_week" %in% names(df)) df$hours_per_week <- as.numeric(gsub("[^0-9.-]","", as.character(df$hours_per_week)))
    if ("stipend" %in% names(df)) df$stipend <- as.numeric(gsub("[^0-9.-]","", as.character(df$stipend)))
    if ("comment" %in% names(df) && !("comments" %in% names(df))) df <- df %>% rename(comments = comment)
    if ("feedback" %in% names(df) && !("comments" %in% names(df))) df <- df %>% rename(comments = feedback)
    if ("comments" %in% names(df)) df$comments <- df$comments %>% replace_na("") %>% as.character() %>% str_squish()
    if ("start_date" %in% names(df) && "end_date" %in% names(df)) df$internship_duration_days <- as.integer(difftime(df$end_date, df$start_date, units = "days")) else df$internship_duration_days <- NA_integer_
    for (c in intersect(c("company","department","role","domain","work_mode","project_difficulty","mentor"), names(df))) {
      df[[c]] <- replace_na(as.character(df[[c]]), "Unknown")
    }
    if ("overall_rating" %in% names(df)) df$overall_rating <- ifelse(df$overall_rating %in% 1:5, df$overall_rating, NA_real_)
    if ("hours_per_week" %in% names(df)) df$hours_per_week <- ifelse(df$hours_per_week >= 5 & df$hours_per_week <= 100, df$hours_per_week, NA_real_)
    if ("stipend" %in% names(df)) df$stipend <- ifelse(df$stipend >= 0 & df$stipend <= 500000, df$stipend, NA_real_)
    if ("would_recommend" %in% names(df)) {
      df$would_recommend <- tolower(str_squish(as.character(df$would_recommend)))
      df$would_recommend <- case_when(
        df$would_recommend %in% c("yes","y","1","true","t") ~ "yes",
        df$would_recommend %in% c("no","n","0","false","f") ~ "no",
        TRUE ~ NA_character_
      )
    }
    df
  })
  
  # Dynamic UI inputs
  output$date_ui <- renderUI({
    df <- data_prep()
    if (is.null(df) || nrow(df) == 0) dateRangeInput("date_range", "Filter by start date", start = Sys.Date() - 365, end = Sys.Date()) else {
      min_date <- min(df$start_date, na.rm = TRUE); max_date <- max(df$start_date, na.rm = TRUE)
      dateRangeInput("date_range", "Filter by start date", start = min_date, end = max_date)
    }
  })
  
  output$company_ui <- renderUI({
    df <- data_prep()
    choices <- if (is.null(df) || !"company" %in% names(df)) c("All") else c("All", sort(unique(na.omit(df$company))))
    selectInput("company", "Company", choices = choices, selected = "All", multiple = TRUE)
  })
  output$dept_ui <- renderUI({
    df <- data_prep()
    choices <- if (is.null(df) || !"department" %in% names(df)) c("All") else c("All", sort(unique(na.omit(df$department))))
    selectInput("department", "Department", choices = choices, selected = "All", multiple = TRUE)
  })
  output$role_ui <- renderUI({
    df <- data_prep()
    choices <- if (is.null(df) || !"role" %in% names(df)) c("All") else c("All", sort(unique(na.omit(df$role))))
    selectInput("role", "Role", choices = choices, selected = "All", multiple = TRUE)
  })
  
  # Filtered dataset
  filtered <- reactive({
    df <- data_prep()
    if (is.null(df) || nrow(df) == 0) return(tibble())
    if (!is.null(input$date_range)) {
      dr <- input$date_range
      if (!is.null(dr[1]) && !is.null(dr[2]) && "start_date" %in% names(df)) {
        df <- df %>% filter(!is.na(start_date) & start_date >= as_date(dr[1]) & start_date <= as_date(dr[2]))
      }
    }
    if (!is.null(input$company) && !("All" %in% input$company)) df <- df %>% filter(company %in% input$company)
    if (!is.null(input$department) && !("All" %in% input$department)) df <- df %>% filter(department %in% input$department)
    if (!is.null(input$role) && !("All" %in% input$role)) df <- df %>% filter(role %in% input$role)
    df
  })
  
  # -------------------------
  # Text analysis (heavy)
  # -------------------------
  text_analysis <- eventReactive(input$run_text, {
    df <- filtered()
    req(df)
    if (nrow(df) == 0) return(list(overall = 0, words = tibble(), bigrams = tibble()))
    withProgress(message = "Computing text analysis...", value = 0, {
      incProgress(0.2, detail = "Collecting comments")
      comments <- df$comments[!is.na(df$comments) & df$comments != ""]
      if (length(comments) == 0) return(list(overall = 0, words = tibble(), bigrams = tibble()))
      incProgress(0.4, detail = "Tokenizing & removing stopwords")
      if (length(comments) > 2000) comments <- sample(comments, 2000)
      res <- calc_sentiment_from_comments(comments)
      incProgress(1, detail = "Done")
      res
    })
  }, ignoreNULL = TRUE)
  
  # -------------------------
  # KPI boxes (fixed)
  # -------------------------
  rating_spark <- reactive({
    df <- filtered()
    if (is.null(df) || !"start_date" %in% names(df)) return(NULL)
    ts <- df %>% mutate(month = floor_date(start_date, "month")) %>%
      group_by(month) %>% summarise(avg = mean(overall_rating, na.rm = TRUE), .groups = "drop") %>% arrange(month)
    ts
  })
  
  output$vbox_count <- renderValueBox({
    df <- filtered()
    valueBox(value = ifelse(nrow(df) > 0, nrow(df), 0),
             subtitle = "Responses",
             icon = icon("users"),
             color = "aqua")
  })
  
  output$vbox_avg_rating <- renderValueBox({
    df <- filtered()
    val <- round(mean(df$overall_rating, na.rm = TRUE), 2)
    valueBox(value = ifelse(is.na(val), "N/A", val),
             subtitle = "Avg Rating",
             icon = icon("star"),
             color = "yellow")
  })
  
  output$vbox_sentiment <- renderValueBox({
    res <- text_analysis()
    val <- if (is.null(res)) NA_real_ else round(res$overall, 2)
    valueBox(value = ifelse(is.na(val), "N/A", val),
             subtitle = "Sentiment (AFINN)",
             icon = icon("face-smile"),
             color = "olive")
  })
  
  output$vbox_recommend <- renderValueBox({
    df <- filtered()
    if (!("would_recommend" %in% names(df))) {
      valueBox("N/A", "Recommend Rate", icon = icon("thumbs-up"), color = "green")
    } else {
      rec_rate <- mean(df$would_recommend == "yes", na.rm = TRUE) * 100
      valueBox(value = ifelse(is.na(rec_rate), "N/A", paste0(round(rec_rate, 1), "%")),
               subtitle = "Recommend Rate",
               icon = icon("thumbs-up"),
               color = "green")
    }
  })
  
  # -------------------------
  # Conditional UI boxes
  # -------------------------
  output$ui_rating_hist_box <- renderUI({
    if (is.null(input$plots_manual) || !("rating_hist" %in% input$plots_manual)) {
      box(title = "Rating Distribution (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Rating Distribution", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("rating_hist", height = "320px"))
  })
  
  output$ui_rating_time_box <- renderUI({
    if (is.null(input$plots_manual) || !("rating_time" %in% input$plots_manual)) {
      box(title = "Avg Rating Over Time (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Avg Rating Over Time", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("rating_time", height = "320px"))
  })
  
  output$ui_company_bar_box <- renderUI({
    if (is.null(input$plots_manual) || !("company_bar" %in% input$plots_manual)) {
      box(title = "Company Comparison (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Company Comparison (Avg Rating)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("company_bar", height = "320px"))
  })
  
  output$ui_violin_box_box <- renderUI({
    if (is.null(input$plots_manual) || !("violin_box" %in% input$plots_manual)) {
      box(title = "Violin/Box (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Violin + Boxplot by Company (Top N)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("violin_box", height = "360px"))
  })
  
  output$ui_treemap_box <- renderUI({
    if (is.null(input$plots_manual) || !("treemap" %in% input$plots_manual)) {
      box(title = "Treemap (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Treemap: Company → Role", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("treemap", height = "360px"))
  })
  
  output$ui_radar_box <- renderUI({
    if (is.null(input$plots_manual) || !("radar" %in% input$plots_manual)) {
      box(title = "Radar (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Radar: Company metrics (Top N)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("radar", height = "360px"))
  })
  
  output$ui_ecdf_box <- renderUI({
    if (is.null(input$plots_manual) || !("ecdf" %in% input$plots_manual)) {
      box(title = "ECDF (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Cumulative Distribution (Ratings)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("ecdf", height = "320px"))
  })
  
  output$ui_corr_box <- renderUI({
    if (is.null(input$plots_manual) || !("corr" %in% input$plots_manual)) {
      box(title = "Corr Heatmap (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Correlation Heatmap", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("corr", height = "320px"))
  })
  
  output$ui_density_box <- renderUI({
    if (is.null(input$plots_manual) || !("density" %in% input$plots_manual)) {
      box(title = "Density (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Density per Company (overlay)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("density", height = "360px"))
  })
  
  output$ui_hours_scatter_box <- renderUI({
    if (is.null(input$plots_manual) || !("hours_scatter" %in% input$plots_manual)) {
      box(title = "Hours vs Rating (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Hours vs Rating", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("hours_scatter", height = "320px"))
  })
  
  output$ui_word_bigram_box <- renderUI({
    show_word <- !is.null(input$plots_manual) && ("word_bar" %in% input$plots_manual)
    show_bigram <- !is.null(input$plots_manual) && ("bigram_bar" %in% input$plots_manual)
    if (!show_word && !show_bigram) {
      box(title = "Text Insights (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else {
      box(title = "Top Words & Bigrams (Click Compute)", status = "primary", solidHeader = TRUE, width = 12,
          fluidRow(column(width = 6, plotlyOutput("word_bar", height = "280px")),
                   column(width = 6, plotlyOutput("bigram_bar", height = "280px"))),
          verbatimTextOutput("sentiment_summary"))
    }
  })
  
  output$ui_heatmap_box <- renderUI({
    if (is.null(input$plots_manual) || !("heatmap" %in% input$plots_manual)) {
      box(title = "Rating Heatmap (hidden)", status = "primary", solidHeader = TRUE, width = 12, p("Hidden"))
    } else box(title = "Rating Heatmap (Company x Month)", status = "primary", solidHeader = TRUE, width = 12, plotlyOutput("heatmap", height = "380px"))
  })
  
  output$ui_comments_table_box <- renderUI({
    if (is.null(input$plots_manual) || !("comments_table" %in% input$plots_manual)) return(NULL)
    box(title = "Recent Comments", width = 12, status = "primary", solidHeader = TRUE, DTOutput("comments_table"))
  })
  
  # -------------------------
  # plotly dark layout helper
  plotly_dark_layout <- function(p, title = NULL) {
    p %>% layout(title = list(text = title, font = list(color = NEON_TEXT)),
                 paper_bgcolor = NEON_BG, plot_bgcolor = NEON_BG,
                 font = list(color = NEON_TEXT),
                 xaxis = list(color = NEON_TEXT), yaxis = list(color = NEON_TEXT),
                 legend = list(font = list(color = NEON_TEXT)))
  }
  
  # -------------------------
  # Basic plots
  # -------------------------
  output$rating_hist <- renderPlotly({
    req(input$plots_manual)
    if (!("rating_hist" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !"overall_rating" %in% names(df)) return(plot_ly() %>% layout(title = "No rating data"))
    d <- df %>% filter(!is.na(overall_rating))
    p <- plot_ly(data = d, x = ~overall_rating, type = "histogram",
                 xbins = list(start = 0.5, end = 5.5, size = 1),
                 marker = list(color = NEON_ACCENT1, line = list(color = "rgba(255,255,255,0.05)", width = 0.5)))
    plotly_dark_layout(p, "Rating Distribution")
  })
  
  output$rating_time <- renderPlotly({
    req(input$plots_manual)
    if (!("rating_time" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !"start_date" %in% names(df)) return(plot_ly() %>% layout(title = "No monthly data"))
    ts <- df %>% mutate(month = floor_date(start_date, "month")) %>%
      group_by(month) %>% summarise(avg_rating = mean(overall_rating, na.rm = TRUE), responses = n(), .groups = "drop") %>%
      arrange(month)
    if (nrow(ts) == 0) return(plot_ly() %>% layout(title = "No monthly data"))
    if (isTRUE(input$smooth_time) && !is.null(input$smooth_window) && input$smooth_window > 1) {
      w <- as.integer(input$smooth_window)
      ts <- ts %>% mutate(avg_rating_smooth = as.numeric(stats::filter(avg_rating, rep(1/w, w), sides = 2)))
      y_val <- ifelse(!is.na(ts$avg_rating_smooth), ts$avg_rating_smooth, ts$avg_rating)
      p <- plot_ly(ts, x = ~month, y = ~y_val, type = "scatter", mode = "lines+markers",
                   line = list(color = NEON_ACCENT2), marker = list(color = NEON_ACCENT2))
    } else {
      p <- plot_ly(ts, x = ~month, y = ~avg_rating, type = "scatter", mode = "lines+markers",
                   line = list(color = NEON_ACCENT1), marker = list(color = NEON_ACCENT1))
    }
    plotly_dark_layout(p, "Avg Rating Over Time")
  })
  
  output$company_bar <- renderPlotly({
    req(input$plots_manual)
    if (!("company_bar" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(plot_ly() %>% layout(title = "No data"))
    group_by_col <- ifelse(!is.null(input$company_group_by) && input$company_group_by %in% c("company","department"), input$company_group_by, "company")
    if (!(group_by_col %in% names(df))) return(plot_ly() %>% layout(title = paste0(group_by_col, " missing")))
    comp <- df %>% group_by(.data[[group_by_col]]) %>% summarise(avg_rating = mean(overall_rating, na.rm = TRUE), n = n(), .groups = "drop") %>% arrange(avg_rating)
    p <- plot_ly(comp, x = ~avg_rating, y = ~reorder(.data[[group_by_col]], avg_rating), type = "bar", orientation = "h",
                 marker = list(color = NEON_ACCENT3), text = ~paste("n:", n), hoverinfo = "x+y+text")
    plotly_dark_layout(p, paste0("Avg Rating by ", stringr::str_to_title(group_by_col)))
  })
  
  # -------------------------
  # NEW: Violin + Boxplot by company (top N)
  # -------------------------
  output$violin_box <- renderPlotly({
    req(input$plots_manual)
    if (!("violin_box" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !"overall_rating" %in% names(df) || !"company" %in% names(df)) return(plot_ly() %>% layout(title = "No data"))
    topn <- input$top_n_companies %||% 8
    companies <- df %>% count(company, sort = TRUE) %>% slice_max(n, n = topn) %>% pull(company)
    d <- df %>% filter(company %in% companies, !is.na(overall_rating))
    if (nrow(d) == 0) return(plot_ly() %>% layout(title = "No data"))
    p <- plot_ly()
    cols <- c(NEON_ACCENT1, NEON_ACCENT2, NEON_ACCENT3, NEON_MUTED)
    j <- 1
    for (comp in unique(d$company)) {
      sub <- d %>% filter(company == comp)
      col <- cols[(j-1) %% length(cols) + 1]
      p <- add_trace(p, type = 'violin', y = sub$overall_rating, name = comp, box = list(visible = TRUE), meanline = list(visible = TRUE),
                     line = list(color = col), fillcolor = paste0(col, "22"), marker = list(color = col), side = 'negative', width = 0.6)
      j <- j + 1
    }
    plotly_dark_layout(p, paste0("Violin + Boxplot — top ", topn, " companies"))
  })
  
  # -------------------------
  # NEW: Treemap Company -> Role
  # -------------------------
  output$treemap <- renderPlotly({
    req(input$plots_manual)
    if (!("treemap" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(plot_ly() %>% layout(title = "No data"))
    if (!("company" %in% names(df)) || !("role" %in% names(df))) return(plot_ly() %>% layout(title = "company/role missing"))
    t <- df %>% group_by(company, role) %>% summarise(count = n(), .groups = "drop")
    p <- plot_ly(
      t,
      type = "treemap",
      labels = ~role,
      parents = ~company,
      values = ~count,
      textinfo = "label+value"
    )
    plotly_dark_layout(p, "Treemap: Company → Role")
  })
  
  # -------------------------
  # NEW: Radar / Polar for top N companies (avg rating, avg hours, recommend%)
  # -------------------------
  output$radar <- renderPlotly({
    req(input$plots_manual)
    if (!("radar" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(plot_ly() %>% layout(title = "No data"))
    if (!("company" %in% names(df))) return(plot_ly() %>% layout(title = "company missing"))
    topn <- input$top_n_companies %||% 5
    companies <- df %>% count(company, sort = TRUE) %>% slice_max(n, n = topn) %>% pull(company)
    metrics <- df %>% filter(company %in% companies) %>%
      group_by(company) %>%
      summarise(avg_rating = mean(overall_rating, na.rm = TRUE),
                avg_hours = mean(hours_per_week, na.rm = TRUE),
                rec_rate = mean(would_recommend == "yes", na.rm = TRUE) * 5,
                .groups = "drop")
    if (nrow(metrics) == 0) return(plot_ly() %>% layout(title = "No data"))
    max_hours <- max(metrics$avg_hours, na.rm = TRUE)
    metrics <- metrics %>% mutate(avg_hours_scaled = ifelse(is.na(avg_hours), 0, (avg_hours / (max_hours %||% 1)) * 5))
    categories <- c("Avg Rating","Avg Hours (scaled)","Recommend (scaled)")
    p <- plot_ly(type = 'scatterpolar', fill = 'toself')
    for (i in seq_len(nrow(metrics))) {
      vals <- c(metrics$avg_rating[i], metrics$avg_hours_scaled[i], metrics$rec_rate[i])
      p <- add_trace(p, r = vals, theta = categories, name = metrics$company[i],
                     marker = list(symbol = 'circle'), line = list(width = 2))
    }
    p %>% layout(polar = list(bgcolor = NEON_BG, radialaxis = list(range = list(0,5), tickfont = list(color = NEON_TEXT))),
                 paper_bgcolor = NEON_BG, font = list(color = NEON_TEXT))
  })
  
  # -------------------------
  # NEW: ECDF (cumulative) for ratings comparing top companies
  # -------------------------
  output$ecdf <- renderPlotly({
    req(input$plots_manual)
    if (!("ecdf" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !"overall_rating" %in% names(df) || !"company" %in% names(df)) return(plot_ly() %>% layout(title = "No data"))
    topn <- input$top_n_companies %||% 6
    companies <- df %>% count(company, sort = TRUE) %>% slice_max(n, n = topn) %>% pull(company)
    d <- df %>% filter(company %in% companies & !is.na(overall_rating))
    p <- plot_ly()
    cols <- c(NEON_ACCENT1, NEON_ACCENT2, NEON_ACCENT3, NEON_MUTED)
    j <- 1
    for (comp in companies) {
      sub <- sort(d$overall_rating[d$company == comp])
      if (length(sub) < 2) next
      yvals <- ecdf(sub)(sub)
      p <- add_trace(p, x = sub, y = yvals, type = 'scatter', mode = 'lines', name = comp,
                     line = list(color = cols[(j-1) %% length(cols) + 1]), opacity = 0.9)
      j <- j + 1
    }
    plotly_dark_layout(p, "ECDF: Cumulative Rating distribution")
  })
  
  # -------------------------
  # NEW: Correlation heatmap for numeric vars
  # -------------------------
  num_impute_or_na <- function(dfnums) {
    dfnums[] <- lapply(dfnums, function(x) { if (all(is.na(x))) return(rep(0, length(x))) else return(x) })
    dfnums
  }
  
  output$corr <- renderPlotly({
    req(input$plots_manual)
    if (!("corr" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(plot_ly() %>% layout(title = "No data"))
    nums <- df %>% select(any_of(c("overall_rating","hours_per_week","stipend","internship_duration_days"))) %>% select_if(~any(!is.na(.)))
    if (ncol(nums) < 2) return(plot_ly() %>% layout(title = "Not enough numeric columns"))
    M <- cor(num_impute_or_na(nums), use = "pairwise.complete.obs")
    plot_ly(x = colnames(M), y = rownames(M), z = M, type = "heatmap", colorscale = list(c(0,'#041022'), c(0.5,NEON_ACCENT3), c(1,NEON_ACCENT1))) %>%
      layout(title = list(text = "Correlation heatmap", font = list(color = NEON_TEXT)))
  })
  
  # -------------------------
  # NEW: Density overlay per company (approx ridgeline)
  # -------------------------
  output$density <- renderPlotly({
    req(input$plots_manual)
    if (!("density" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !"overall_rating" %in% names(df) || !"company" %in% names(df)) return(plot_ly() %>% layout(title = "No data"))
    topn <- input$top_n_companies %||% 6
    companies <- df %>% count(company, sort = TRUE) %>% slice_max(n, n = topn) %>% pull(company)
    d <- df %>% filter(company %in% companies & !is.na(overall_rating))
    p <- plot_ly()
    cols <- c(NEON_ACCENT1, NEON_ACCENT2, NEON_ACCENT3, NEON_MUTED)
    j <- 1
    for (comp in companies) {
      sub <- d$overall_rating[d$company == comp]
      if (length(sub) < 3) next
      dens <- density(sub, from = 0.5, to = 5.5)
      p <- add_trace(p, x = dens$x, y = dens$y + (j-1)*max(dens$y)*1.2, type = 'scatter', mode = 'lines', fill = "tozeroy",
                     name = comp, line = list(color = cols[(j-1) %% length(cols) + 1]), fillcolor = paste0(cols[(j-1) %% length(cols) + 1], "40"), opacity = 0.6)
      j <- j + 1
    }
    plotly_dark_layout(p, "Density overlay (approx ridgeline) by company")
  })
  
  # -------------------------
  # Word & bigram bars
  # -------------------------
  output$word_bar <- renderPlotly({
    req(input$plots_manual)
    if (!("word_bar" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    res <- text_analysis()
    if (is.null(res) || nrow(res$words) == 0) return(plot_ly() %>% layout(title = "No words / Compute text analysis"))
    topn <- res$words %>% slice_max(n, n = min(nrow(res$words), input$top_n_words), with_ties = FALSE)
    p <- plot_ly(topn, x = ~n, y = ~reorder(word, n), type = "bar", orientation = "h", marker = list(color = NEON_ACCENT1))
    plotly_dark_layout(p, "Top Words")
  })
  
  output$bigram_bar <- renderPlotly({
    req(input$plots_manual)
    if (!("bigram_bar" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    res <- text_analysis()
    if (is.null(res) || nrow(res$bigrams) == 0) return(plot_ly() %>% layout(title = "No bigrams / Compute text analysis"))
    topb <- res$bigrams %>% slice_max(n, n = min(nrow(res$bigrams), input$top_n_words), with_ties = FALSE)
    p <- plot_ly(topb, x = ~n, y = ~reorder(bigram, n), type = "bar", orientation = "h", marker = list(color = NEON_ACCENT2))
    plotly_dark_layout(p, "Top Bigrams")
  })
  
  output$sentiment_summary <- renderPrint({
    res <- text_analysis()
    if (is.null(res) || nrow(res$words) == 0) {
      cat("Click 'Compute text analysis' to run.\n")
    } else {
      cat("Avg sentiment (AFINN) per-word:", round(res$overall, 3), "\nTop words:\n")
      print(head(res$words, input$top_n_words))
    }
  })
  
  # -------------------------
  # Hours scatter & heatmap & comments
  # -------------------------
  output$hours_scatter <- renderPlotly({
    req(input$plots_manual)
    if (!("hours_scatter" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0 || !("hours_per_week" %in% names(df)) || !("overall_rating" %in% names(df))) return(plot_ly() %>% layout(title = "No data"))
    d <- df %>% filter(!is.na(hours_per_week) & !is.na(overall_rating))
    p <- plot_ly(d, x = ~hours_per_week, y = ~overall_rating, type = "scatter", mode = "markers",
                 marker = list(color = NEON_MUTED, size = 8, opacity = 0.8),
                 text = ~paste0(name, "<br>Company: ", company), hoverinfo = "text")
    plotly_dark_layout(p, "Hours per Week vs Rating")
  })
  
  output$heatmap <- renderPlotly({
    req(input$plots_manual)
    if (!("heatmap" %in% input$plots_manual)) return(plot_ly() %>% layout(title = "Not selected"))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(plot_ly() %>% layout(title = "No data"))
    group_col <- ifelse(!is.null(input$company_group_by) && input$company_group_by %in% c("company","department"), input$company_group_by, "company")
    if (!(group_col %in% names(df))) return(plot_ly() %>% layout(title = paste0(group_col, " missing")))
    ts <- df %>% mutate(month = floor_date(start_date, "month")) %>%
      group_by(.data[[group_col]], month) %>%
      summarise(avg_rating = mean(overall_rating, na.rm = TRUE), .groups = "drop")
    if (nrow(ts) == 0) return(plot_ly() %>% layout(title = "No data"))
    mat <- ts %>% pivot_wider(names_from = month, values_from = avg_rating)
    if (ncol(mat) <= 1) return(plot_ly() %>% layout(title = "Not enough months for heatmap"))
    x <- names(mat)[-1]; y <- mat[[1]]; z <- as.matrix(mat[,-1])
    p <- plot_ly(x = x, y = y, z = z, type = "heatmap", colorscale = list(c(0,'#021625'), c(0.3,NEON_ACCENT3), c(1,NEON_ACCENT1)))
    plotly_dark_layout(p, paste0("Rating Heatmap (", stringr::str_to_title(group_col), " x Month)"))
  })
  
  output$comments_table <- renderDT({
    req(input$plots_manual)
    if (!("comments_table" %in% input$plots_manual)) return(datatable(tibble(message = "Not selected")))
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(datatable(tibble(message = "No data loaded")))
    cols <- intersect(c("intern_id","name","company","department","role","start_date","overall_rating","comments"), names(df))
    datatable(df %>% select(all_of(cols)) %>% arrange(desc(start_date)), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$full_table <- renderDT({
    df <- filtered()
    if (is.null(df) || nrow(df) == 0) return(datatable(tibble(message = "No data loaded")))
    datatable(df, options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$download_csv <- downloadHandler(
    filename = function() { paste0("filtered_intern_feedback_", Sys.Date(), ".csv") },
    content = function(file) { write_csv(filtered(), file) }
  )
  
  # Debug
  output$debug_info <- renderPrint({
    df <- data_prep()
    if (is.null(df) || nrow(df) == 0) { cat("No data loaded.\n"); return() }
    cat("Rows:", nrow(df), "\nCols:", ncol(df), "\nColumns:\n"); print(names(df))
    if ("start_date" %in% names(df)) cat("\nStart date range:", as.character(min(df$start_date, na.rm = TRUE)), "to", as.character(max(df$start_date, na.rm = TRUE)), "\n")
    if ("overall_rating" %in% names(df)) { cat("\nRating summary:\n"); print(summary(df$overall_rating)) }
  })
  output$debug_head <- DT::renderDT({
    df <- data_prep()
    if (is.null(df) || nrow(df) == 0) return(datatable(tibble(message = "No data loaded")))
    datatable(head(df, 10), options = list(pageLength = 5, scrollX = TRUE))
  })
  
  # Reset filters
  observeEvent(input$reset_filters, {
    df <- data_prep()
    if (!is.null(df) && nrow(df) > 0) {
      updateDateRangeInput(session, "date_range", start = min(df$start_date, na.rm = TRUE), end = max(df$start_date, na.rm = TRUE))
    } else updateDateRangeInput(session, "date_range", start = Sys.Date() - 365, end = Sys.Date())
    updateSelectInput(session, "company", selected = "All")
    updateSelectInput(session, "department", selected = "All")
    updateSelectInput(session, "role", selected = "All")
  })
  
}

# Run app
shinyApp(ui = ui, server = server)


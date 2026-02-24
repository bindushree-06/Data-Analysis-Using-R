# ============================================================
#  ShopCompare - Real Dataset Product Comparison Dashboard
#  Datasets loaded automatically from subfolders:
#    amazon/amazon.csv
#    flipkart/flipkart_com-ecommerce_sample.csv
#    myntra/myntra202305041052.csv
# ============================================================
# Set working directory to the folder where app.R is located
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)
library(stringr)
library(scales)

# ============================================================
#  HARDCODED FILE PATHS  (matches your folder structure)
# ============================================================
AMAZON_PATH   <- "amazon/amazon.csv"
FLIPKART_PATH <- "flipkart/flipkart_com-ecommerce_sample.csv"
MYNTRA_PATH   <- "myntra/myntra202305041052.csv"

# ============================================================
#  CLEANING HELPERS
# ============================================================
clean_price <- function(x) {
  x <- as.character(x)
  x <- gsub("[₹,\\$\\s]", "", x)
  x <- gsub("%", "", x)
  suppressWarnings(as.numeric(x))
}

clean_rating <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9\\.]", "", x)
  r <- suppressWarnings(as.numeric(x))
  r[r > 5] <- NA
  r
}

clean_count <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  suppressWarnings(as.numeric(x))
}

extract_first_url <- function(x) {
  x <- as.character(x)
  m <- regexpr("https?://[^,\\]\\\" ]+", x, perl = TRUE)
  out <- ifelse(m > 0, regmatches(x, m), "")
  out[is.na(out)] <- ""
  out
}

detect_image_col <- function(cols) {
  intersect(c("image_url", "img_link", "image", "images", "image_urls",
              "product_images", "thumbnail", "thumbnail_url"), cols)[1]
}

# ============================================================
#  LOAD FUNCTIONS
# ============================================================

load_amazon <- function() {
  df <- read.csv(AMAZON_PATH, stringsAsFactors = FALSE,
                 na.strings = c("", "NA", "N/A"))
  df %>%
    transmute(
      Platform      = "Amazon",
      product_name  = product_name,
      category      = coalesce(category, "Unknown"),
      actual_price  = clean_price(coalesce(as.character(actual_price), "0")),
      selling_price = clean_price(coalesce(as.character(discounted_price), as.character(actual_price), "0")),
      discount_pct  = clean_price(coalesce(as.character(discount_percentage), "0")),
      rating        = clean_rating(coalesce(as.character(rating), "0")),
      rating_count  = clean_count(coalesce(as.character(rating_count), "0")),
      description   = coalesce(about_product, ""),
      image_url     = coalesce(as.character(img_link), "")
    ) %>%
    filter(!is.na(product_name), !is.na(selling_price), selling_price > 0)
}

load_flipkart <- function() {
  df <- read.csv(FLIPKART_PATH, stringsAsFactors = FALSE,
                 na.strings = c("", "NA", "N/A"))
  df %>%
    transmute(
      Platform      = "Flipkart",
      product_name  = product_name,
      category      = gsub('\\["|"\\]|"', "",
                           sapply(strsplit(
                             coalesce(product_category_tree, "Unknown"), ">>"),
                             function(x) trimws(x[1]))),
      actual_price  = clean_price(coalesce(as.character(retail_price), "0")),
      selling_price = clean_price(coalesce(as.character(discounted_price), as.character(retail_price), "0")),
      discount_pct  = ifelse(actual_price > 0,
                             round((1 - selling_price / actual_price) * 100, 1), 0),
      rating        = clean_rating(coalesce(as.character(overall_rating), as.character(product_rating), "0")),
      rating_count  = 0,
      description   = coalesce(description, ""),
      image_url     = extract_first_url(coalesce(as.character(image), ""))
    ) %>%
    filter(!is.na(product_name), !is.na(selling_price), selling_price > 0)
}

load_myntra <- function() {
  df <- read.csv(MYNTRA_PATH, stringsAsFactors = FALSE,
                 na.strings = c("", "NA", "N/A"))
  cols <- tolower(names(df))
  names(df) <- cols

  name_col   <- intersect(c("product_name","name","productname","title"), cols)[1]
  price_col  <- intersect(c("price","selling_price","discounted_price","sellingprice"), cols)[1]
  mrp_col    <- intersect(c("mrp","actual_price","originalprice","retail_price"), cols)[1]
  rating_col <- intersect(c("rating","ratings","avg_rating"), cols)[1]
  rcount_col <- intersect(c("rating_count","reviews","no_of_ratings","ratingcount"), cols)[1]
  cat_col    <- intersect(c("category","primary_category","producttype","type"), cols)[1]
  img_col    <- detect_image_col(cols)

  if (is.na(name_col))  stop("Cannot detect product name column in Myntra CSV")
  if (is.na(price_col)) price_col <- mrp_col
  if (is.na(mrp_col))   mrp_col   <- price_col

  df %>%
    transmute(
      Platform      = "Myntra",
      product_name  = .data[[name_col]],
      category      = if (!is.na(cat_col)) .data[[cat_col]] else "Fashion",
      actual_price  = clean_price(.data[[mrp_col]]),
      selling_price = clean_price(.data[[price_col]]),
      discount_pct  = ifelse(actual_price > 0,
                             round((1 - selling_price / actual_price) * 100, 1), 0),
      rating        = if (!is.na(rating_col)) clean_rating(.data[[rating_col]]) else NA_real_,
      rating_count  = if (!is.na(rcount_col)) clean_count(.data[[rcount_col]]) else 0L,
      description   = "",
      image_url     = if (!is.na(img_col)) extract_first_url(.data[[img_col]]) else ""
    ) %>%
    filter(!is.na(product_name), !is.na(selling_price), selling_price > 0)
}

# ============================================================
#  LOAD ALL DATA AT STARTUP
# ============================================================
message("Loading Amazon data...")
amazon_data <- tryCatch(load_amazon(),
  error = function(e) { message("Amazon load error: ", e$message); NULL })

message("Loading Flipkart data...")
flipkart_data <- tryCatch(load_flipkart(),
  error = function(e) { message("Flipkart load error: ", e$message); NULL })

message("Loading Myntra data...")
myntra_data <- tryCatch(load_myntra(),
  error = function(e) { message("Myntra load error: ", e$message); NULL })

all_data <- bind_rows(amazon_data, flipkart_data, myntra_data)
message("Total products loaded: ", nrow(all_data))

# ============================================================
#  SEARCH & SCORING
# ============================================================
filter_products <- function(query, platforms) {
  all_data %>%
    filter(Platform %in% platforms) %>%
    filter(str_detect(tolower(product_name), fixed(tolower(query))))
}

search_products <- function(query, platforms) {
  filter_products(query, platforms) %>%
    group_by(Platform) %>%
    summarise(
      Match_Count   = n(),
      Avg_Price     = round(mean(selling_price, na.rm = TRUE), 0),
      Min_Price     = round(min(selling_price,  na.rm = TRUE), 0),
      Max_Price     = round(max(selling_price,  na.rm = TRUE), 0),
      Avg_MRP       = round(mean(actual_price,  na.rm = TRUE), 0),
      Avg_Discount  = round(mean(discount_pct,  na.rm = TRUE), 1),
      Avg_Rating    = round(mean(rating,         na.rm = TRUE), 2),
      Total_Reviews = sum(rating_count,          na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(Match_Count > 0)
}

compute_score <- function(df) {
  df %>%
    mutate(
      price_score    = 100 - (Avg_Price / max(Avg_Price, na.rm = TRUE) * 100),
      rating_score   = (replace_na(Avg_Rating, 0) / 5) * 100,
      discount_score = replace_na(Avg_Discount, 0),
      match_score    = (Match_Count / max(Match_Count)) * 100,
      review_score   = ifelse(max(Total_Reviews) > 0,
                              (Total_Reviews / max(Total_Reviews)) * 100, 50),
      TOTAL_SCORE    = round(
        price_score    * 0.30 +
        rating_score   * 0.30 +
        discount_score * 0.15 +
        match_score    * 0.15 +
        review_score   * 0.10, 1)
    ) %>%
    arrange(desc(TOTAL_SCORE)) %>%
    mutate(Rank = row_number())
}

# ============================================================
#  UI
# ============================================================
ui <- dashboardPage(
  skin = "black",

  dashboardHeader(
    title = tags$span(style = "font-weight:800; letter-spacing:1px;", "🛒 ShopCompare"),
    titleWidth = 240
  ),

  dashboardSidebar(
    width = 240,

    # Dataset status panel
    tags$div(style = "padding:12px 12px 6px; color:#aaa; font-size:11px;
                      text-transform:uppercase; letter-spacing:1px;",
             "Dataset Status"),
    uiOutput("load_status"),

    tags$hr(style = "border-color:#333; margin:6px 0;"),
    tags$div(style = "padding:6px 12px 2px; color:#aaa; font-size:11px;
                      text-transform:uppercase; letter-spacing:1px;",
             "Search Product"),
    tags$div(style = "padding:0 10px;",
      textInput("query", NULL,
                placeholder = "e.g. shirt, phone, laptop..."),
      fileInput("query_image", NULL,
                accept = c("image/png", "image/jpeg", "image/jpg", "image/webp")),
      tags$small(style = "color:#777; display:block; margin-top:-8px;",
                 "Optional: upload a product photo to auto-search"),
      tags$small(style = "color:#666; padding-left:2px;",
                 paste0("Total products: ", nrow(all_data))),
      tags$br(), tags$br(),
      checkboxGroupInput("platforms", "Compare on:",
        choices  = c("Amazon", "Flipkart", "Myntra"),
        selected = c("Amazon", "Flipkart", "Myntra")
      )
    ),

    actionButton("search_btn", "🔍  Compare Now",
      style = "width:90%; margin:8px 12px; background:#e84118; color:white;
               border:none; border-radius:8px; font-weight:bold;
               font-size:14px; padding:10px;"
    ),

    tags$hr(style = "border-color:#333; margin:8px 0;"),
    tags$div(style = "padding:10px 12px; color:#555; font-size:10px;",
             "Built with R Shiny + ggplot2 + plotly")
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      body, .content-wrapper, .main-sidebar { background:#111 !important; }
      .content-wrapper { padding:10px; }
      .box { background:#1a1a1a !important; border:1px solid #2a2a2a !important;
             border-radius:10px !important; box-shadow:none !important; }
      .box-header { border-bottom:1px solid #2a2a2a; padding:10px 15px; }
      .box-title  { color:#fff !important; font-weight:600 !important; font-size:14px; }
      .nav-tabs-custom { background:#1a1a1a !important; border:none !important; }
      .nav-tabs-custom > .nav-tabs > li.active > a {
        background:#e84118 !important; color:white !important;
        border:none !important; border-radius:6px !important; }
      .nav-tabs-custom > .nav-tabs > li > a { color:#aaa !important; }
      .nav-tabs-custom > .tab-content { background:#1a1a1a !important; }
      .value-box { border-radius:10px !important; }
      .form-control { background:#222 !important; color:#ccc !important;
                      border-color:#333 !important; }
      label { color:#bbb !important; font-size:12px !important; }
      .checkbox label { color:#bbb !important; }
      .dataTables_wrapper { color:#ccc !important; }
      table.dataTable { color:#ccc !important; background:#1a1a1a !important;
                        border-collapse:collapse !important; }
      table.dataTable thead th { background:#222 !important; color:#fff !important;
                                  border-bottom:1px solid #444 !important; }
      table.dataTable tbody tr  { background:#1a1a1a !important; }
      table.dataTable tbody tr:hover { background:#2a2a2a !important; }
      table.dataTable tbody td  { border-top:1px solid #2a2a2a !important; }
      .dataTables_filter input  { background:#222 !important; color:#ccc !important;
                                   border:1px solid #333 !important; }
      .dataTables_length select { background:#222 !important; color:#ccc !important; }
      .dataTables_info  { color:#888 !important; }
      .paginate_button  { color:#888 !important; }
      .shiny-notification { background:#222; color:white; border:1px solid #444; }
      .status-dot { display:inline-block; width:8px; height:8px;
                    border-radius:50%; margin-right:6px; vertical-align:middle; }
      .welcome-box { text-align:center; padding:60px 20px; color:#555; }
      .welcome-box h2 { color:#e84118; font-size:32px; font-weight:800; }
      .photo-grid { display:grid; grid-template-columns:repeat(auto-fill,minmax(220px,1fr));
                    gap:14px; padding:8px; }
      .photo-card { background:#222; border:1px solid #2f2f2f; border-radius:10px;
                    overflow:hidden; }
      .photo-card img { width:100%; height:170px; object-fit:cover; background:#141414; }
      .photo-meta { padding:10px; }
      .photo-title { color:#ddd; font-size:12px; line-height:1.4; height:34px; overflow:hidden; }
      .photo-price { color:#6ab04c; font-weight:700; margin-top:6px; }
    "))),

    uiOutput("main_ui")
  )
)

# ============================================================
#  SERVER
# ============================================================
server <- function(input, output, session) {

  rv <- reactiveValues(results = NULL, query = NULL, matches = NULL)

  # ---- Sidebar status dots ----
  output$load_status <- renderUI({
    make_row <- function(label, data_obj) {
      loaded <- !is.null(data_obj) && nrow(data_obj) > 0
      col    <- if (loaded) "#6ab04c" else "#e84118"
      txt    <- if (loaded) paste0(label, ": ", format(nrow(data_obj), big.mark=","), " rows")
                else        paste0(label, ": not loaded")
      tags$div(style = "padding:2px 12px;",
        tags$span(class = "status-dot", style = paste0("background:", col, ";")),
        tags$span(style = "color:#aaa; font-size:11px;", txt)
      )
    }
    tagList(
      make_row("Amazon",   amazon_data),
      make_row("Flipkart", flipkart_data),
      make_row("Myntra",   myntra_data)
    )
  })

  # ---- Search ----
  observeEvent(input$search_btn, {
    query <- trimws(input$query)
    query_from_image <- ""

    if (nchar(query) == 0 && !is.null(input$query_image)) {
      if (requireNamespace("tesseract", quietly = TRUE)) {
        raw_text <- tryCatch(
          tesseract::ocr(input$query_image$datapath),
          error = function(e) ""
        )
        tokens <- unlist(strsplit(tolower(raw_text), "[^a-z0-9]+"))
        tokens <- tokens[nchar(tokens) >= 3]
        tokens <- tokens[!tokens %in% c("with", "for", "from", "pack", "size",
                                        "new", "and", "the", "this", "that")]
        if (length(tokens) > 0) {
          query_from_image <- paste(unique(tokens)[1:min(3, length(unique(tokens)))],
                                    collapse = " ")
        }
      }

      if (nchar(query_from_image) == 0) {
        fname <- tools::file_path_sans_ext(basename(input$query_image$name))
        fallback <- gsub("[^A-Za-z0-9 ]+", " ", fname)
        fallback <- trimws(gsub("\\s+", " ", fallback))
        query_from_image <- fallback
      }

      if (nchar(query_from_image) > 0) {
        query <- query_from_image
        updateTextInput(session, "query", value = query)
        showNotification(paste0('Image search keyword: "', query, '"'), type = "message")
      }
    }

    if (nchar(query) == 0) {
      showNotification("Enter a product name or upload a product photo.", type = "warning")
      return()
    }
    if (nrow(all_data) == 0) {
      showNotification("No datasets loaded. Check your CSV file paths.", type = "error")
      return()
    }

    withProgress(message = paste0('Searching "', query, '"...'), value = 0, {
      Sys.sleep(0.2)
      setProgress(0.5)
      matched <- filter_products(query, input$platforms)
      results <- matched %>%
        group_by(Platform) %>%
        summarise(
          Match_Count   = n(),
          Avg_Price     = round(mean(selling_price, na.rm = TRUE), 0),
          Min_Price     = round(min(selling_price,  na.rm = TRUE), 0),
          Max_Price     = round(max(selling_price,  na.rm = TRUE), 0),
          Avg_MRP       = round(mean(actual_price,  na.rm = TRUE), 0),
          Avg_Discount  = round(mean(discount_pct,  na.rm = TRUE), 1),
          Avg_Rating    = round(mean(rating,         na.rm = TRUE), 2),
          Total_Reviews = sum(rating_count,          na.rm = TRUE),
          .groups = "drop"
        ) %>%
        filter(Match_Count > 0)
      setProgress(1.0)
    })

    if (nrow(results) == 0) {
      showNotification(
        paste0('No products found for "', query, '". Try a simpler keyword.'),
        type = "warning")
      rv$results <- NULL
      rv$matches <- NULL
    } else {
      rv$results <- results
      rv$query   <- query
      rv$matches <- matched %>%
        filter(!is.na(image_url), image_url != "") %>%
        select(Platform, product_name, selling_price, actual_price, rating, image_url) %>%
        head(60)
    }
  })

  # ---- Main UI ----
  output$main_ui <- renderUI({
    if (is.null(rv$results)) {
      return(div(class = "welcome-box",
        h2("🛒 ShopCompare"),
        p(style = "color:#888; font-size:15px;",
          "Real product data from Amazon, Flipkart & Myntra."),
        tags$br(),
        div(style = "background:#1a1a1a; border:1px solid #2a2a2a; border-radius:12px;
                     padding:24px; max-width:420px; margin:0 auto; text-align:left;",
          tags$b(style = "color:#e84118;", "How to use:"),
          tags$ol(style = "color:#888; margin-top:10px; line-height:2;",
            tags$li("All 3 CSVs are auto-loaded from subfolders"),
            tags$li("Type product name OR upload product photo"),
            tags$li('Click "Compare Now"'),
            tags$li("View charts, analysis, photos & best buy recommendation")
          )
        ),
        tags$br(),
        div(style = "color:#555; font-size:13px;",
            paste0("📦 Total products loaded across all platforms: ",
                   format(nrow(all_data), big.mark = ",")))
      ))
    }

    scored <- compute_score(rv$results)

    fluidRow(
      valueBoxOutput("vbox_best",     width = 3),
      valueBoxOutput("vbox_cheapest", width = 3),
      valueBoxOutput("vbox_rated",    width = 3),
      valueBoxOutput("vbox_matches",  width = 3),

      box(width = 12,
        tabBox(width = 12,
          tabPanel("📊 Price Comparison",   plotlyOutput("plot_price",    height = 400)),
          tabPanel("⭐ Ratings & Reviews",  plotlyOutput("plot_ratings",  height = 400)),
          tabPanel("🏷 Discount Analysis",  plotlyOutput("plot_discount", height = 400)),
          tabPanel("🖼 Product Photos",     uiOutput("product_gallery")),
          tabPanel("🕸 Radar Overview",     plotlyOutput("plot_radar",    height = 420)),
          tabPanel("🏆 Best Buy",           uiOutput("recommendation_ui")),
          tabPanel("📋 Data Table",         DTOutput("data_table"))
        )
      )
    )
  })

  scored_data <- reactive({
    req(rv$results)
    compute_score(rv$results)
  })

  # ---- Value Boxes ----
  output$vbox_best <- renderValueBox({
    s <- scored_data()
    valueBox(s$Platform[1], "Best Overall Pick", icon = icon("trophy"), color = "red")
  })

  output$vbox_cheapest <- renderValueBox({
    s <- scored_data()
    r <- s[which.min(s$Avg_Price), ]
    valueBox(paste0("₹", format(r$Avg_Price, big.mark = ",")),
             paste0("Cheapest — ", r$Platform), icon = icon("tag"), color = "green")
  })

  output$vbox_rated <- renderValueBox({
    s <- scored_data()
    r <- s[which.max(replace_na(s$Avg_Rating, 0)), ]
    valueBox(paste0(round(r$Avg_Rating, 1), " ★"),
             paste0("Top Rated — ", r$Platform), icon = icon("star"), color = "yellow")
  })

  output$vbox_matches <- renderValueBox({
    s <- scored_data()
    valueBox(format(sum(s$Match_Count), big.mark = ","),
             paste0('Results for "', rv$query, '"'),
             icon = icon("search"), color = "blue")
  })

  # ---- Price Plot ----
  output$plot_price <- renderPlotly({
    s <- scored_data()
    p <- ggplot(s, aes(x = reorder(Platform, -Avg_Price), fill = Platform)) +
      geom_col(aes(y = Avg_MRP),   alpha = 0.30, width = 0.55) +
      geom_col(aes(y = Avg_Price), alpha = 0.95, width = 0.35) +
      geom_errorbar(aes(ymin = Min_Price, ymax = Max_Price),
                    width = 0.15, color = "#00d2d3", linewidth = 1) +
      geom_text(aes(y = Avg_Price,
                    label = paste0("₹", format(Avg_Price, big.mark = ","))),
                vjust = -0.5, color = "white", size = 3.5, fontface = "bold") +
      scale_fill_manual(values = c(Amazon = "#f0a500",
                                   Flipkart = "#2874f0",
                                   Myntra   = "#ff3f6c")) +
      labs(title    = paste0('Price Comparison: "', rv$query, '"'),
           subtitle = "Dark = selling price  |  Light = MRP  |  Lines = Min/Max range",
           x = NULL, y = "Price (₹)", fill = "Platform") +
      theme_dark() +
      theme(plot.background  = element_rect(fill = "#1a1a1a", color = NA),
            panel.background = element_rect(fill = "#1a1a1a", color = NA),
            panel.grid.major = element_line(color = "#2a2a2a"),
            text             = element_text(color = "white"),
            legend.background = element_rect(fill = "#1a1a1a"))

    ggplotly(p) %>%
      layout(paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
             font = list(color = "white"))
  })

  # ---- Ratings Plot ----
  output$plot_ratings <- renderPlotly({
    s <- scored_data()
    cols <- c(Amazon = "#f0a500", Flipkart = "#2874f0", Myntra = "#ff3f6c")

    plot_ly(s, x = ~Platform) %>%
      add_bars(y = ~Avg_Rating,
               name  = "Avg Rating (out of 5)",
               marker = list(color = unname(cols[s$Platform])),
               text   = ~paste0(round(Avg_Rating, 1), " ★"),
               textposition = "outside") %>%
      add_lines(y = ~(Total_Reviews / (max(Total_Reviews) + 1) * 5),
                name = "Review Volume (scaled)",
                line = list(color = "#00d2d3", width = 3)) %>%
      add_markers(y = ~(Total_Reviews / (max(Total_Reviews) + 1) * 5),
                  text = ~paste0(format(Total_Reviews, big.mark = ","), " reviews"),
                  hoverinfo = "text+x", showlegend = FALSE,
                  marker = list(color = "#00d2d3", size = 10)) %>%
      layout(
        title  = list(text = "Ratings & Review Volume", font = list(color = "white")),
        yaxis  = list(title = "Stars / Volume", range = c(0, 5.8),
                      gridcolor = "#333", color = "white"),
        xaxis  = list(color = "white"),
        paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
        font   = list(color = "white"),
        legend = list(font = list(color = "white"))
      )
  })

  # ---- Discount Plot ----
  output$plot_discount <- renderPlotly({
    s <- scored_data()
    cols <- c(Amazon = "#f0a500", Flipkart = "#2874f0", Myntra = "#ff3f6c")

    plot_ly(s, x = ~Platform) %>%
      add_bars(y = ~Avg_Discount,
               name   = "Avg Discount %",
               marker = list(color = unname(cols[s$Platform]),
                             line = list(color = "white", width = 1)),
               text = ~paste0(Avg_Discount, "%"), textposition = "outside") %>%
      add_trace(y    = ~((Avg_MRP - Avg_Price) / (Avg_MRP + 1) * 100),
                name = "Effective Saving %",
                type = "scatter", mode = "lines+markers",
                line   = list(color = "#6ab04c", width = 3),
                marker = list(color = "#6ab04c", size = 10)) %>%
      layout(
        title  = list(text = "Discount & Savings Analysis", font = list(color = "white")),
        yaxis  = list(title = "Percentage (%)", gridcolor = "#333", color = "white"),
        xaxis  = list(color = "white"),
        paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
        font   = list(color = "white"),
        legend = list(font = list(color = "white"))
      )
  })

  # ---- Radar Plot ----
  output$plot_radar <- renderPlotly({
    s    <- scored_data()
    cats <- c("Low Price", "High Rating", "Big Discount", "More Matches", "Review Volume")
    cols <- c(Amazon = "#f0a500", Flipkart = "#2874f0", Myntra = "#ff3f6c")

    fig <- plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself")
    for (i in seq_len(nrow(s))) {
      r    <- s[i, ]
      vals <- c(r$price_score, r$rating_score, r$discount_score,
                r$match_score, r$review_score)
      vals <- c(vals, vals[1])
      col  <- cols[r$Platform]
      fig  <- fig %>% add_trace(
        r     = vals,
        theta = c(cats, cats[1]),
        name  = r$Platform,
        line  = list(color = col),
        marker = list(color = col),
        fillcolor = paste0(col, "33")
      )
    }
    fig %>% layout(
      polar = list(
        radialaxis  = list(visible = TRUE, range = c(0, 100),
                           color = "#666", gridcolor = "#333"),
        angularaxis = list(color = "white")
      ),
      paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
      font   = list(color = "white"),
      title  = list(text = "Multi-Dimensional Platform Radar",
                    font = list(color = "white")),
      legend = list(font = list(color = "white"))
    )
  })

  # ---- Recommendation ----
  output$recommendation_ui <- renderUI({
    s    <- scored_data()
    best <- s[1, ]
    cols <- c(Amazon = "#f0a500", Flipkart = "#2874f0", Myntra = "#ff3f6c")
    bc   <- cols[best$Platform]

    tagList(
      div(style = "text-align:center; padding:25px;",
        h3(style = "color:#aaa;",
           paste0('Best platform to buy "', rv$query, '"')),
        h1(style = paste0("color:", bc, "; font-size:40px; font-weight:900;"),
           paste0("🏆 ", best$Platform)),
        div(style = paste0("display:inline-block; background:", bc,
                           "; color:white; padding:8px 24px; border-radius:24px;
                            font-size:20px; font-weight:bold;"),
            paste0("Score: ", best$TOTAL_SCORE, " / 100")),
        tags$br(), tags$br(),

        div(style = "display:flex; justify-content:center; gap:20px; flex-wrap:wrap;",
          lapply(list(
            list("Avg Price",
                 paste0("₹", format(best$Avg_Price, big.mark = ",")), "#6ab04c"),
            list("Price Range",
                 paste0("₹", format(best$Min_Price, big.mark = ","),
                        " – ₹", format(best$Max_Price, big.mark = ",")), "#00d2d3"),
            list("Avg Rating",
                 paste0(round(best$Avg_Rating, 1), " ★"),  "#f9ca24"),
            list("Avg Discount",
                 paste0(best$Avg_Discount, "%"),             "#e84118"),
            list("Products Found",
                 format(best$Match_Count, big.mark = ","),  "#a29bfe")
          ), function(item) {
            div(style = "background:#222; padding:15px 20px;
                         border-radius:10px; min-width:130px; text-align:center;",
              p(style = "color:#aaa; margin:0; font-size:12px;",  item[[1]]),
              h4(style = paste0("color:", item[[3]], "; margin:5px 0;"), item[[2]])
            )
          })
        )
      ),

      tags$hr(style = "border-color:#333;"),
      h4(style = "color:#aaa; padding:0 20px;", "All Platform Rankings"),

      lapply(seq_len(nrow(s)), function(i) {
        r     <- s[i, ]
        medal <- c("🥇", "🥈", "🥉", "4️⃣")[min(i, 4)]
        col   <- cols[r$Platform]
        div(style = paste0("background:#222; margin:6px 20px; padding:14px 20px;
                            border-radius:8px; border-left:5px solid ", col, ";"),
          tags$span(style = "font-size:20px;", medal),
          tags$b(style = paste0("color:", col, "; font-size:16px; margin-left:10px;"),
                 r$Platform),
          tags$span(style = "float:right; background:#333; color:white;
                              padding:4px 14px; border-radius:20px; font-size:13px;",
                    paste0("Score: ", r$TOTAL_SCORE)),
          tags$br(),
          tags$span(style = "color:#888; font-size:12px; margin-left:30px;",
                    paste0("Avg ₹", format(r$Avg_Price, big.mark = ","),
                           "  |  Discount: ", r$Avg_Discount, "%",
                           "  |  Rating: ",   round(r$Avg_Rating, 1), "★",
                           "  |  ",           format(r$Match_Count, big.mark=","),
                           " products found"))
        )
      })
    )
  })

  # ---- Data Table ----
  output$data_table <- renderDT({
    s <- scored_data() %>%
      select(Platform, Match_Count, Avg_Price, Min_Price, Max_Price,
             Avg_MRP, Avg_Discount, Avg_Rating, Total_Reviews, TOTAL_SCORE)
    colnames(s) <- c("Platform", "Products Found", "Avg Price (₹)",
                     "Min Price (₹)", "Max Price (₹)", "Avg MRP (₹)",
                     "Avg Discount %", "Avg Rating", "Total Reviews", "Score")
    datatable(s, rownames = FALSE,
              options = list(dom = "t", pageLength = 10),
              class   = "display nowrap") %>%
      formatRound(c("Avg Price (₹)", "Min Price (₹)",
                    "Max Price (₹)", "Avg MRP (₹)"), 0) %>%
      formatRound("Avg Rating", 2) %>%
      formatStyle("Score",
                  background       = styleColorBar(c(0, 100), "#e84118"),
                  backgroundSize   = "100% 80%",
                  backgroundRepeat = "no-repeat",
                  backgroundPosition = "center") %>%
      formatStyle("Platform",
                  color = styleEqual(c("Amazon", "Flipkart", "Myntra"),
                                     c("#f0a500", "#2874f0",  "#ff3f6c")),
                  fontWeight = "bold")
  })

  output$product_gallery <- renderUI({
    req(rv$query)
    if (is.null(rv$matches) || nrow(rv$matches) == 0) {
      return(div(style = "padding:16px; color:#888;",
                 "No product photos found for this search across selected platforms."))
    }

    cards <- lapply(seq_len(nrow(rv$matches)), function(i) {
      r <- rv$matches[i, ]
      div(class = "photo-card",
        tags$img(src = r$image_url, alt = r$product_name),
        div(class = "photo-meta",
          div(style = "color:#999; font-size:11px;", r$Platform),
          div(class = "photo-title", r$product_name),
          div(class = "photo-price",
              paste0("Price: Rs ", format(round(r$selling_price), big.mark = ","))),
          div(style = "color:#888; font-size:11px;",
              paste0("Rating: ", round(r$rating, 1)))
        )
      )
    })

    tagList(
      div(style = "padding:8px 12px; color:#aaa;",
          paste0("Showing ", nrow(rv$matches), " product photos")),
      div(class = "photo-grid", cards)
    )
  })
}

shinyApp(ui, server)

library(shiny)
library(dplyr)
library(plotly)
library(DT) 
library(shinyjs)
library(readxl) # Library wajib untuk baca Excel

# ==========================================
# 1. UI
# ==========================================
ui <- fluidPage(
  useShinyjs(), 
  title = "BMW Analytics Pro",
  
  tags$head(
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0/css/all.min.css"),
    tags$style(HTML("
      /* --- GLOBAL VARIABLES & RESET --- */
      :root {
        --sidebar-width: 250px;
        --sidebar-width-collapsed: 70px;
        --glass-bg: rgba(255, 255, 255, 0.95);
        --glass-border: 1px solid rgba(255, 255, 255, 0.6);
        --shadow: 0 8px 32px 0 rgba(31, 38, 135, 0.15);
        --primary-text: #2c3e50;
      }

      body {
        font-family: 'Poppins', sans-serif;
        margin: 0;
        background: linear-gradient(135deg, #3080A8 0%, #EEEEEE 100%);
        background-attachment: fixed;
        height: 100vh;
        overflow: hidden;
      }

      /* --- LAYOUT WRAPPER --- */
      .wrapper { display: flex; width: 100%; height: 100vh; }

      /* --- SIDEBAR STYLE --- */
      #sidebar {
        width: var(--sidebar-width);
        background: rgba(255, 255, 255, 0.15);
        backdrop-filter: blur(15px);
        border-right: var(--glass-border);
        display: flex; flex-direction: column;
        transition: all 0.3s ease;
        padding: 20px 10px;
        z-index: 200; 
      }
      #sidebar.collapsed { width: var(--sidebar-width-collapsed); }
      
      .logo-area { display: flex; align-items: center; justify-content: center; margin-bottom: 30px; }
      .logo-img { width: 50px; border-radius: 50%; box-shadow: 0 4px 10px rgba(0,0,0,0.2); }
      .logo-text { margin-left: 10px; font-weight: 700; color: white; font-size: 20px; white-space: nowrap; transition: 0.3s; }
      #sidebar.collapsed .logo-text { opacity: 0; display: none; }

      .menu-btn {
        background: transparent; border: none; color: white;
        padding: 15px; width: 100%; text-align: left; cursor: pointer;
        border-radius: 12px; margin-bottom: 8px; transition: 0.2s;
        display: flex; align-items: center; font-size: 15px; font-weight: 500;
      }
      .menu-btn:hover { background: rgba(255,255,255,0.25); }
      .menu-btn.active { background: white; color: #3080A8; font-weight: bold; box-shadow: 0 4px 10px rgba(0,0,0,0.1); }
      .menu-btn i { width: 30px; text-align: center; }
      .menu-text { margin-left: 10px; }
      #sidebar.collapsed .menu-text { display: none; }
      
      /* Style khusus File Input di Sidebar */
      .shiny-input-container { color: white; margin-bottom: 20px; }
      .btn-file { background-color: #3080A8; border-color: #3080A8; color: white; }

      /* --- MAIN CONTENT --- */
      #content { flex-grow: 1; padding: 20px 30px; overflow-y: auto; position: relative; }

      /* --- DASHBOARD GRID --- */
      .dashboard-grid {
        display: grid;
        grid-template-columns: repeat(4, 1fr); 
        grid-template-rows: auto 150px 320px 300px;
        gap: 20px;
        grid-template-areas:
          'header header header header'
          'kpi1 kpi2 inputs pie'
          'line line line slider'
          'bar bar bar bar';
      }

      @media (max-width: 1200px) {
        .dashboard-grid {
          grid-template-columns: 1fr 1fr;
          grid-template-rows: auto;
          grid-template-areas:
            'header header'
            'kpi1 kpi2'
            'inputs pie'
            'line line'
            'slider slider'
            'bar bar';
        }
      }

      /* --- CARD STYLES --- */
      .card {
        background: var(--glass-bg);
        border-radius: 20px;
        padding: 24px;
        box-shadow: var(--shadow);
        border: var(--glass-border);
        display: flex; flex-direction: column; justify-content: center; position: relative;
      }

      .area-inputs { grid-area: inputs; z-index: 100; overflow: visible !important; justify-content: space-evenly; }
      .area-inputs.card { overflow: visible !important; }
      .area-header { grid-area: header; }
      .area-kpi1 { grid-area: kpi1; }
      .area-kpi2 { grid-area: kpi2; }
      .area-pie { grid-area: pie; padding: 10px; } 
      .area-line { grid-area: line; }
      .area-slider { grid-area: slider; padding: 0 !important; overflow: hidden; border-radius: 20px;}
      .area-bar { grid-area: bar; }

      h2.page-title { margin: 0; color: white; font-weight: 700; font-size: 28px; text-shadow: 0 2px 5px rgba(0,0,0,0.15); }
      h5 { margin: 0 0 15px 0; color: #7f8c8d; font-weight: 700; text-transform: uppercase; font-size: 0.8rem; letter-spacing: 1px; }
      
      .kpi-val { font-size: 36px; font-weight: 700; color: #2c3e50; margin-bottom: 5px; line-height: 1.2; }
      
      .trend-green { color: #27ae60; font-size: 14px; display: flex; align-items: center; gap: 5px; font-weight: 600; }
      .trend-red { color: #e74c3c; font-size: 14px; display: flex; align-items: center; gap: 5px; font-weight: 600; }
      
      .slider-img { width: 100%; height: 100%; object-fit: cover; transition: opacity 0.5s ease-in-out; }

      .selectize-input { border-radius: 12px !important; border: 1px solid #e0e0e0; padding: 12px 15px !important; font-size: 14px; box-shadow: none; background-color: #f9f9f9; }
      .selectize-dropdown { z-index: 9999 !important; border-radius: 10px; box-shadow: 0 10px 30px rgba(0,0,0,0.1); }
    "))
  ),
  
  tags$script(HTML("
    $(document).on('click', '#toggle_sidebar', function() {
      $('#sidebar').toggleClass('collapsed');
      setTimeout(function() { $(window).trigger('resize'); }, 300);
    });
    var imgIndex = 0;
    var images = [
      'https://i.pinimg.com/1200x/b6/ac/26/b6ac26e6ddbcf4adc924c95083089f45.jpg',
      'https://i.pinimg.com/1200x/24/06/1d/24061da59828576d6a82654d7c5f8e5d.jpg',
      'https://i.pinimg.com/736x/ac/66/f2/ac66f2b428a4813a2295ed1cbc33f46a.jpg',
      'https://i.pinimg.com/736x/f4/01/aa/f401aa1d98fcf8b8bf3be370ea8e341f.jpg'
    ];
    setInterval(function(){
      imgIndex = (imgIndex + 1) % images.length;
      $('#slider_img_tag').fadeOut(400, function() {
        $(this).attr('src', images[imgIndex]).fadeIn(400);
      });
    }, 4000);
  ")),
  
  div(class = "wrapper",
      div(id = "sidebar",
          div(class = "logo-area",
              img(src = "https://upload.wikimedia.org/wikipedia/commons/4/44/BMW.svg", class = "logo-img"),
              span(class = "logo-text", "BMW Data")
          ),
          
          # INPUT FILE EXCEL DI SINI
          div(style="padding: 0 15px;",
              fileInput("file_upload", "Upload Data Excel (.xlsx)", accept = c(".xlsx"))
          ),
          
          actionLink("btn_dashboard", HTML("<i class='fa-solid fa-chart-line'></i> <span class='menu-text'>Dashboard</span>"), class = "menu-btn active"),
          actionLink("btn_table", HTML("<i class='fa-solid fa-table'></i> <span class='menu-text'>Database</span>"), class = "menu-btn"),
          actionLink("btn_profile", HTML("<i class='fa-solid fa-users'></i> <span class='menu-text'>Profil Tim</span>"), class = "menu-btn")
      ),
      
      div(id = "content",
          div(style = "margin-bottom: 20px; display: flex; align-items: center;",
              tags$button(id = "toggle_sidebar", icon("bars"), style = "background:none; border:none; color:white; font-size:24px; cursor:pointer; margin-right: 15px;")
          ),
          uiOutput("main_view")
      )
  )
)

# ==========================================
# 2. SERVER
# ==========================================
server <- function(input, output, session) {
  
  current_page <- reactiveVal("dashboard")
  
  observeEvent(input$btn_dashboard, { current_page("dashboard") })
  observeEvent(input$btn_table, { current_page("table") })
  observeEvent(input$btn_profile, { current_page("profile") })
  
  observe({
    pg <- current_page()
    runjs("$('.menu-btn').removeClass('active');")
    if(pg == "dashboard") runjs("$('#btn_dashboard').addClass('active');")
    if(pg == "table") runjs("$('#btn_table').addClass('active');")
    if(pg == "profile") runjs("$('#btn_profile').addClass('active');")
  })
  
  # --- DATA LOADING (Excel / Dummy) ---
  raw_data <- reactive({
    if (is.null(input$file_upload)) {
      # === GENERATE DUMMY DATA JIKA BELUM UPLOAD ===
      set.seed(123)
      models <- c("5 Series", "i8", "X3", "7 Series", "M5", "3 Series", "X1", "M3", "X5")
      regions <- c("Asia", "North America", "Middle East", "South America", "Europe", "Africa")
      years <- 2010:2024
      
      df <- data.frame(
        Model = sample(models, 1000, replace = TRUE),
        Year = sample(years, 1000, replace = TRUE),
        Region = sample(regions, 1000, replace = TRUE),
        Sales_Volume = sample(500:10000, 1000, replace = TRUE),
        Price_USD = sample(30000:120000, 1000, replace = TRUE)
      ) %>%
        mutate(Revenue = Price_USD * Sales_Volume)
      return(df)
    } else {
      # === BACA FILE EXCEL ===
      req(input$file_upload)
      tryCatch({
        df <- read_excel(input$file_upload$datapath)
        # Pastikan kolom Revenue ada, jika tidak, hitung
        if(!"Revenue" %in% names(df) && "Price_USD" %in% names(df) && "Sales_Volume" %in% names(df)){
          df$Revenue <- df$Price_USD * df$Sales_Volume
        }
        return(df)
      }, error = function(e) {
        showNotification("Error membaca file Excel. Pastikan format benar.", type = "error")
        return(NULL)
      })
    }
  })
  
  # --- UI DYNAMIC FOR INPUTS ---
  # Update dropdown pilihan Tahun & Model berdasarkan data yang diupload
  observe({
    req(raw_data())
    d <- raw_data()
    updateSelectInput(session, "in_year", choices = c("All Years", sort(unique(d$Year))))
    updateSelectInput(session, "in_model", choices = c("All Models", unique(d$Model)))
  })
  
  # --- DATA FILTERING ---
  
  # Filter 1: Untuk KPI, Bar Chart, Pie Chart (Dipengaruhi Tahun & Model)
  filter_data_kpi <- reactive({
    req(raw_data())
    d <- raw_data()
    if(!is.null(input$in_year) && input$in_year != "All Years") {
      d <- d %>% filter(Year == as.numeric(input$in_year))
    }
    if(!is.null(input$in_model) && input$in_model != "All Models") {
      d <- d %>% filter(Model == input$in_model)
    }
    d
  })
  
  # Filter 2: Untuk Sales Overview (Hanya dipengaruhi Model, TIDAK Tahun)
  # Agar overview trend tetap terlihat meski memilih tahun tertentu
  filter_data_line <- reactive({
    req(raw_data())
    d <- raw_data()
    # KITA TIDAK FILTER TAHUN DI SINI
    if(!is.null(input$in_model) && input$in_model != "All Models") {
      d <- d %>% filter(Model == input$in_model)
    }
    d
  })
  
  # --- KPI CALCULATION LOGIC ---
  kpi_metrics <- reactive({
    current_data <- filter_data_kpi()
    full_data <- raw_data()
    
    target_year <- if(input$in_year == "All Years") max(full_data$Year) else as.numeric(input$in_year)
    prev_year <- target_year - 1
    
    curr_sales <- sum(current_data$Sales_Volume)
    curr_rev <- sum(current_data$Revenue)
    
    # Hitung data tahun sebelumnya untuk perbandingan
    prev_data <- full_data %>% filter(Year == prev_year)
    if(input$in_model != "All Models") {
      prev_data <- prev_data %>% filter(Model == input$in_model)
    }
    
    prev_sales <- sum(prev_data$Sales_Volume)
    prev_rev <- sum(prev_data$Revenue)
    
    # Jika All Years, kita bandingkan total Kumulatif dengan total Kumulatif tahun lalu (simulasi trend)
    if(input$in_year == "All Years") {
      # Logika: Bandingkan total penjualan tahun terakhir (2024) vs 2023 sebagai indikator trend
      last_yr_data <- full_data %>% filter(Year == max(full_data$Year))
      prev_yr_data <- full_data %>% filter(Year == max(full_data$Year)-1)
      
      if(input$in_model != "All Models") {
        last_yr_data <- last_yr_data %>% filter(Model == input$in_model)
        prev_yr_data <- prev_yr_data %>% filter(Model == input$in_model)
      }
      
      pct_sales <- ((sum(last_yr_data$Sales_Volume) - sum(prev_yr_data$Sales_Volume)) / sum(prev_yr_data$Sales_Volume)) * 100
      pct_rev <- ((sum(last_yr_data$Revenue) - sum(prev_yr_data$Revenue)) / sum(prev_yr_data$Revenue)) * 100
    } else {
      pct_sales <- if(prev_sales > 0) ((curr_sales - prev_sales) / prev_sales) * 100 else 0
      pct_rev <- if(prev_rev > 0) ((curr_rev - prev_rev) / prev_rev) * 100 else 0
    }
    
    list(sales = curr_sales, rev = curr_rev, pct_sales = round(pct_sales, 2), pct_rev = round(pct_rev, 2))
  })
  
  # --- UI RENDERER ---
  output$main_view <- renderUI({
    pg <- current_page()
    
    if (pg == "dashboard") {
      div(class = "dashboard-grid",
          
          div(class = "area-header", h2("Analisis Penjualan BMW 2010-2024", class="page-title")),
          
          div(class = "card area-kpi1", h5("Total Penjualan"), uiOutput("kpi_sales_ui")),
          
          div(class = "card area-kpi2", h5("Revenue (USD)"), uiOutput("kpi_revenue_ui")),
          
          div(class = "card area-inputs",
              div(style="display:flex; justify-content:space-between; align-items:center;", h5("Filter Data", style="margin:0;")),
              div(style="height: 15px;"),
              selectInput("in_year", NULL, choices = NULL, width = "100%"), # Choices diisi dari server
              div(style="height: 15px;"),
              selectInput("in_model", NULL, choices = NULL, width = "100%") # Choices diisi dari server
          ),
          
          div(class = "card area-pie", h5("Region Distribution", style="text-align:center; margin-bottom:5px;"), plotlyOutput("plot_pie", height = "100%")),
          
          # Chart Line Overview
          div(class = "card area-line", h5("Sales Overview (Trend Tahunan)"), plotlyOutput("plot_line", height = "100%")),
          
          div(class = "card area-slider", tags$img(id = "slider_img_tag", src = "", class = "slider-img")), # Src diisi JS
          
          div(class = "card area-bar", h5("Model Paling Laku"), plotlyOutput("plot_bar", height = "100%"))
      )
    } else if (pg == "table") {
      div(class = "card", h3("Database Penjualan Lengkap"), DTOutput("tbl_data"))
    } else {
      div(class = "card", h2("Profil Tim Analisis"), p("Dashboard ini dikembangkan untuk analisis performa penjualan BMW."))
    }
  })
  
  # --- PLOTS & METRICS RENDER ---
  render_trend <- function(pct) {
    if(pct >= 0) {
      div(class="trend-green", icon("arrow-up"), paste0(abs(pct), "% vs Previous Year"))
    } else {
      div(class="trend-red", icon("arrow-down"), paste0(abs(pct), "% vs Previous Year"))
    }
  }
  
  output$kpi_sales_ui <- renderUI({
    m <- kpi_metrics()
    tagList(div(class="kpi-val", format(m$sales, big.mark=",")), render_trend(m$pct_sales))
  })
  
  output$kpi_revenue_ui <- renderUI({
    m <- kpi_metrics()
    txt <- paste0("$", format(round(m$rev/1e6, 1), big.mark=","), " M")
    tagList(div(class="kpi-val", txt), render_trend(m$pct_rev))
  })
  
  output$plot_line <- renderPlotly({
    # Gunakan filter_data_line() yang MENGABAIKAN filter tahun
    df <- filter_data_line() %>% group_by(Year) %>% summarise(Total = sum(Sales_Volume))
    
    plot_ly(df, x = ~Year, y = ~Total, type = 'scatter', mode = 'lines+markers',
            line = list(color = '#3080A8', width = 4, shape = 'spline'),
            marker = list(color = '#1b5e80', size = 8)) %>%
      layout(margin = list(l=40, r=20, t=10, b=40),
             paper_bgcolor='rgba(0,0,0,0)', plot_bgcolor='rgba(0,0,0,0)',
             xaxis = list(showgrid=FALSE, title=""), yaxis = list(showgrid=TRUE, gridcolor='#eee', title=""))
  })
  
  output$plot_pie <- renderPlotly({
    df <- filter_data_kpi() %>% count(Region) # Gunakan filter KPI (Tahun & Model)
    plot_ly(df, labels = ~Region, values = ~n, type = 'pie', hole = 0.6,
            textinfo = 'none', hoverinfo = 'label+percent+value',
            marker = list(colors = c('#2ecc71', '#f1c40f', '#e74c3c', '#3498db', '#9b59b6'))) %>%
      layout(showlegend = TRUE, legend = list(orientation = "h", xanchor = "center", x = 0.5, y = -0.15, font = list(size = 10)),
             margin = list(l=10, r=10, t=10, b=30), paper_bgcolor='rgba(0,0,0,0)', plot_bgcolor='rgba(0,0,0,0)')
  })
  
  output$plot_bar <- renderPlotly({
    df <- filter_data_kpi() %>% group_by(Model) %>% summarise(Vol = sum(Sales_Volume)) %>% arrange(desc(Vol)) %>% head(10)
    plot_ly(df, x = ~Model, y = ~Vol, type = 'bar', marker = list(color = '#5DADE2')) %>%
      layout(margin = list(l=30, r=10, t=10, b=30), paper_bgcolor='rgba(0,0,0,0)', plot_bgcolor='rgba(0,0,0,0)',
             xaxis = list(title=""), yaxis = list(title=""))
  })
  
  output$tbl_data <- renderDT({
    datatable(raw_data(), options = list(pageLength = 10, scrollX = TRUE))
  })
}

shinyApp(ui, server)
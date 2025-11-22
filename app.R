# Global Game Market Intelligence Dashboard
# Full Code - app.R

library(shiny)
library(bslib)
library(echarts4r)
library(plotly)
library(shinyWidgets)
library(waiter)
library(shinyjs)
library(DT)
library(dplyr)

# -------------------------
# Custom CSS (Tema Modern & Professional)
# -------------------------
market_css <- "
body { background: linear-gradient(135deg, #0f172a 0%, #1e293b 100%); font-family: 'Inter', sans-serif; color: #e2e8f0; }
.sidebar { background: rgba(15, 23, 42, 0.95); border-right: 1px solid rgba(255,255,255,0.05); padding: 20px; height: 100vh; position: fixed; width: 280px; }
.main { margin-left: 300px; padding: 30px; }

/* Card Styling */
.card { 
  background: rgba(30, 41, 59, 0.7); 
  backdrop-filter: blur(10px);
  border: 1px solid rgba(255,255,255,0.05); 
  border-radius: 16px; 
  padding: 20px; 
  margin-bottom: 20px;
  box-shadow: 0 4px 20px rgba(0,0,0,0.3);
}
.card-title { font-size: 16px; text-transform: uppercase; letter-spacing: 1px; color: #94a3b8; font-weight: 600; margin-bottom: 15px; }

/* KPI Box */
.kpi-box { text-align: center; padding: 15px; background: rgba(51, 65, 85, 0.5); border-radius: 12px; }
.kpi-val { font-size: 28px; font-weight: 700; color: #38bdf8; }
.kpi-label { font-size: 12px; color: #cbd5e1; }

/* Typography */
h2 { font-weight: 700; color: #f8fafc; letter-spacing: -0.5px; }
.subtitle { color: #64748b; font-size: 14px; }

/* Sidebar Menu */
.menu-btn { width: 100%; text-align: left; margin-bottom: 8px; background: transparent; border: none; color: #94a3b8; padding: 10px 15px; border-radius: 8px; transition: all 0.2s; }
.menu-btn:hover, .menu-btn.active { background: #38bdf8; color: #0f172a; font-weight: 600; box-shadow: 0 0 15px rgba(56, 189, 248, 0.4); }

@media (max-width: 768px) {
  .sidebar { display: none; }
  .main { margin-left: 0; padding: 15px; }
}
"

# -------------------------
# UI
# -------------------------
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "darkly"),
  useShinyjs(),
  tags$head(
    tags$style(HTML(market_css)),
    tags$link(href = "https://fonts.googleapis.com/css2?family=Inter:wght@300;400;600;700&display=swap", rel = "stylesheet")
  ),
  
  waiter_show_on_load(html = spin_folding_cube(), color = "#0f172a"),
  
  # Sidebar
  div(class = "sidebar",
      h3("🚀 Market Intel", style = "color:white; margin-bottom:30px; font-weight:800;"),
      actionButton("nav_overview", "Global Overview", icon = icon("globe"), class = "menu-btn active"),
      actionButton("nav_trends", "Genre Trends", icon = icon("chart-line"), class = "menu-btn"),
      actionButton("nav_business", "Business Matrix", icon = icon("money-bill-wave"), class = "menu-btn"),
      hr(style="border-color:rgba(255,255,255,0.1)"),
      div(class="kpi-box",
          div("Data Year"),
          div("2024", style="font-size:20px; font-weight:bold; color:#fff;")
      )
  ),
  
  # Main Content
  div(class = "main",
      # Header
      div(style="display:flex; justify-content:space-between; align-items:center; margin-bottom:30px;",
          div(
            h2("Global Gaming Market Analysis"),
            div(class="subtitle", "Data-driven insights for next-gen game development.")
          ),
          actionBttn("refresh", "Update Data", style = "gradient", color = "royal", icon = icon("sync"))
      ),
      
      # PAGE 1: OVERVIEW
      div(id = "page_overview",
          
          # Recommendation Banner
          div(class="card", style="border-left: 4px solid #38bdf8; background: linear-gradient(90deg, rgba(56,189,248,0.1), transparent);",
              h4(icon("lightbulb"), " AI Strategic Recommendation", style="color:#38bdf8; margin-top:0;"),
              textOutput("recommendation_text")
          ),
          
          div(class="row",
              div(class="col-md-8",
                  div(class="card",
                      div(class="card-title", "🏆 Most Played Genres (Active Users in Millions)"),
                      echarts4rOutput("topGenresPlot", height = "400px")
                  )
              ),
              div(class="col-md-4",
                  div(class="card",
                      div(class="card-title", "📱 Platform Dominance"),
                      echarts4rOutput("platformPlot", height = "400px")
                  )
              )
          )
      ),
      
      # PAGE 2: TRENDS
      hidden(div(id = "page_trends",
                 div(class="card",
                     div(class="card-title", "📈 5-Year Growth Trend (2020-2024)"),
                     div(class="subtitle", "Identify rising stars vs. dying genres."),
                     echarts4rOutput("trendPlot", height = "500px")
                 )
      )),
      
      # PAGE 3: BUSINESS MATRIX
      hidden(div(id = "page_business",
                 div(class="row",
                     div(class="col-md-9",
                         div(class="card",
                             div(class="card-title", "💰 Business Matrix: Popularity vs. Revenue"),
                             div(class="subtitle", "Top Right = Cash Cows. Top Left = Niche High Value. Bottom Right = High Traffic Low Monetization."),
                             echarts4rOutput("scatterMatrix", height = "500px")
                         )
                     ),
                     div(class="col-md-3",
                         div(class="card",
                             div(class="card-title", "Details"),
                             DT::dataTableOutput("detailsTable")
                         )
                     )
                 )
      ))
  )
)

# -------------------------
# Server
# -------------------------
server <- function(input, output, session) {
  
  # 1. DATA SIMULATION (GENERATING MARKET DATA)
  # -------------------------------------------
  market_data <- reactive({
    input$refresh # Dependency to refresh data
    
    genres <- c("RPG", "Shooter", "MOBA", "Puzzle", "Strategy", "Sports", "Simulation", "Action-Adv")
    
    # Data for Overview (Current Year)
    df_current <- data.frame(
      Genre = genres,
      Active_Users_M = c(450, 620, 380, 800, 210, 350, 180, 300), # Millions
      Revenue_B = c(25, 18, 15, 12, 8, 10, 5, 14), # Billions USD
      Growth_Rate = c(5, 2, -1, 4, 8, 3, 15, 6), # Percentage
      Dominant_Platform = c("PC/Mobile", "PC/Console", "PC", "Mobile", "PC", "Console", "PC", "Console")
    )
    
    # Adding noise for randomness on refresh
    df_current$Active_Users_M <- round(df_current$Active_Users_M * runif(8, 0.9, 1.1))
    
    return(df_current)
  })
  
  trend_data <- reactive({
    input$refresh
    years <- 2020:2024
    genres <- c("RPG", "Shooter", "MOBA", "Simulation")
    
    expand.grid(Year = years, Genre = genres) %>%
      mutate(Users = case_when(
        Genre == "Shooter" ~ 500 + (Year-2020)*30 + rnorm(n(), 0, 10),
        Genre == "MOBA" ~ 400 + (Year-2020)*5 + rnorm(n(), 0, 5), # Stagnant
        Genre == "RPG" ~ 300 + (Year-2020)*40 + rnorm(n(), 0, 10), # Growing
        Genre == "Simulation" ~ 100 + (Year-2020)*25 + rnorm(n(), 0, 5) # Niche but growing fast
      ))
  })
  
  # 2. NAVIGATION LOGIC
  # -------------------
  observeEvent(input$nav_overview, {
    runjs("$('.menu-btn').removeClass('active'); $('#nav_overview').addClass('active');")
    hide("page_trends"); hide("page_business"); show("page_overview")
  })
  observeEvent(input$nav_trends, {
    runjs("$('.menu-btn').removeClass('active'); $('#nav_trends').addClass('active');")
    hide("page_overview"); hide("page_business"); show("page_trends")
  })
  observeEvent(input$nav_business, {
    runjs("$('.menu-btn').removeClass('active'); $('#nav_business').addClass('active');")
    hide("page_overview"); hide("page_trends"); show("page_business")
  })
  
  # 3. PLOTS & OUTPUTS
  # ------------------
  
  # AI Recommendation Text
  output$recommendation_text <- renderText({
    df <- market_data()
    top_growth <- df[which.max(df$Growth_Rate), ]
    top_rev <- df[which.max(df$Revenue_B), ]
    
    paste0(
      "DATA INSIGHT: Genre '", top_growth$Genre, 
      "' shows the highest growth trend (+", top_growth$Growth_Rate, "%). ",
      "However, '", top_rev$Genre, "' remains the king of monetization ($", top_rev$Revenue_B, "B). ",
      "SUGGESTION: Develop a game with '", top_growth$Genre, "' mechanics but adopt monetization models from '", top_rev$Genre, "'."
    )
  })
  
  # Plot 1: Top Genres by Users (Bar Chart)
  output$topGenresPlot <- renderEcharts4r({
    market_data() %>%
      arrange(Active_Users_M) %>%
      e_charts(Genre) %>%
      e_bar(Active_Users_M, name = "Active Players (M)") %>%
      e_flip_coords() %>% # Horizontal Bar is better for labels
      e_color(color = "#38bdf8") %>%
      e_tooltip(trigger = "axis") %>%
      e_grid(containLabel = TRUE) %>%
      e_legend(show = FALSE)
  })
  
  # Plot 2: Platform Distribution (Donut Chart)
  output$platformPlot <- renderEcharts4r({
    market_data() %>%
      group_by(Dominant_Platform) %>%
      summarise(Count = sum(Active_Users_M)) %>%
      e_charts(Dominant_Platform) %>%
      e_pie(Count, radius = c("50%", "70%")) %>%
      e_tooltip() %>%
      e_color(c("#818cf8", "#34d399", "#fbbf24", "#f472b6"))
  })
  
  # Plot 3: Trends (Line Chart)
  output$trendPlot <- renderEcharts4r({
    trend_data() %>%
      group_by(Genre) %>%
      e_charts(Year) %>%
      e_line(Users, smooth = TRUE) %>%
      e_tooltip(trigger = "axis") %>%
      e_title("Player Growth by Genre (Millions)") %>%
      e_theme("dark")
  })
  
  # Plot 4: Business Matrix (Scatter Plot)
  output$scatterMatrix <- renderEcharts4r({
    market_data() %>%
      e_charts(Active_Users_M) %>%
      e_scatter(Revenue_B, size = Growth_Rate, bind = Genre) %>% # Size = Growth Rate
      e_tooltip(
        formatter = htmlwidgets::JS("
          function(params){
            return '<strong>' + params.name + '</strong><br />' +
                   'Users: ' + params.value[0] + 'M<br />' +
                   'Revenue: $' + params.value[1] + 'B<br />' +
                   'Growth: ' + params.value[2] + '%'
          }
        ")
      ) %>%
      e_x_axis(name = "Active Users (Millions)") %>%
      e_y_axis(name = "Revenue (Billions $)") %>%
      e_title("Opportunity Map", "Circle Size = Growth Rate") %>%
      e_visual_map(Revenue_B, show = FALSE, inRange = list(color = c("#3b82f6", "#ec4899"))) # Gradient color
  })
  
  # Data Table for Details
  output$detailsTable <- DT::renderDataTable({
    market_data() %>%
      select(Genre, Rev_B = Revenue_B, Growth = Growth_Rate) %>%
      datatable(options = list(dom = 't', pageLength = 10), rownames = FALSE)
  })
  
  waiter_hide()
}

shinyApp(ui, server)
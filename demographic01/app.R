#---------------------------------------
# R SHINY APP: Public Health Analytics - Canada
#---------------------------------------

library(shiny)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(scales)
library(bslib)

#---------------------------------------------------
#   DATASET 
#---------------------------------------------------

years <- 1980:2025  
total_population <- c(
  24515667, 24819915 ,25116942, 25366451,
  25607053, 25842116 ,26100278, 26446601,
  26791747, 27276781 ,27691138, 28037420,
  28371264, 28684764 ,29000663, 29302311,
  29610218, 29905948 ,30155173, 30401286,
  30685730, 31020855 ,31359199, 31642461,
  31938807, 32242732 ,32571193, 32888886,
  33247298, 33630069 ,34005902, 34339221,
  34713395, 35080992 ,35434066, 35704498,
  36110803, 36545075 ,37072620, 37618495,
  38028638, 38239864 ,38950132, 40049088,
  41262329, 41651653
)

pop_data <- data.frame(Year = years, Population = total_population)

population2025 <- 41651653
growth_rate <- ((41262329 - 40049088) / 40049088) * 100
median2025 <- 40.6

age_order <- c(
  "0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29",
  "30-34", "35-39", "40-44", "45-49", "50-54", "55-59",
  "60-64", "65-69", "70-74", "75-79", "80-84", "85-89",
  "90-94", "95-99", "100-104", "105-109", "110+"
)

#---------------- IMPORT DATA ----------------------
life_male <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables - Male.xlsx") %>% 
  select(`Age Group`, lx, ex) %>%
  mutate(`Age Group` = factor(`Age Group`, levels = age_order, ordered = TRUE),
         Age_num = as.integer(factor(`Age Group`, levels = age_order)))

life_female <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables - Female.xlsx") %>% 
  select(`Age Group`, lx, ex) %>%
  mutate(`Age Group` = factor(`Age Group`, levels = age_order, ordered = TRUE),
         Age_num = as.integer(factor(`Age Group`, levels = age_order)))

life_total <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables -Total.xlsx") %>% 
  select(`Age Group`, lx, ex) %>%
  mutate(`Age Group` = factor(`Age Group`, levels = age_order, ordered = TRUE),
         Age_num = as.integer(factor(`Age Group`, levels = age_order)))

life_table <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life Expectancy in Canada.xlsx")
Life_Expectancy <- life_table %>% select(Year, Female, Male, Total)

Life_Expectancy_5yr <- Life_Expectancy %>% 
  filter(Year %% 5 == 0 | Year == 2023) %>%
  arrange(Year) %>%
  mutate(Year_num = as.integer(Year))

df_long <- Life_Expectancy_5yr %>%
  pivot_longer(cols = c(Female, Male),
               names_to = "Gender",
               values_to = "Life_Expectancy") %>%
  mutate(Year_num = as.integer(Year))

life_table_pyramid <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\population size for pyramid.xlsx",
                                 sheet = "Sheet1")
df_selected_pyramid <- life_table_pyramid %>%
  select(Year, `Age Group`, Female, Male) %>%
  mutate(`Age Group` = factor(`Age Group`, levels = age_order, ordered = TRUE))

# --- Population Growth Rate (PGR) ---
life_table_PGR <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Pupulation Growth Rate.xlsx",
                             sheet = "Sheet1")

df_selected_PGR <- life_table_PGR %>%
  select(Year, PGR)


life_table_rates <- read_excel("C:/Users/kemer/OneDrive/Desktop/Medical statistics/Rates.xlsx", sheet = "Sheet1")
df_selected_CDR <- life_table_rates %>% select(Year, `Death Rate`)
df_selected_CBR <- life_table_rates %>% select(Year, `Birth Rate`)
df_selected_TFR <- life_table_rates %>% select(Year, `Fertility Rate`)

life_table_ratesIMR <- read_excel("C:/Users/kemer/OneDrive/Desktop/Medical statistics/IMR.xlsx", sheet = "Sheet1")
df_selected_IMR <- life_table_ratesIMR %>% select(Year, imr)

#---------------------------------------------------
#   UI
#---------------------------------------------------
ui <- fluidPage(
  theme = bs_theme(
    version = 5, bootswatch = "flatly",
    primary="#4682B4", secondary="#20b2aa", success="white", 
    warning="#ffc107", danger="#dc3545", base_font=font_google("Roboto")
  ),
  
  # Custom CSS for the header and cards
  tags$head(
    tags$style(HTML("
      body {
        background-color: #EDEDF0;
        margin: 0;
        padding: 0;
      }
      
      .header-container {
        background: linear-gradient(135deg, #3B5F8F 0%, #6F8FAF 100%);
        border-bottom: 4px solid #4682B4;
        padding: 50px;
        color: white;
        margin: 1;
        box-shadow: 0 4px 6px rgba(0,0,0,0.1);
      }
      
      .header-title {
        font-size: 48px;
        font-weight: 300;
        font-family: 'Playfair Display', serif;
        margin: 0;
        letter-spacing: 1px;
      }
        .flag-icon {
    width: 100px;
    height: auto;
    margin-right: 10px;
    vertical-align: middle;
  }
      
     .main-content {
        padding: 10px;
      }
      
.card {
   font-family: 'Playfair Display', serif;
  background-color: #F5F5F7 !important;
  border-radius: 12px;
  box-shadow: 0 8px 20px rgba(0, 0, 0, 0.20);
  
}

         
         .card-description {
  font-size: 18px;
  color: #36454F;
         }
    
  
      /* Remove default title panel */
      .container-fluid > h2 {
        display: none;
      }
    "))
  ),
  

  
  div(class = "header-container",
      h1(class = "header-title", 
         tags$img(src = "Flag_of_Canada_(Pantone).svg.webp", class = "flag-icon"),
         "Public Health Analytics - Canada"
      )
  ),
  
  
  #----------------------------------- CSS CUSTOM FOR NAVBAR---------------------------------------- 
  
  tags$style(HTML("
.navbar {
  background-color: #6F8FAF !important;
  border: none;
  box-shadow: none;
  padding-top: 0;
  padding-bottom: 0;
}

.navbar-nav > li > a,
.navbar-nav .dropdown-toggle {
  color: white !important;
  font-size: 17px;
  font-weight: 500;
  font-family: 'Playfair Display', serif;
  padding: 14px 18px;
}

.navbar-nav > li > a:hover,
.navbar-nav .dropdown-toggle:hover {
  background-color: rgba(255,255,255,0.15) !important;
  border-radius: 6px;
}

/* Dropdown menu */
.dropdown-menu {
      background-color: #EDEDF0 ;
      border: 1px solid #ddd;
      border-radius: 0;
      margin-top: 0;
      box-shadow: 0 4px 6px rgba(0,0,0,0.1);
      padding: 8px 0;
      min-width: 250px;
}

.dropdown-menu > li > a {
  padding: 10px 14px;
  font-weight: 500;
  font-family: 'Playfair Display', serif;

}

  ")
  ),
  
  
  
  # -------------------- TOP LEVEL PANELS --------------------
  navbarPage(
    title = NULL,   
    id = "main_nav",
    
    # ================= DEMOGRAPHY DROPDOWN =================
    navbarMenu(
      "Demography",
      
      
      # --------------------------------------------------
      tabPanel(
         "Population Overview",
        
        
        br(),
        h3(tags$b( style = "font-size: 2.0rem; font-family: 'Playfair Display', serif;","Population Summary (Overview) - 2025")),
        
        #---------------------------------- KPI CARDS----------------------------------
        # CUSTOM CSS FOR KPI CARDS
        
        tags$style(HTML("
.kpi-card {
  background: #F5F5F7;
  width: 100%;           
  max-width: 280px;      
  min-width: 200px;      
  height: 110px;         
  border-radius: 8px;    
  padding: 16px 20px;
  transition: transform 0.2s ease, box-shadow 0.2s ease; 
  position: relative;
  font-family: 'Georgia', serif;
  margin: 0 auto 15px;   
  display: flex;
  flex-direction: column;
  justify-content: center;
}

.kpi-card:hover {
  transform: translateY(-10px);
  box-shadow: 4px 6px 14px rgba(100,149,237,0.25);
}


.kpi-card-value {
  font-size: 36px;      
  font-weight: 700;     
  color: #2c3e50;       
  line-height: 1.1;
  margin-bottom: 4px;
}
.kpi-card-label {
  font-size: 13px;
  color: #5a6c7d;       
  font-weight: 400;
  line-height: 1.3;
}
.kpi-accent {
  position: absolute;
  right: 0;
  top: 0;
  width: 50px;          
  height: 100%;
  background: linear-gradient(135deg, #6495ED 0%, #4169E1 100%); 
  box-shadow: 2px 2px 8px rgba(100, 149, 237, 0.15); 
  border-top-right-radius: 8px;
  border-bottom-right-radius: 8px;
  opacity: 0.9;
}
")
        ),
        
        fluidRow(
          style = "margin-bottom: 30px;",
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", comma(population2025)),
                     div(class="kpi-card-label", "Total Population"),
                     div(class="kpi-accent")
                 )
          ),
          
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", paste0(round(growth_rate,2), "%")),
                     div(class="kpi-card-label", "Population Growth (2024–2025)"),
                     div(class="kpi-accent")
                 )
          ),
          
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", median2025),
                     div(class="kpi-card-label", "Median Age "),
                     div(class="kpi-accent")
                 )
          ),
          
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", "79.9 / 84.0"),
                     div(class="kpi-card-label", "Life Expectancy (M / F)"),
                     div(class="kpi-accent")
                 )
          ),
          
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", "4 per Km²"),
                     div(class="kpi-card-label", "Population Density"),
                     div(class="kpi-accent")
                 )
          ),
          
          column(2,
                 div(class="kpi-card",
                     div(class="kpi-card-value", "1.48 per Woman"),
                     div(class="kpi-card-label", "TFR "),
                     div(class="kpi-accent")
                 )
          )
        ),
        #--------------------------------- POPULATION LINE PLOT-------------------------------
        fluidRow(
          column(
            6,
            bslib::card(
              tags$strong(
                style = "font-size: 1.3rem; font-family: 'Playfair Display', serif;",
                "Population in Canada"
              ),
              plotlyOutput("popPlot", height = "450px"),
              tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
              tags$p(class = "card-description", "This chart shows the long-term growth of Canada's total population from 1980 to 2025, highlighting periods of accelerated growth in recent decades.")
              
              
            )
          ),
            
            
          
          
          column(
            6,
            bslib::card(
              tags$strong(style = "font-size: 1.3rem; font-family: 'Playfair Display', serif;", "Urban vs Rural Population "),
              plotlyOutput("urbanRuralPlot", height = "550px"),
              tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
              tags$p(class = "card-description", "This stacked bar chart shows the distribution of Canada's population between urban and rural areas.
                     The chart illustrates urbanization trends over time, showing the increasing share of the population living in urban areas.")
              
            )
          ))),
      
      
      
      # ------------------------------------------------------------------------------------
      tabPanel(
        "Graphs of Life Table Functions",
        
        h3(tags$b(style = "font-size: 2.0rem; font-family: 'Playfair Display', serif;","Life Table Functions")),
        
        fluidRow(
          column(6,
                 bslib::card(
                   tags$strong(
                     style = "font-size: 1.3rem; font-family: 'Playfair Display', serif;",
                   "Life Expectancy at Birth"),
                   selectInput("gender_sel", "Select Display:",
                               choices = c("Male", "Female", "Both", "Total"),
                               selected = "Both"),
                   checkboxInput("show_avg", "Show Average Line", TRUE),
                   plotlyOutput("lifeExpPlot", height = "500px"),
                   tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
                   tags$p(class = "card-description", "This bar/line chart displays life expectancy at birth by gender in Canada over selected years.
                          Bars show life expectancy for males and females, while the line (if selected) shows the average life expectancy for the total population.")
                   
                 )),
          column(6,
                 bslib::card(
                   tags$strong(
                     style = "font-size: 1.3rem; font-family: 'Playfair Display', serif;",
                   "Survivorship Curve"),
                   selectInput("group", "Select Population Group:",
                               choices = c("Male", "Female", "Total", "All"),
                               selected = "Male"),
                   plotlyOutput("lxPlot", height = "500px"),
                   tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
                   tags$p(class = "card-description", "This line chart presents the survivorship curve (lx) from life tables.
                    (X-axis:- Age groups, Y-axis:- Number of survivors (lx) at each age)
                  The plot shows how the population survives through different age intervals, comparing male, female, and total populations.")
                   
                 ))
        )
      ),
      
      
      # -------------------------------------------------------------------------------------
      tabPanel(
        "Population Pyramid",
        
        h3(tags$b(style = "font-size: 2.0rem; font-family: 'Playfair Display', serif;","Population Pyramid")),
        
        bslib::card(
          sidebarLayout(
            sidebarPanel(
              sliderInput("year", "Select Year",
                          min = min(df_selected_pyramid$Year),
                          max = max(df_selected_pyramid$Year),
                          value = min(df_selected_pyramid$Year),
                          step = 1)
            ),
            mainPanel(
              plotlyOutput("pyramidPlot", height = "700px"),
              tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
              tags$p(class = "card-description", "This horizontal bar chart shows the age and gender structure of Canada’s population for the selected year.
                     The pyramid illustrates the distribution of population by age and sex, highlighting demographic trends such as aging or youth bulges.")
              
            )
          )
        )
      ),
      
      # --------------------------------------------------
      tabPanel(
        "Ratios and Rates in Demography",
        
        h3(tags$b(style = "font-size: 2.0rem; font-family: 'Playfair Display', serif;","Ratios and Rates")),
        
        bslib::card(
        
          plotlyOutput("pgr_plot", height = "350px"),
          tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
          tags$p(class = "card-description", "This line chart shows Canada’s annual population growth rate as a percentage.
                 The chart highlights periods of higher or lower population growth and overall demographic trends."),
          
          downloadButton("download_pgr", "Download PGR Data")
        ),
        
        fluidRow(
          column(6,
                 bslib::card(
                   plotlyOutput("cdr_plot", height = "400px"),
                   tags$hr(style = "margin: 15px 0; border-top: 1px solid #36454F;"),
                   tags$p(class = "card-description", "This line chart shows the number of deaths per 1000 people per year in Canada.
                            (X-axis: Year , Y-axis: Crude Death Rate (deaths per 1000 population))  It illustrates changes in mortality over time and improvements in public health."),
                   downloadButton("download_cdr", "Download CDR Data")
                 )),
          column(6,
                 bslib::card(
                  
                   plotlyOutput("cbr_plot", height = "400px"),
                   tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
                   tags$p(class = "card-description", "This line chart shows the number of live births per 1000 people per year in Canada.
                    (X-axis: Year , Y-axis: Crude Birth Rate (births per 1000 population)) 
                    It illustrates trends in fertility and population growth."),
                   downloadButton("download_cbr", "Download CBR Data")
                 ))
        ),
        
        fluidRow(
          column(6,
                 bslib::card(
              
                   plotlyOutput("tfr_plot", height = "400px"),
                   tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
                   tags$p(class = "card-description", "This line chart shows the average number of children a woman is expected to have in her lifetime.
                              (X-axis: Year,  Y-axis: Total Fertility Rate (children per woman)
                             The chart helps assess reproductive trends and future population projections."),
                   downloadButton("download_tfr", "Download TFR Data")
                 )),
          column(6,
                 bslib::card(
                   
                   plotlyOutput("imr_plot", height = "400px"),
                   tags$hr(style = "margin: 15px 0; border-top: 3px solid #36454F;"),
                   tags$p(class = "card-description", "This line chart shows the number of infant deaths per 1000 live births in Canada.
                                  (X-axis: Year , Y-axis: Infant Mortality Rate (deaths per 1000 live births)   The plot highlights improvements in neonatal and infant health over time."),
                   downloadButton("download_imr", "Download IMR Data")
                 ))
        )
      )
      
    ),
    
    # ========================================================
    # OTHER TOP-LEVEL PANELS 
    # ========================================================
    tabPanel("Disease Trends", h3("Not yet implemented")),
    tabPanel("Health System Indicators", h3("Not yet implemented")),
    tabPanel("Vaccination Trends", h3("Not yet implemented")),
    tabPanel("Lifestyle & Risk Factors", h3("Not yet implemented"))
  )
  
)

#---------------------------------------------------
#   SERVER
#---------------------------------------------------
server <- function(input, output, session) {
  
  #------------------ POPULATION -------------------
  filtered_pop <- reactive({
    pop_data
  })
  
  
  output$popPlot <- renderPlotly({
    p <- ggplot(filtered_pop(), aes(x = Year, y = Population)) +
      geom_line(color = "#4682B4", linewidth = 0.7) +
      geom_point(color = "#4682B4", size = 1) +
      scale_y_continuous(labels = comma) +
      labs(
        x = "Year", y = "Total Population") +
      theme_minimal(base_size = 14)
    
    ggplotly(p) %>%
      layout(
        paper_bgcolor = "#F5F5F7",   # Outside graph
        plot_bgcolor  = "#F5F5F7",   # Plot area
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",     # Light grid lines
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",     # Axis line
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#E0E0E0",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 50, b = 50)
      )  
  })
  
  
  #------------------ URBAN VS RURAL STACKED BAR -------------------
  life_table_Urban_Rural <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Urban Rural Data.xlsx",
                                       sheet = "Sheet1")
  
  df_selected_Urban_Rural <- life_table_Urban_Rural %>%
    select(Year, Rural, Urban)
  
  # Filter for 5-year intervals + include 2024
  df_urban_rural_plot <- df_selected_Urban_Rural %>%
    filter(Year %% 4 == 0 | Year == 2024)
  
  # Convert to long format
  df_urban_rural_long <- df_urban_rural_plot %>%
    pivot_longer(cols = c("Rural", "Urban"),
                 names_to = "Area",
                 values_to = "Population")
  
  # Render Plotly
  output$urbanRuralPlot <- renderPlotly({
   
    df_plot <- df_urban_rural_plot %>%
      pivot_longer(cols = c("Rural", "Urban"),
                   names_to = "Area",
                   values_to = "Population") %>%
      arrange(Year, Area)
    
    # Create horizontal bar chart
    p <- ggplot(df_plot, aes(x = Population, y = factor(Year), fill = Area)) +
      geom_bar(stat = "identity", position = "stack", width = 0.8) +
      scale_fill_manual(values = c("Rural" = "#00A36C", "Urban" = "#4682B4")) +
      scale_x_continuous(labels = comma, expand = c(0, 0)) +
      labs(
        x = "Population",
        y = "Year",
        fill = "Area"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        axis.text.y = element_text(size = 11)
      )
    
    ggplotly(p) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        yaxis = list(
          showgrid = FALSE,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        margin = list(l = 60, r = 30, t = 50, b = 50),
        showlegend = TRUE
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  #---------------- LIFE EXPECTANCY -------------------
  output$lifeExpPlot <- renderPlotly({
    # Prepare filtered bars data
    df_plot <- switch(input$gender_sel,
                      "Male"   = df_long %>% filter(Gender == "Male"),
                      "Female" = df_long %>% filter(Gender == "Female"),
                      "Both"   = df_long %>% filter(Gender %in% c("Male","Female")),
                      "Total"  = NULL)
    
    # Base plot
    p <- ggplot()
    
    # Bars for Male/Female/Both
    if (!is.null(df_plot)) {
      p <- p +
        geom_col(data = df_plot,
                 aes(x = Year_num,
                     y = Life_Expectancy,
                     fill = Gender,
                     text = paste0("Year: ", Year,
                                   "<br>Gender: ", Gender,
                                   "<br>Life Expectancy: ", Life_Expectancy)),
                 position = position_dodge(width = 3.5),
                 width = 2.5)
    }
    
    # Average line and points for Total
    if (input$show_avg) {
      p <- p +
        geom_line(data = Life_Expectancy_5yr,
                  aes(x = Year_num, y = Total,
                      text = paste0("Year: ", Year, "<br>Average: ", Total)),
                  color = "grey20", linewidth = 0.7, group = 1) +
        geom_point(data = Life_Expectancy_5yr,
                   aes(x = Year_num, y = Total,
                       text = paste0("Year: ", Year, "<br>Average: ", Total)),
                   color = "grey20", size = 1)
    }
    
    # X-axis labels and colors
    p <- p +
      scale_x_continuous(breaks = Life_Expectancy_5yr$Year_num,
                         labels = Life_Expectancy_5yr$Year) +
      scale_fill_manual(values = c("Male"="#4682B4","Female"="#ff69b4"), name="") +
      labs(x = "Year", y = "Life Expectancy (years)") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # Convert to Plotly + Apply clean theme
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(title = list(text = "")),
        
        # Background colors
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        # X-axis style
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        # Y-axis style
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        # Margins
        margin = list(l = 60, r = 30, t = 50, b = 50)
      )
  })
  
  
  #---------------- SURVIVORSHIP CURVE -------------------
  selected_data <- reactive({
    switch(input$group,
           "Male"=life_male %>% mutate(Group="Male"),
           "Female"=life_female %>% mutate(Group="Female"),
           "Total"=life_total %>% mutate(Group="Total"),
           "All"=bind_rows(
             life_male %>% mutate(Group="Male"),
             life_female %>% mutate(Group="Female"),
             life_total %>% mutate(Group="Total")
           )
    )
  })
  
  output$lxPlot <- renderPlotly({
    df <- selected_data()
    p <- ggplot(df, aes(x=Age_num, y=lx, color=Group, group=Group,
                        text=paste0("Age: ", `Age Group`, "<br>lx: ", lx, "<br>ex: ", ex))) +
      geom_line(size=0.7) +
      geom_point(size=1) +
      scale_x_continuous(breaks=df$Age_num, labels=df$`Age Group`) +
      scale_color_manual(values=c("Male"="#4682B4","Female"="#ff69b4","Total"="#ffa500")) +
      labs(title="Survivorship Curve (lx)", x="Age Group", y="Survivors (lx)") +
      theme_minimal(base_size=10)+
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    # Convert to Plotly + Apply clean theme
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(title = list(text = "")),
        
        # Background colors
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        # X-axis style
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        # Y-axis style
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        # Margins
        margin = list(l = 60, r = 30, t = 50, b = 50)
      )
  })
  
  #---------------- POPULATION PYRAMID -------------------
  filtered_pyramid <- reactive({
    df_selected_pyramid %>% filter(Year == input$year)
  })
  
  output$pyramidPlot <- renderPlotly({
    data <- filtered_pyramid()
    data_long <- pivot_longer(data, cols=c(Male,Female), names_to="Gender", values_to="Population") %>%
      mutate(Population = ifelse(Gender=="Male",-Population,Population))
    
    p <- ggplot(data_long, aes(x=Population, y=`Age Group`, fill=Gender)) +
      geom_col(width=0.8) +
      scale_x_continuous(labels=abs) +
      scale_fill_manual(values=c("Male"="#4682B4","Female"="#ff69b4")) +
      labs(x="Population", y="Age Group", fill="", title=paste("Population Pyramid -", input$year)) +
      theme_minimal() +
      theme(plot.title = element_text(face="bold", size=18, hjust=0.5))
    
    ggplotly(p, tooltip = c("x", "y", "fill")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
    
  })
  
  #---------------- RATES PLOTS -------------------
  
  #---------------- POPULATION GROWTH RATE (PGR) -------------------
  output$pgr_plot <- renderPlotly({
    p <- ggplot(df_selected_PGR, aes(x = Year, y = PGR * 100)) +
      geom_line(size = 0.7, color = "#4682B4") +
      geom_point(size = 1, color = "#4682B4") +
      labs(title = "Population Growth Rate (%)",
           x = "Year",
           y = "Growth Rate (%)") +
      theme_minimal(base_size = 14)
    
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#E0E0E0",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
  })
  
  output$cdr_plot <- renderPlotly({
    p <- ggplot(df_selected_CDR, aes(x=Year, y=`Death Rate`)) +
      geom_line(size=0.7, color="#dc3545") +
      geom_point(size=1, color="#dc3545") +
      labs(title="Crude Death Rate per 1000 People") +
      theme_minimal(base_size=14)
    ggplotly(p, tooltip=c("x","y")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
  })
  
  output$cbr_plot <- renderPlotly({
    p <- ggplot(df_selected_CBR, aes(x=Year, y=`Birth Rate`)) +
      geom_line(size=0.7, color="#4682B4") +
      geom_point(size=1, color="#4682B4") +
      labs(title="Crude Birth Rate per 1000 People") +
      theme_minimal(base_size=14)
    ggplotly(p, tooltip=c("x","y")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#E0E0E0",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
  })
  
  output$tfr_plot <- renderPlotly({
    p <- ggplot(df_selected_TFR, aes(x=Year, y=`Fertility Rate`)) +
      geom_line(size=0.7, color="#28a745") +
      geom_point(size=1, color="#28a745") +
      labs(title="Total Fertility Rate") +
      theme_minimal(base_size=14)
    ggplotly(p, tooltip=c("x","y")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#E0E0E0",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
  })
  
  output$imr_plot <- renderPlotly({
    p <- ggplot(df_selected_IMR, aes(x=Year, y=imr)) +
      geom_line(size=0.7, color="#ffa500") +
      geom_point(size=1, color="#ffa500") +
      labs(title="Infant Mortality Rate per 1000 Live Births") +
      theme_minimal(base_size=14)
    ggplotly(p, tooltip=c("x","y")) %>%
      layout(
        paper_bgcolor = "#F5F5F7",
        plot_bgcolor  = "#F5F5F7",
        
        xaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        yaxis = list(
          showgrid = TRUE,
          gridcolor = "#CCCCFF",
          gridwidth = 0.6,
          zeroline = FALSE,
          linecolor = "#606060",
          linewidth = 1,
          ticks = "outside",
          tickcolor = "#606060"
        ),
        
        margin = list(l = 60, r = 30, t = 60, b = 50)
      )
  })
  
  #---------------- DOWNLOAD HANDLERS ----------------
  output$download_pgr <- downloadHandler(filename=function(){"PGR_data.csv"}, content=function(file){write.csv(df_selected_PGR, file, row.names=FALSE)})
  output$download_cdr <- downloadHandler(filename=function(){"CDR_data.csv"}, content=function(file){write.csv(df_selected_CDR, file, row.names=FALSE)})
  output$download_cbr <- downloadHandler(filename=function(){"CBR_data.csv"}, content=function(file){write.csv(df_selected_CBR, file, row.names=FALSE)})
  output$download_tfr <- downloadHandler(filename=function(){"TFR_data.csv"}, content=function(file){write.csv(df_selected_TFR, file, row.names=FALSE)})
  output$download_imr <- downloadHandler(filename=function(){"IMR_data.csv"}, content=function(file){write.csv(df_selected_IMR, file, row.names=FALSE)})
  
}

#---------------------------------------------------
#   RUN APP
#---------------------------------------------------
shinyApp(ui, server)

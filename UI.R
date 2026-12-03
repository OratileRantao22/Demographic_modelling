
# =========================================================
# WILDLIFE POPULATION DASHBOARD
# USER INTERFACE - ui.R
# =========================================================

library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)

ui <- dashboardPage(
  
  skin = "green",
  
  dashboardHeader(
    title = "Wildlife Population Dashboard",
    titleWidth = 300
  ),
  
  dashboardSidebar(
    
    width = 300,
    
    sidebarMenu(
      
      menuItem(
        "Population Overview",
        tabName = "overview",
        icon = icon("chart-pie")
      ),
      
      menuItem(
        "Population Demographics",
        tabName = "demographics",
        icon = icon("users")
      ),
      
      menuItem(
        "Reproduction",
        tabName = "reproduction",
        icon = icon("baby")
      ),
      
      menuItem(
        "Sighting Log",
        tabName = "sightings",
        icon = icon("binoculars")
      ),
      
      menuItem(
        "Age Analysis",
        tabName = "age_analysis",
        icon = icon("chart-line")
      ),
      
      menuItem(
        "Animal Register",
        tabName = "register",
        icon = icon("clipboard-list")
      )
      
    ),
    
    sidebarMenuOutput("sidebar_menu"),
    
    tags$hr(),
    
    h4("Data Upload", style = "padding-left: 15px;"),
    
    fileInput(
      inputId = "file",
      label = "Upload Excel Workbook",
      accept = c(".xlsx", ".xls")
    ),
    
    tags$hr(),
    
    h4("Population Filters", style = "padding-left: 15px;"),
    
    selectInput(
      inputId = "sheet_filter",
      label = "Source Worksheet",
      choices = "All Worksheets"
    ),
    
    selectInput(
      inputId = "sex_filter",
      label = "Sex",
      choices = "All"
    ),
    
    selectInput(
      inputId = "age_class_filter",
      label = "Age Class",
      choices = "All"
    ),
    
    selectInput(
      inputId = "age_category_filter",
      label = "Age Category",
      choices = "All"
    )
    
  ),
  
  dashboardBody(
    
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f7f4;
        }

        .box {
          border-top: 3px solid #2e7d32;
        }

        .main-header .logo {
          font-weight: bold;
        }

        .small-box {
          border-radius: 8px;
        }

        .dataTables_wrapper {
          overflow-x: auto;
        }
      "))
    ),
    
    tabItems(
      
      # ===================================================
      # POPULATION OVERVIEW
      # ===================================================
      
      tabItem(
        tabName = "overview",
        
        fluidRow(
          
          valueBoxOutput("total_population", width = 3),
          valueBoxOutput("male_population", width = 3),
          valueBoxOutput("female_population", width = 3),
          valueBoxOutput("unknown_population", width = 3)
          
        ),
        
        fluidRow(
          
          box(
            title = "Population by Sex",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("sex_plot", height = 300)
          ),
          
          box(
            title = "Population by Age Class",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_class_plot", height = 300)
          )
          
        ),
        
        fluidRow(
          
          box(
            title = "Population by Age Category",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_category_plot", height = 300)
          ),
          
          box(
            title = "Notch Status",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("notch_plot", height = 300)
          )
          
        )
        
      ),
      
      # ===================================================
      # POPULATION DEMOGRAPHICS
      # ===================================================
      
      tabItem(
        tabName = "demographics",
        
        fluidRow(
          
          box(
            title = "Population by Sex",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("demographic_sex_plot", height = 320)
          ),
          
          box(
            title = "Sex Distribution Across Age Classes",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("sex_age_class_plot", height = 320)
          )
          
        ),
        
        fluidRow(
          
          box(
            title = "Age Category by Sex",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_category_sex_plot", height = 320)
          ),
          
          box(
            title = "Annual Rhino Mortality",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("mortality_year_plot", height = 320)
          )
          
        ),
        
        fluidRow(
          
          valueBoxOutput("total_mortality", width = 4),
          valueBoxOutput("latest_mortality_year", width = 4),
          valueBoxOutput("mortality_records", width = 4)
          
        )
        
      ),
      
      # ===================================================
      # REPRODUCTION
      # ===================================================
      
      tabItem(
        tabName = "reproduction",
        
        fluidRow(
          
          valueBoxOutput("total_births", width = 4),
          valueBoxOutput("mature_females", width = 4),
          valueBoxOutput("mature_males", width = 4)
          
        ),
        
        fluidRow(
          
          box(
            title = "Annual Rhino Births",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            plotOutput(
              "birth_trend_plot",
              height = 350
            ),
            
            p(
              "Shows the number of recorded births by year.",
              style = "color: grey;"
            )
          )
          
        ),
        
        fluidRow(
          
          box(
            title = "Mature Females Compared with Mature Males",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            plotOutput(
              "mature_sex_plot",
              height = 350
            ),
            
            p(
              "Maturity is determined using the Age_Class field. Animals classified as Mature or Adult are included.",
              style = "color: grey;"
            )
          )
          
        )
        
      ),
      
      # ===================================================
      # SIGHTING LOG AND TRAFFIC LIGHT MONITORING
      # ===================================================
      
      tabItem(
        tabName = "sightings",
        
        fluidRow(
          
          valueBoxOutput("green_rhinos", width = 3),
          valueBoxOutput("amber_rhinos", width = 3),
          valueBoxOutput("red_rhinos", width = 3),
          valueBoxOutput("unrecorded_rhinos", width = 3)
          
        ),
        
        fluidRow(
          
          box(
            title = "Rhino Monitoring Status",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            p(
              "Monitoring status is calculated from the number of days since the last confirmed sighting."
            ),
            
            DTOutput("sighting_status_table")
            
          )
          
        ),
        
        fluidRow(
          
          box(
            title = "Sighting History",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            DTOutput("sighting_history_table")
            
          )
          
        )
        
      ),
      
      # ===================================================
      # AGE ANALYSIS
      # ===================================================
      
      tabItem(
        tabName = "age_analysis",
        
        fluidRow(
          
          valueBoxOutput("average_age", width = 4),
          valueBoxOutput("youngest_age", width = 4),
          valueBoxOutput("oldest_age", width = 4)
          
        ),
        
        fluidRow(
          
          box(
            title = "Age Distribution",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_histogram", height = 320)
          ),
          
          box(
            title = "Animals by Birth Year",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("birth_year_plot", height = 320)
          )
          
        )
        
      ),
      
      # ===================================================
      # ANIMAL REGISTER
      # ===================================================
      
      tabItem(
        tabName = "register",
        
        fluidRow(
          
          box(
            title = "Animal Register",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            downloadButton(
              "download_data",
              "Download Animal Register"
            ),
            
            br(),
            br(),
            
            DTOutput("animal_table")
            
          )
          
        )
        
      )
      
    )
    
  )
  
)

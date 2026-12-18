# =========================================================
# WILDLIFE POPULATION DASHBOARD - USER INTERFACE
# File: ui.R
# =========================================================

library(shiny)
library(shinydashboard)
library(DT)

ui <- dashboardPage(
  skin = "green",
  title = "Wildlife Population Dashboard",
  dashboardHeader(
    title = "Wildlife Population Dashboard",
    titleWidth = 300,
    disable = TRUE
  ),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        body {
          background: #f4f7f4;
          font-family: Arial, sans-serif;
        }

        .main-header, .main-sidebar, .main-footer {
          display: none !important;
        }

        .content-wrapper, .right-side {
          background: #f4f7f4 !important;
          margin-left: 0 !important;
          padding-top: 0 !important;
        }

        .content { padding: 20px !important; }

        .dashboard-brand-header {
          display: flex;
          justify-content: flex-end;
          align-items: center;
          padding: 8px 4px 14px 4px;
        }

        .dashboard-brand-header h2 {
          color: #245c38;
          font-size: 23px;
          font-weight: 700;
          margin: 0;
          text-align: right;
        }

        .floating-navigation {
          position: sticky;
          top: 0;
          z-index: 1000;
          background: rgba(255,255,255,.97);
          padding: 14px 20px;
          margin-bottom: 20px;
          border: 1px solid #e8eee9;
          border-radius: 14px;
          box-shadow: 0 4px 14px rgba(36,92,56,.06);
          display: flex;
          justify-content: center;
          align-items: center;
        }

        .floating-navigation .shiny-options-group {
          display: flex;
          flex-wrap: wrap;
          justify-content: center;
          gap: 8px;
        }

        .floating-navigation .radio-inline {
          margin: 0 !important;
          padding: 10px 15px;
          border-radius: 9px;
          background: #f0f4f0;
          color: #52665a;
          font-weight: 600;
          cursor: pointer;
        }

        .floating-navigation .radio-inline:has(input:checked) {
          background: #dcecdf;
          color: #245c38;
        }

        .floating-navigation input[type='radio'] {
          display: none;
        }

        .dashboard-layout {
          display: flex;
          align-items: flex-start;
          gap: 20px;
        }

        .floating-filter-panel {
          width: 270px;
          min-width: 270px;
          background: #ffffff;
          padding: 20px;
          border: 1px solid #e8eee9;
          border-radius: 14px;
          box-shadow: 0 4px 14px rgba(36,92,56,.06);
          position: sticky;
          top: 88px;
        }

        .filter-heading {
          color: #245c38;
          font-weight: 700;
          margin: 4px 0 18px 0;
        }

        .floating-filter-panel .control-label {
          color: #52665a;
          font-weight: 600;
        }

        .floating-filter-panel .form-control {
          border: 1px solid #dfe8e1;
          border-radius: 8px;
          box-shadow: none;
        }

        .upload-note {
          color: #829187;
          font-size: 12px;
          line-height: 1.5;
        }

        .dashboard-main-content {
          flex: 1;
          min-width: 0;
        }

        .dashboard-main-content .nav-tabs {
          display: none !important;
        }

        .dashboard-main-content .tab-content {
          padding-top: 0;
        }

        .dashboard-main-content h3 {
          color: #245c38;
          font-weight: 700;
          margin: 4px 0 20px 0;
        }

        .box {
          background: #ffffff !important;
          border: 1px solid #e3e9e4 !important;
          border-top: 1px solid #e3e9e4 !important;
          border-radius: 14px !important;
          box-shadow: 0 4px 14px rgba(36,92,56,.05) !important;
          margin-bottom: 22px !important;
        }

        .box-header {
          background: #ffffff !important;
          color: #245c38 !important;
          border-bottom: 1px solid #eef2ee !important;
          border-radius: 14px 14px 0 0 !important;
        }

        .box-header .box-title {
          color: #245c38 !important;
          font-size: 15px !important;
          font-weight: 700 !important;
        }

        .box.box-solid > .box-header {
          background: #ffffff !important;
          color: #245c38 !important;
        }

        .box.box-solid > .box-header .box-title {
          color: #245c38 !important;
        }

        .box-header {
          padding: 15px 18px 8px 18px !important;
        }

        .box-title {
          color: #245c38 !important;
          font-size: 15px !important;
          font-weight: 700 !important;
        }

        .box-body { padding: 18px !important; }

        .small-box {
          border-radius: 13px !important;
          overflow: hidden;
          box-shadow: 0 4px 12px rgba(36,92,56,.08) !important;
        }

        .small-box h3 { font-weight: 700 !important; }
        .small-box p {
          font-size: 13px !important;
          font-weight: 500 !important;
        }

        .btn-success {
          background: #398653;
          border-color: #398653;
          border-radius: 8px;
        }

        .fact-card {
          background: #f4f9f5;
          border-left: 5px solid #398653;
          border-radius: 10px;
          padding: 14px 18px;
          margin-bottom: 14px;
          color: #34493b;
          font-size: 15px;
          line-height: 1.55;
        }

        @media (max-width: 900px) {
          .dashboard-layout { flex-direction: column; }
          .floating-filter-panel {
            width: 100%;
            min-width: 100%;
            position: relative;
            top: 0;
          }
          .dashboard-brand-header { justify-content: center; }
          .dashboard-brand-header h2 { text-align: center; }
          .floating-navigation { justify-content: center; }
          .floating-navigation .shiny-options-group {
            justify-content: center;
          }
        }
      "))
    ),
    
    # Dashboard title at the top-right
    div(
      class = "dashboard-brand-header",
      h2("Wildlife Population Dashboard")
    ),
    
    # Floating navigation
    div(
      class = "floating-navigation",
      radioButtons(
        inputId = "nav_tabs",
        label = NULL,
        choiceNames = list(
          tagList(icon("home"), " Overview"),
          tagList(icon("users"), " Demographics"),
          tagList(icon("hatching_chick"), " Reproduction"),
          tagList(icon("binoculars"), " Sighting Log"),
          tagList(icon("list"), " Animal Register"),
          tagList(icon("book"), " Data Dictionary"),
          tagList(icon("lightbulb"), " Did You Know?")
        ),
        choiceValues = c(
          "overview", "demographics", "reproduction",
          "sightings", "register", "dictionary", "didyouknow"
        ),
        selected = "overview",
        inline = TRUE
      )
    ),
    
    div(
      class = "dashboard-layout",
      
      # Floating upload and filter panel
      div(
        class = "floating-filter-panel",
        h4(class = "filter-heading", "Data and Population Filters"),
        fileInput(
          "file",
          "Upload Excel Workbook",
          accept = c(".xlsx", ".xls")
        ),
        div(
          class = "upload-note",
          "Upload the Excel workbook containing your animal records and supporting worksheets."
        ),
        hr(),
        selectInput(
          "sheet_filter",
          "Source Worksheet",
          choices = c("All Worksheets"),
          selected = "All Worksheets"
        ),
        selectInput(
          "species_filter",
          "Species",
          choices = "All",
          selected = "All"
        ),
        selectInput(
          "sex_filter",
          "Sex",
          choices = c("All", "Male", "Female", "Unknown"),
          selected = "All"
        ),
        selectInput(
          "age_class_filter",
          "Age Class",
          choices = "All",
          selected = "All"
        ),
        selectInput(
          "age_category_filter",
          "Age Category",
          choices = "All",
          selected = "All"
        ),
        hr(),
        helpText("Filters apply to the animal population graphs and register.")
      ),
      
      # Main content
      div(
        class = "dashboard-main-content",
        tabsetPanel(
          id = "main_tabs",
          type = "hidden",
          selected = "overview",
          
          tabPanel(
            title = "Overview",
            value = "overview",
            h3("Population Overview"),
            fluidRow(
              valueBoxOutput("total_population", width = 3),
              valueBoxOutput("male_population", width = 3),
              valueBoxOutput("female_population", width = 3),
              valueBoxOutput("unknown_population", width = 3)
            ),
            fluidRow(
              box(
                title = "Population by Age Class",
                width = 6, solidHeader = FALSE,
                plotOutput("age_class_plot", height = 400)
              ),
              box(
                title = "Age Distribution (Pyramid)",
                width = 6, solidHeader = FALSE,
                plotOutput("age_histogram", height = 400)
              )
            ),
            fluidRow(
              box(
                title = "Population by Age Category",
                width = 6, solidHeader = FALSE,
                plotOutput("age_category_plot", height = 300)
              ),
              box(
                title = "Notch Status",
                width = 6, solidHeader = FALSE,
                plotOutput("notch_plot", height = 300)
              )
            )
          ),
          
          tabPanel(
            title = "Demographics",
            value = "demographics",
            h3("Population Demographics"),
            fluidRow(
              box(
                title = "Population by Sex",
                width = 6, solidHeader = FALSE,
                plotOutput("demographic_sex_plot", height = 300)
              ),
              box(
                title = "Sex by Age Class",
                width = 6, solidHeader = FALSE,
                plotOutput("sex_age_class_plot", height = 300)
              )
            ),
            fluidRow(
              box(
                title = "Age Category by Sex",
                width = 6, solidHeader = FALSE,
                plotOutput("age_category_sex_plot", height = 300)
              ),
              box(
                title = "Mortality Records by Year",
                width = 6, solidHeader = FALSE,
                plotOutput("mortality_year_plot", height = 300)
              )
            ),
            fluidRow(
              valueBoxOutput("total_mortality", width = 4),
              valueBoxOutput("latest_mortality_year", width = 4),
              valueBoxOutput("mortality_records", width = 4)
            )
          ),
          
          tabPanel(
            title = "Reproduction",
            value = "reproduction",
            h3("Reproduction Monitoring"),
            fluidRow(
              valueBoxOutput("total_births", width = 4),
              valueBoxOutput("mature_females", width = 4),
              valueBoxOutput("mature_males", width = 4)
            ),
            fluidRow(
              box(
                title = "Mature Population by Sex",
                width = 6, solidHeader = FALSE,
                plotOutput("mature_sex_plot", height = 300)
              ),
              box(
                title = "Births by Year",
                width = 6, solidHeader = FALSE,
                plotOutput("birth_year_plot", height = 300)
              )
            )
          ),
          
          tabPanel(
            title = "Sighting Log",
            value = "sightings",
            h3("Animal Sighting and Follow-up Monitoring"),
            fluidRow(
              valueBoxOutput("green_rhinos", width = 3),
              valueBoxOutput("amber_rhinos", width = 3),
              valueBoxOutput("red_rhinos", width = 3),
              valueBoxOutput("unrecorded_rhinos", width = 3)
            ),
            fluidRow(
              box(
                title = "Latest Sighting Status",
                width = 12, solidHeader = FALSE,
                DTOutput("sighting_status_table")
              )
            ),
            fluidRow(
              box(
                title = "Sighting History",
                width = 12, solidHeader = FALSE,
                DTOutput("sighting_history_table")
              )
            )
          ),
          
          tabPanel(
            title = "Animal Register",
            value = "register",
            h3("Animal Register"),
            fluidRow(
              box(
                title = "Animal Population Records",
                width = 12, solidHeader = FALSE,
                downloadButton(
                  "download_data",
                  "Download Filtered Register",
                  class = "btn-success"
                ),
                br(), br(),
                DTOutput("animal_table")
              )
            )
          ),
          
          tabPanel(
            title = "Data Dictionary",
            value = "dictionary",
            h3("Data Dictionary"),
            fluidRow(
               box(
                title = "Terms, Concepts and Formulas",
                width = 12, solidHeader = FALSE,
                downloadButton(
                  "download_dictionary",
                  "Download Dictionary",
                  class = "btn-success"
                ),
                br(), br(),
                DTOutput("dictionary_table")
              )
            )
          ),

          tabPanel(
            title = "Did You Know?",
            value = "didyouknow",
            h3("Did You Know?"),
            fluidRow(
              box(
                title = "Rhino Facts",
                width = 12, solidHeader = FALSE,
                div(class = "fact-card",
                    "A rhino's horn is made of keratin, the same material as our fingernails. It has no bony core, unlike the horns of other mammals."),
                div(class = "fact-card",
                    "Only five rhino species remain: two in Africa (black and white) and three in Asia."),
                div(class = "fact-card",
                    "Rhino pregnancy lasts 15 to 16 months, and only the elephant's is longer."),
                div(class = "fact-card",
                    "Newborn calves can stand and start nursing two to three hours after birth."),
                div(class = "fact-card",
                    "Rhinos have poor eyesight but excellent hearing. They also respond to the alarm calls of sharper-eyed wildlife, such as the oxpecker bird."),
                div(class = "fact-card",
                    "A group of rhinos is sometimes called a \"crash.\""),
                div(class = "fact-card",
                    "Rhino horns can grow back, usually in about 18 months to two years."),
                div(class = "fact-card",
                    "The white rhino's name likely comes from the Dutch word \"wijd\", meaning wide, which refers to its wide mouth. That means \"white\" has nothing to do with colour.")
              )
            )
          )
        )
      )
    )
  )
)
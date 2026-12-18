
# =========================================================
# WILDLIFE POPULATION DASHBOARD - SERVER
# File: server.R
# =========================================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(DT)
library(stringr)
library(lubridate)

# ---------------------------------------------------------
# DATA DICTIONARY (terms, concepts and formulas)
# ---------------------------------------------------------

data_dictionary <- data.frame(
  Section = c(
    rep("Term", 26),
    rep("Concept", 3),
    rep("Formula", 2)
  ),
  Term = c(
    "Adult",
    "Age Category",
    "Age Class",
    "Alive",
    "Area not available to rhinos",
    'Births to "clean" females',
    "Births to recognizable females",
    "Carcasses with no ID yet",
    "Conservation Authority",
    "Date Calc",
    "Date released",
    "Deaths of known animals",
    "Deceased",
    "Introduced",
    "Juvenile/Calf",
    "Notch",
    "Park Name",
    "Park Size",
    "Population estimate (N)",
    "Removed",
    "Reporting Year",
    "Source",
    "Species/Subspecies",
    "Status",
    "Sub-adult",
    "Yearling",
    "Viability",
    "Growth",
    "Harvest",
    "Exponential growth model",
    "Logistic growth model"
  ),
  Meaning = c(
    "A rhino aged 7 years or older.",
    "Life stage by age: Juvenile/Calf (under 1 year), Yearling (1 to under 2), Sub-adult (2 to under 7), Adult (7 and older).",
    "Finer age band, A to F: A under 0.25 years, B 0.25 to under 1, C 1 to under 2, D 2 to under 3.5, E 3.5 to under 7, F 7 and over. Each class sits inside one Age Category.",
    "The rhino is living and counted in the population. It has no Date of Death.",
    "Part of the park rhinos can't use, such as lakes and wetlands.",
    "Definition being confirmed with the data provider.",
    "Calves born to individually identified mothers.",
    "Dead rhinos found whose identity isn't known yet, so not counted as known deaths.",
    "The organisation responsible for managing the park.",
    "The date age is worked out up to: the date of death if the rhino is dead, otherwise the reporting date.",
    "The day the rhino was let out into the park.",
    "Deaths of individually identified rhinos.",
    "The rhino has died. It should have a Date of Death and is not counted in the population.",
    "Rhinos brought into the park from elsewhere in the period.",
    "A rhino under 1 year old.",
    "Ear-cut pattern that identifies one rhino, like a number plate.",
    "The park reporting.",
    "Total park area.",
    "Best estimate of rhinos alive on the stated date.",
    "Rhinos taken out of the park, e.g. moved elsewhere.",
    "The year the figures cover.",
    "Where the rhino came from.",
    "Which rhino the report covers, e.g. black or white.",
    "Whether the rhino is living or has died. Values: Alive or Deceased.",
    "A rhino aged 2 to under 7 years.",
    "A rhino aged 1 to under 2 years.",
    "The likelihood that a wild species or population can survive, reproduce, and adapt over the long term without going locally or globally extinct.",
    "An increase in wild animal populations (population recovery or abundance), or the growth of conservation efforts and the wildlife economy that supports them.",
    "The regulated removal or collection of wild animals, plants, fungi, or their products from their natural habitats for food, materials, cultural practices, or population management.",
    "N_t = N_0 * e^(r*t). Used to understand population growth when resources are not limited. Where: N_t = projected population, N_0 = starting population, r = intrinsic growth rate, t = time.",
    "N_t = K / (1 + ((K - N_0) / N_0) * e^(-r*t)). Accounts for environmental carrying capacity. Where: N_t = projected population, N_0 = starting population, r = intrinsic growth rate, K = carrying capacity, t = time."
  ),
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------
# HELPER FUNCTIONS
# ---------------------------------------------------------

find_column <- function(data, possible_names) {
  
  if (is.null(data) || ncol(data) == 0) {
    return(NULL)
  }
  
  clean_names <- tolower(gsub("[^a-z0-9]", "", names(data)))
  
  possible_names <- tolower(
    gsub("[^a-z0-9]", "", possible_names)
  )
  
  match_index <- match(possible_names, clean_names)
  
  match_index <- match_index[!is.na(match_index)]
  
  if (length(match_index) == 0) {
    return(NULL)
  }
  
  names(data)[match_index[1]]
}


safe_date <- function(x) {
  
  if (inherits(x, "Date")) {
    return(as.Date(x))
  }
  
  if (inherits(x, "POSIXct") || inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  
  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  x <- trimws(as.character(x))
  
  parsed <- suppressWarnings(
    lubridate::parse_date_time(
      x,
      orders = c(
        "ymd", "dmy", "mdy", "Ymd", "dmY", "mdY",
        "d/m/Y", "m/d/Y", "Y-m-d", "d-b-Y"
      )
    )
  )
  
  as.Date(parsed)
}


standardise_sex <- function(x) {
  
  x <- tolower(trimws(as.character(x)))
  
  dplyr::case_when(
    x %in% c("m", "male", "bull") ~ "Male",
    x %in% c("f", "female", "cow") ~ "Female",
    TRUE ~ "Unknown"
  )
}


dashboard_colours <- c(
  dark_green = "#245C38",
  forest_green = "#398653",
  medium_green = "#65A879",
  light_green = "#A8CDB0",
  pale_green = "#DCECDF",
  grey_green = "#82978A",
  amber = "#D6A545",
  red = "#C96A60",
  blue = "#6D9BB0",
  purple = "#9279A8"
)


dashboard_plot_theme <- function() {
  
  theme_minimal(base_size = 12) +
    
    theme(
      plot.background = element_rect(
        fill = "white",
        colour = NA
      ),
      
      panel.background = element_rect(
        fill = "white",
        colour = NA
      ),
      
      plot.title = element_text(
        colour = "#245C38",
        size = 15,
        face = "bold",
        hjust = 0,
        margin = margin(b = 15)
      ),
      
      plot.subtitle = element_text(
        colour = "#7A8B80",
        size = 10
      ),
      
      axis.title = element_text(
        colour = "#52665A",
        size = 10,
        face = "bold"
      ),
      
      axis.text = element_text(
        colour = "#66756B",
        size = 10
      ),
      
      panel.grid.major = element_line(
        colour = "#E8EEE9",
        linewidth = 0.5
      ),
      
      panel.grid.minor = element_blank(),
      
      axis.line = element_blank(),
      
      legend.title = element_text(
        colour = "#245C38",
        face = "bold",
        size = 10
      ),
      
      legend.text = element_text(
        colour = "#52665A",
        size = 10
      ),
      
      legend.background = element_blank(),
      
      plot.margin = margin(
        t = 12,
        r = 18,
        b = 12,
        l = 12
      )
    )
}


empty_plot <- function(
    message = "No suitable data is available for this chart."
) {
  
  plot.new()
  
  text(
    0.5,
    0.5,
    labels = message,
    cex = 1.05,
    col = "grey40"
  )
}


# ---------------------------------------------------------
# PROCESS EXCEL WORKBOOK
# ---------------------------------------------------------

process_workbook <- function(file) {
  
  if (
    is.null(file) ||
    length(file) != 1 ||
    !file.exists(file)
  ) {
    stop("The uploaded Excel file could not be found.")
  }
  
  sheets <- readxl::excel_sheets(file)
  
  if (length(sheets) != 5) {
    warning(
      paste(
        "Expected 5 worksheets but found",
        length(sheets)
      )
    )
  }
  
  all_data <- lapply(sheets, function(sheet_name) {
    
    df <- as.data.frame(
      readxl::read_excel(file, sheet = sheet_name)
    )
    
    if (nrow(df) == 0) {
      return(NULL)
    }
    
    # Recognise ID/Name as well as other possible ID headings.
    id_col <- find_column(
      df,
      c(
        "ID/Name",
        "ID",
        "Name",
        "Animal ID",
        "Animal Name",
        "Individual ID"
      )
    )
    
    if (is.null(id_col)) {
      return(NULL)
    }
    
    sex_col <- find_column(
      df,
      c("Sex", "Gender")
    )
    
    notch_col <- find_column(
      df,
      c("Notch", "Notch Status", "Ear Notch")
    )
    
    dob_col <- find_column(
      df,
      c("Date of Birth", "DOB", "Birth Date")
    )
    
    age_col <- find_column(
      df,
      c("Age", "Age years", "Age (years)")
    )
    
    age_class_col <- find_column(
      df,
      c("Age Class", "Age_Class")
    )
    
    age_category_col <- find_column(
      df,
      c("Age Category", "Age_Category")
    )
    
    species_col <- find_column(
      df,
      c("Species", "Species/Subspecies")
    )
    
    # Only worksheets that describe individual animals are registers.
    # Event and sighting logs also contain an animal ID, but they have
    # no sex, age or date of birth, so they must not be counted as animals.
    if (is.null(sex_col) && is.null(age_col) && is.null(dob_col)) {
      return(NULL)
    }
    
    result <- data.frame(
      
      Animal_ID = as.character(df[[id_col]]),
      
      Sex = if (!is.null(sex_col)) {
        standardise_sex(df[[sex_col]])
      } else {
        "Unknown"
      },
      
      Notch = if (!is.null(notch_col)) {
        as.character(df[[notch_col]])
      } else {
        NA_character_
      },
      
      DOB = if (!is.null(dob_col)) {
        safe_date(df[[dob_col]])
      } else {
        as.Date(NA)
      },
      
      Age = if (!is.null(age_col)) {
        suppressWarnings(as.numeric(df[[age_col]]))
      } else {
        NA_real_
      },
      
      Age_Class = if (!is.null(age_class_col)) {
        as.character(df[[age_class_col]])
      } else {
        NA_character_
      },
      
      Age_Category = if (!is.null(age_category_col)) {
        as.character(df[[age_category_col]])
      } else {
        NA_character_
      },
      
      Species = if (!is.null(species_col)) {
        as.character(df[[species_col]])
      } else {
        sheet_name
      },
      
      Source_Sheet = sheet_name,
      
      stringsAsFactors = FALSE
    )
    
    # Calculate age from date of birth if age is missing.
    missing_age <- is.na(result$Age) & !is.na(result$DOB)
    
    result$Age[missing_age] <- floor(
      as.numeric(
        difftime(
          Sys.Date(),
          result$DOB[missing_age],
          units = "days"
        )
      ) / 365.25
    )
    
    notch_text <- tolower(trimws(result$Notch))
    
    result$Notch_Status <- dplyr::case_when(
      
      is.na(notch_text) |
        notch_text == "" |
        notch_text %in% c("unknown", "not recorded", "na") ~
        "Not Recorded",
      
      notch_text %in% c(
        "yes",
        "notched",
        "1",
        "true",
        "notch",
        "notched animal"
      ) ~ "Notched",
      
      notch_text %in% c(
        "no",
        "not notched",
        "no notch",
        "0",
        "false",
        "unnotched"
      ) ~ "No Notch",
      
      TRUE ~ "Notched"
    )
    
    result <- result[
      !is.na(result$Animal_ID) &
        trimws(result$Animal_ID) != "",
      ,
      drop = FALSE
    ]
    
    result
    
  })
  
  all_data <- Filter(Negate(is.null), all_data)
  
  if (length(all_data) == 0) {
    
    stop(
      paste(
        "No animal register records were found.",
        "At least one worksheet must contain an ID/Name column."
      )
    )
  }
  
  combined <- dplyr::bind_rows(all_data)
  
  # Keep one record per animal, preferring the first worksheet occurrence.
  combined <- combined %>%
    dplyr::distinct(Animal_ID, .keep_all = TRUE)
  
  combined
}


# ---------------------------------------------------------
# SERVER FUNCTION
# ---------------------------------------------------------

server <- function(input, output, session) {
  
  # Floating radio navigation controls the hidden tabset.
  observeEvent(input$nav_tabs, {
    
    updateTabsetPanel(
      session,
      inputId = "main_tabs",
      selected = input$nav_tabs
    )
    
  }, ignoreInit = TRUE)
  
  
  # -------------------------------------------------------
  # UPLOADED AND PROCESSED ANIMAL REGISTER
  # -------------------------------------------------------
  
  workbook_data <- reactive({
    
    req(input$file)
    
    tryCatch(
      
      process_workbook(input$file$datapath),
      
      error = function(e) {
        
        showNotification(
          paste("Workbook error:", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
        
        NULL
      }
    )
  })
  
  
  observeEvent(workbook_data(), {
    
    data <- workbook_data()
    
    req(data)
    
    updateSelectInput(
      session,
      "sheet_filter",
      choices = c(
        "All Worksheets",
        sort(unique(data$Source_Sheet))
      ),
      selected = "All Worksheets"
    )
    
    updateSelectInput(
      session,
      "species_filter",
      choices = c(
        "All",
        sort(unique(stats::na.omit(data$Species)))
      ),
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "sex_filter",
      choices = c("All", "Male", "Female", "Unknown"),
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "age_class_filter",
      choices = c(
        "All",
        sort(unique(stats::na.omit(data$Age_Class)))
      ),
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "age_category_filter",
      choices = c(
        "All",
        sort(unique(stats::na.omit(data$Age_Category)))
      ),
      selected = "All"
    )
    
  }, ignoreInit = TRUE)
  
  
  filtered_data <- reactive({
    
    data <- workbook_data()
    
    req(data)
    
    if (
      !is.null(input$sheet_filter) &&
      input$sheet_filter != "All Worksheets"
    ) {
      
      data <- dplyr::filter(
        data,
        Source_Sheet == input$sheet_filter
      )
    }
    
    if (
      !is.null(input$species_filter) &&
      input$species_filter != "All"
    ) {
      
      data <- dplyr::filter(
        data,
        Species == input$species_filter
      )
    }
    
    if (
      !is.null(input$sex_filter) &&
      input$sex_filter != "All"
    ) {
      
      data <- dplyr::filter(
        data,
        Sex == input$sex_filter
      )
    }
    
    if (
      !is.null(input$age_class_filter) &&
      input$age_class_filter != "All"
    ) {
      
      data <- dplyr::filter(
        data,
        Age_Class == input$age_class_filter
      )
    }
    
    if (
      !is.null(input$age_category_filter) &&
      input$age_category_filter != "All"
    ) {
      
      data <- dplyr::filter(
        data,
        Age_Category == input$age_category_filter
      )
    }
    
    data
  })
  
  
  # -------------------------------------------------------
  # SUPPORTING WORKSHEETS
  # -------------------------------------------------------
  
  supporting_sheet <- function(pattern) {
    
    req(input$file)
    
    sheet_names <- readxl::excel_sheets(
      input$file$datapath
    )
    
    matched <- sheet_names[
      grepl(
        pattern,
        sheet_names,
        ignore.case = TRUE
      )
    ]
    
    if (length(matched) == 0) {
      return(data.frame())
    }
    
    as.data.frame(
      readxl::read_excel(
        input$file$datapath,
        sheet = matched[1]
      )
    )
  }
  
  
  mortality_data <- reactive({
    supporting_sheet("mortality|death")
  })
  
  
  reproduction_data <- reactive({
    supporting_sheet("reproduction|birth|calving")
  })
  
  
  sighting_data <- reactive({
    supporting_sheet("sighting|monitoring|observation")
  })
  
  
  # =======================================================
  # POPULATION VALUE BOXES
  # =======================================================
  
  output$total_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      nrow(data),
      "Total Population",
      icon = icon("paw"),
      color = "green"
    )
  })
  
  
  output$male_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      sum(data$Sex == "Male", na.rm = TRUE),
      "Male",
      icon = icon("mars"),
      color = "blue"
    )
  })
  
  
  output$female_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      sum(data$Sex == "Female", na.rm = TRUE),
      "Female",
      icon = icon("venus"),
      color = "red"
    )
  })
  
  
  output$unknown_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      sum(data$Sex == "Unknown", na.rm = TRUE),
      "Unknown Sex",
      icon = icon("question"),
      color = "yellow"
    )
  })
  
  
  # =======================================================
  # OVERVIEW PLOTS
  # =======================================================
  
  output$age_class_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age_Class),
        trimws(Age_Class) != ""
      ) %>%
      dplyr::count(Age_Class)
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No age-class information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = reorder(Age_Class, n), y = n)
    ) +
      
      geom_col(
        fill = dashboard_colours["forest_green"],
        width = 0.65
      ) +
      
      geom_text(
        aes(label = n),
        hjust = -0.4,
        colour = "#52665A",
        size = 3.8
      ) +
      
      coord_flip() +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # Age distribution as a population pyramid (2-year bands, males left, females right)
  output$age_histogram <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age),
        Age >= 0,
        Sex %in% c("Male", "Female")
      )
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No male/female age information is available."
      )
      
      return()
    }
    
    upper <- max(2, ceiling((max(data$Age) + 0.001) / 2) * 2)
    
    breaks <- seq(0, upper, by = 2)
    
    band_labels <- paste0(
      head(breaks, -1),
      "-",
      tail(breaks, -1)
    )
    
    data <- data %>%
      dplyr::mutate(
        Age_Band = cut(
          Age,
          breaks = breaks,
          labels = band_labels,
          right = FALSE,
          include.lowest = TRUE
        )
      ) %>%
      dplyr::count(Age_Band, Sex) %>%
      dplyr::mutate(
        Pyramid_Count = ifelse(Sex == "Male", -n, n)
      )
    
    ggplot(
      data,
      aes(
        x = Pyramid_Count,
        y = Age_Band,
        fill = Sex
      )
    ) +
      
      geom_col(width = 0.85) +
      
      geom_vline(
        xintercept = 0,
        colour = "#82978A",
        linewidth = 0.4
      ) +
      
      geom_text(
        aes(
          label = n,
          hjust = ifelse(Pyramid_Count < 0, 1.15, -0.15)
        ),
        colour = "#52665A",
        size = 3.3
      ) +
      
      scale_fill_manual(
        values = c(
          Male = "#6D9BB0",
          Female = "#65A879"
        )
      ) +
      
      scale_x_continuous(
        labels = function(x) abs(x),
        expand = expansion(mult = c(0.15, 0.15))
      ) +
      
      scale_y_discrete(drop = FALSE) +
      
      labs(
        x = "Number of Animals",
        y = "Age (years)",
        fill = "Sex",
        caption = "Each band includes its lower age, e.g. 2-4 means 2 to under 4 years."
      ) +
      
      dashboard_plot_theme()
  })
  
  
  output$age_category_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age_Category),
        trimws(Age_Category) != ""
      ) %>%
      dplyr::count(Age_Category)
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No age-category information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = reorder(Age_Category, n), y = n)
    ) +
      
      geom_col(
        fill = dashboard_colours["light_green"],
        width = 0.65
      ) +
      
      geom_text(
        aes(label = n),
        hjust = -0.4,
        colour = "#52665A",
        size = 3.8
      ) +
      
      coord_flip() +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  output$notch_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::count(Notch_Status)
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No notch information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = Notch_Status, y = n)
    ) +
      
      geom_col(
        fill = dashboard_colours["forest_green"],
        width = 0.6
      ) +
      
      geom_text(
        aes(label = n),
        vjust = -0.4,
        colour = "#52665A",
        size = 4
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # =======================================================
  # DEMOGRAPHICS
  # =======================================================
  
  output$demographic_sex_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::count(Sex)
    
    if (nrow(data) == 0) {
      
      empty_plot()
      
      return()
    }
    
    ggplot(
      data,
      aes(x = Sex, y = n, fill = Sex)
    ) +
      
      geom_col(
        width = 0.62,
        show.legend = FALSE
      ) +
      
      geom_text(
        aes(label = n),
        vjust = -0.4,
        colour = "#52665A",
        size = 4
      ) +
      
      scale_fill_manual(
        values = c(
          Male = "#6D9BB0",
          Female = "#65A879",
          Unknown = "#AAB5AE"
        )
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = NULL,
        y = "Number of Animals"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # Sex by Age Class pyramid
  output$sex_age_class_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age_Class),
        trimws(Age_Class) != "",
        Sex %in% c("Male", "Female")
      ) %>%
      dplyr::count(Age_Class, Sex) %>%
      dplyr::mutate(
        Pyramid_Count = ifelse(Sex == "Male", -n, n),
        Age_Class = factor(
          Age_Class,
          levels = sort(unique(Age_Class))
        )
      )
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No male/female sex and age-class information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(
        x = Pyramid_Count,
        y = Age_Class,
        fill = Sex
      )
    ) +
      
      geom_col(width = 0.72) +
      
      geom_text(
        aes(
          label = n,
          hjust = ifelse(Pyramid_Count < 0, 1.15, -0.15)
        ),
        colour = "#52665A",
        size = 3.5
      ) +
      
      scale_fill_manual(
        values = c(
          Male = "#6D9BB0",
          Female = "#65A879"
        )
      ) +
      
      scale_x_continuous(
        labels = function(x) abs(x),
        expand = expansion(mult = c(0.18, 0.18))
      ) +
      
      labs(
        x = "Number of Animals",
        y = NULL,
        fill = "Sex"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # Age Category by Sex pyramid
  output$age_category_sex_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age_Category),
        trimws(Age_Category) != "",
        Sex %in% c("Male", "Female")
      ) %>%
      dplyr::count(Age_Category, Sex) %>%
      dplyr::mutate(
        Pyramid_Count = ifelse(Sex == "Male", -n, n),
        Age_Category = factor(
          Age_Category,
          levels = sort(unique(Age_Category))
        )
      )
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No male/female age-category and sex information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(
        x = Pyramid_Count,
        y = Age_Category,
        fill = Sex
      )
    ) +
      
      geom_col(width = 0.72) +
      
      geom_text(
        aes(
          label = n,
          hjust = ifelse(Pyramid_Count < 0, 1.15, -0.15)
        ),
        colour = "#52665A",
        size = 3.5
      ) +
      
      scale_fill_manual(
        values = c(
          Male = "#6D9BB0",
          Female = "#65A879"
        )
      ) +
      
      scale_x_continuous(
        labels = function(x) abs(x),
        expand = expansion(mult = c(0.18, 0.18))
      ) +
      
      labs(
        x = "Number of Animals",
        y = NULL,
        fill = "Sex"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # =======================================================
  # MORTALITY
  # =======================================================
  
  mortality_year_data <- reactive({
    
    data <- mortality_data()
    
    if (nrow(data) == 0) {
      return(data.frame())
    }
    
    date_col <- find_column(
      data,
      c(
        "Date of Death",
        "Death Date",
        "Mortality Date",
        "Date",
        "Date Recorded"
      )
    )
    
    if (is.null(date_col)) {
      return(data.frame())
    }
    
    dates <- safe_date(data[[date_col]])
    
    years <- lubridate::year(dates)
    
    data.frame(Year = years) %>%
      dplyr::filter(!is.na(Year)) %>%
      dplyr::count(Year)
  })
  
  
  output$mortality_year_plot <- renderPlot({
    
    data <- mortality_year_data()
    
    if (nrow(mortality_data()) == 0) {
      
      empty_plot(
        "No mortality worksheet found. Add a Mortality or Deaths worksheet."
      )
      
      return()
    }
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No valid date-of-death records were found in the mortality worksheet."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = Year, y = n)
    ) +
      
      geom_col(
        fill = dashboard_colours["red"],
        width = 0.65
      ) +
      
      geom_text(
        aes(label = n),
        vjust = -0.4,
        colour = "#52665A",
        size = 3.8
      ) +
      
      scale_x_continuous(
        breaks = scales::breaks_pretty()
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = "Year",
        y = "Mortality Records"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  output$total_mortality <- renderValueBox({
    
    data <- mortality_data()
    
    valueBox(
      nrow(data),
      "Total Mortality Records",
      icon = icon("heartbeat"),
      color = "red"
    )
  })
  
  
  output$latest_mortality_year <- renderValueBox({
    
    data <- mortality_year_data()
    
    latest <- if (nrow(data) == 0) {
      "N/A"
    } else {
      max(data$Year, na.rm = TRUE)
    }
    
    valueBox(
      latest,
      "Latest Mortality Year",
      icon = icon("calendar"),
      color = "yellow"
    )
  })
  
  
  output$mortality_records <- renderValueBox({
    
    data <- mortality_data()
    
    valueBox(
      nrow(data),
      "Recorded Cases",
      icon = icon("file-text"),
      color = "purple"
    )
  })
  
  
  # =======================================================
  # REPRODUCTION
  # =======================================================
  
  # Birth dates are stored in the individual species worksheets.
  # Read them from the combined animal register.
  birth_date_data <- reactive({
    
    data <- workbook_data()
    
    req(data)
    
    dates <- safe_date(data$DOB)
    
    data.frame(
      Birth_Date = dates,
      Year = lubridate::year(dates)
    ) %>%
      dplyr::filter(!is.na(Birth_Date))
  })
  
  
  output$total_births <- renderValueBox({
    
    data <- birth_date_data()
    
    valueBox(
      nrow(data),
      "Recorded Births",
      icon = icon("baby"),
      color = "green"
    )
  })
  
  
  # The current default maturity threshold is 5 years.
  # Change 5 below if your conservation programme uses another threshold.
  
  output$mature_females <- renderValueBox({
    
    data <- filtered_data() %>%
      dplyr::filter(
        Sex == "Female",
        !is.na(Age),
        Age >= 5
      )
    
    valueBox(
      nrow(data),
      "Mature Females (5+ years)",
      icon = icon("venus"),
      color = "purple"
    )
  })
  
  
  output$mature_males <- renderValueBox({
    
    data <- filtered_data() %>%
      dplyr::filter(
        Sex == "Male",
        !is.na(Age),
        Age >= 5
      )
    
    valueBox(
      nrow(data),
      "Mature Males (5+ years)",
      icon = icon("mars"),
      color = "blue"
    )
  })
  
  
  output$mature_sex_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age),
        Age >= 5,
        Sex %in% c("Male", "Female")
      ) %>%
      dplyr::count(Sex)
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No mature animal records are available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = Sex, y = n, fill = Sex)
    ) +
      
      geom_col(
        width = 0.62,
        show.legend = FALSE
      ) +
      
      geom_text(
        aes(label = n),
        vjust = -0.4,
        colour = "#52665A",
        size = 4
      ) +
      
      scale_fill_manual(
        values = c(
          Male = "#6D9BB0",
          Female = "#65A879"
        )
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = NULL,
        y = "Mature Animals"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  output$birth_year_plot <- renderPlot({
    
    data <- birth_date_data() %>%
      dplyr::filter(!is.na(Year)) %>%
      dplyr::count(Year)
    
    if (nrow(data) == 0) {
      
      empty_plot(
        "No valid birth-year information is available."
      )
      
      return()
    }
    
    ggplot(
      data,
      aes(x = Year, y = n)
    ) +
      
      geom_col(
        fill = dashboard_colours["medium_green"],
        width = 0.65
      ) +
      
      geom_text(
        aes(label = n),
        vjust = -0.4,
        colour = "#52665A",
        size = 3.8
      ) +
      
      scale_x_continuous(
        breaks = scales::breaks_pretty()
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        x = "Birth Year",
        y = "Number of Births"
      ) +
      
      dashboard_plot_theme()
  })
  
  
  # =======================================================
  # SIGHTING AND FOLLOW-UP MONITORING
  # =======================================================
  
  sighting_status_data <- reactive({
    
    data <- sighting_data()
    
    if (nrow(data) == 0) {
      return(data.frame())
    }
    
    status_col <- find_column(
      data,
      c(
        "Status",
        "Alert Status",
        "Monitoring Status",
        "Threshold Status",
        "Risk Status"
      )
    )
    
    if (is.null(status_col)) {
      return(data.frame())
    }
    
    data$Monitoring_Status <- as.character(
      data[[status_col]]
    )
    
    data
  })
  
  
  count_sighting_status <- function(status_values) {
    
    data <- sighting_status_data()
    
    if (
      nrow(data) == 0 ||
      !"Monitoring_Status" %in% names(data)
    ) {
      return(0)
    }
    
    sum(
      tolower(trimws(data$Monitoring_Status)) %in%
        tolower(status_values),
      na.rm = TRUE
    )
  }
  
  
  output$green_rhinos <- renderValueBox({
    
    valueBox(
      count_sighting_status(
        c("green", "low", "low risk", "normal")
      ),
      "Green Status",
      icon = icon("check-circle"),
      color = "green"
    )
  })
  
  
  output$amber_rhinos <- renderValueBox({
    
    valueBox(
      count_sighting_status(
        c("amber", "yellow", "medium", "medium risk")
      ),
      "Amber Status",
      icon = icon("exclamation-circle"),
      color = "yellow"
    )
  })
  
  
  output$red_rhinos <- renderValueBox({
    
    valueBox(
      count_sighting_status(
        c("red", "high", "high risk", "critical")
      ),
      "Red Status",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
  })
  
  
  output$unrecorded_rhinos <- renderValueBox({
    
    sightings <- sighting_data()
    
    animals <- filtered_data()
    
    if (
      nrow(sightings) == 0 ||
      nrow(animals) == 0
    ) {
      
      count <- 0
      
    } else {
      
      id_col <- find_column(
        sightings,
        c(
          "ID",
          "ID/Name",
          "Animal ID",
          "Name",
          "Animal Name"
        )
      )
      
      if (is.null(id_col)) {
        
        count <- 0
        
      } else {
        
        seen_ids <- unique(
          as.character(sightings[[id_col]])
        )
        
        count <- length(
          setdiff(
            unique(animals$Animal_ID),
            seen_ids
          )
        )
      }
    }
    
    valueBox(
      count,
      "Animals Not in Sighting Log",
      icon = icon("question-circle"),
      color = "aqua"
    )
  })
  
  
  output$sighting_status_table <- renderDT({
    
    data <- sighting_status_data()
    
    if (nrow(data) == 0) {
      
      return(
        datatable(
          data.frame(
            Message = paste(
              "No sighting status data was found.",
              "Check the worksheet name and status column."
            )
          ),
          options = list(dom = "t")
        )
      )
    }
    
    datatable(
      data,
      options = list(
        pageLength = 8,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$sighting_history_table <- renderDT({
    
    data <- sighting_data()
    
    if (nrow(data) == 0) {
      
      return(
        datatable(
          data.frame(
            Message = "No sighting records were found."
          ),
          options = list(dom = "t")
        )
      )
    }
    
    datatable(
      data,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  # =======================================================
  # ANIMAL REGISTER AND DOWNLOAD
  # =======================================================
  
  output$animal_table <- renderDT({
    
    data <- filtered_data()
    
    datatable(
      data,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$download_data <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "wildlife_animal_register_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        filtered_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  # =======================================================
  # DATA DICTIONARY
  # =======================================================
  
  output$dictionary_table <- renderDT({
    
    datatable(
      data_dictionary,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  
  output$download_dictionary <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "rhino_data_dictionary_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        data_dictionary,
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
}

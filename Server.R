
# =========================================================
# WILDLIFE POPULATION DASHBOARD
# SERVER - server.R
# =========================================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(DT)
library(lubridate)
library(scales)


# =========================================================
# HELPER: STANDARDISE COLUMN NAMES FOR MATCHING
# =========================================================

clean_names <- function(x) {
  tolower(gsub("[^a-z0-9]", "", x))
}


# =========================================================
# HELPER: FIND A COLUMN
# =========================================================

find_column <- function(df, possible_names) {
  
  actual_names <- names(df)
  
  actual_clean <- clean_names(actual_names)
  possible_clean <- clean_names(possible_names)
  
  index <- match(possible_clean, actual_clean)
  index <- index[!is.na(index)]
  
  if (length(index) == 0) {
    return(NA_character_)
  }
  
  actual_names[index[1]]
}


# =========================================================
# HELPER: GET A COLUMN OR RETURN MISSING VALUES
# =========================================================

get_column <- function(df, column, default = NA) {
  
  if (is.na(column) || length(column) == 0) {
    return(rep(default, nrow(df)))
  }
  
  df[[column]]
}


# =========================================================
# HELPER: CONVERT DATES
# =========================================================

safe_date <- function(x) {
  
  if (inherits(x, "Date")) {
    return(x)
  }
  
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    return(as.Date(x))
  }
  
  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  x <- trimws(as.character(x))
  
  result <- suppressWarnings(
    lubridate::parse_date_time(
      x,
      orders = c(
        "ymd", "dmy", "mdy",
        "ymd HMS", "dmy HMS",
        "ymd HM", "dmy HM"
      )
    )
  )
  
  as.Date(result)
}


# =========================================================
# HELPER: EMPTY DATA FRAMES
# =========================================================

empty_reproduction <- function() {
  data.frame(
    Mother_ID = character(),
    Species = character(),
    Birth_Date = as.Date(character()),
    Calf_ID = character(),
    Calf_Outcome = character()
  )
}

empty_sightings <- function() {
  data.frame(
    Animal_ID = character(),
    Species = character(),
    Date_Seen = as.Date(character()),
    Time_Seen = character(),
    Location = character(),
    Observer = character(),
    Notes = character()
  )
}

empty_mortality <- function() {
  data.frame(
    Animal_ID = character(),
    Species = character(),
    Date_of_Death = as.Date(character()),
    Sex = character(),
    Cause_of_Death = character()
  )
}


# =========================================================
# MAIN FUNCTION: PROCESS EXCEL WORKBOOK
# =========================================================

process_workbook <- function(file) {
  
  if (!is.character(file) ||
      length(file) != 1 ||
      is.na(file) ||
      !nzchar(file) ||
      !file.exists(file)) {
    
    stop("The uploaded Excel file path is invalid.")
  }
  
  sheets <- readxl::excel_sheets(file)
  
  if (length(sheets) == 0) {
    stop("No worksheets were found in the workbook.")
  }
  
  # Read all worksheets
  workbook <- lapply(sheets, function(sheet) {
    
    df <- as.data.frame(
      readxl::read_excel(file, sheet = sheet)
    )
    
    df <- df[
      rowSums(!is.na(df)) > 0,
      ,
      drop = FALSE
    ]
    
    df
  })
  
  names(workbook) <- sheets
  
  
  # =======================================================
  # IDENTIFY DEMOGRAPHIC WORKSHEETS
  # =======================================================
  
  demographic_data <- list()
  
  for (sheet in sheets) {
    
    df <- workbook[[sheet]]
    
    sheet_name <- clean_names(sheet)
    
    # Exclude the specialist worksheets
    specialist_sheet <- grepl(
      "reproduction|birth|sighting|mortality|death",
      sheet_name
    )
    
    if (specialist_sheet) next
    
    id_col <- find_column(
      df,
      c("ID/Name", "ID", "Name", "Animal ID")
    )
    
    sex_col <- find_column(df, "Sex")
    
    dob_col <- find_column(
      df,
      c("Date_of_Birth", "Date of Birth", "DOB")
    )
    
    age_col <- find_column(
      df,
      c("Age(years)", "Age", "Age Years")
    )
    
    notch_col <- find_column(df, "Notch")
    
    age_class_col <- find_column(
      df,
      c("Age_Class", "Age Class")
    )
    
    age_category_col <- find_column(
      df,
      c("Age_Category", "Age Category")
    )
    
    # A demographic worksheet must have ID, Sex,
    # and at least one other demographic field.
    has_demographic_fields <- any(
      !is.na(c(
        dob_col,
        age_col,
        notch_col,
        age_class_col,
        age_category_col
      ))
    )
    
    if (
      !is.na(id_col) &&
      !is.na(sex_col) &&
      has_demographic_fields
    ) {
      
      demographic_data[[sheet]] <- data.frame(
        
        Animal_ID = as.character(
          get_column(df, id_col)
        ),
        
        Sex = as.character(
          get_column(df, sex_col)
        ),
        
        Notch = as.character(
          get_column(df, notch_col)
        ),
        
        DOB = safe_date(
          get_column(df, dob_col)
        ),
        
        Age = suppressWarnings(
          as.numeric(
            as.character(
              get_column(df, age_col)
            )
          )
        ),
        
        Age_Class = as.character(
          get_column(df, age_class_col)
        ),
        
        Age_Category = as.character(
          get_column(df, age_category_col)
        ),
        
        Source_Sheet = sheet,
        
        stringsAsFactors = FALSE
      )
    }
  }
  
  
  if (length(demographic_data) == 0) {
    stop(
      paste(
        "No demographic worksheets were found.",
        "At least one worksheet must contain an animal ID,",
        "Sex and another demographic field."
      )
    )
  }
  
  
  # Combine demographic worksheets
  population <- dplyr::bind_rows(demographic_data)
  
  
  # =======================================================
  # CLEAN POPULATION DATA
  # =======================================================
  
  population <- population %>%
    dplyr::mutate(
      
      dplyr::across(
        c(
          Animal_ID,
          Sex,
          Notch,
          Age_Class,
          Age_Category,
          Source_Sheet
        ),
        ~ trimws(as.character(.x))
      ),
      
      Sex = dplyr::case_when(
        tolower(Sex) %in% c("m", "male") ~ "Male",
        tolower(Sex) %in% c("f", "female") ~ "Female",
        is.na(Sex) | Sex == "" ~ "Unknown",
        TRUE ~ Sex
      ),
      
      Age_Class = dplyr::if_else(
        is.na(Age_Class) | Age_Class == "",
        "Unknown",
        Age_Class
      ),
      
      Age_Category = dplyr::if_else(
        is.na(Age_Category) | Age_Category == "",
        "Unknown",
        Age_Category
      ),
      
      Notch_Status = dplyr::case_when(
        is.na(Notch) | Notch == "" ~ "Not Recorded",
        tolower(Notch) %in%
          c("no", "none", "not notched", "n/a") ~ "No Notch",
        TRUE ~ "Notched"
      )
    )
  
  
  # Calculate age where age is missing
  calculated_age <- floor(
    as.numeric(
      difftime(
        Sys.Date(),
        population$DOB,
        units = "days"
      )
    ) / 365.2425
  )
  
  population$Age <- ifelse(
    is.na(population$Age) &
      !is.na(population$DOB),
    calculated_age,
    population$Age
  )
  
  
  # Remove empty demographic records
  population <- population %>%
    dplyr::filter(
      !(
        (is.na(Animal_ID) | Animal_ID == "") &
          Sex == "Unknown" &
          is.na(DOB) &
          is.na(Age) &
          (is.na(Notch) | Notch == "") &
          Age_Class == "Unknown" &
          Age_Category == "Unknown"
      )
    )
  
  
  # =======================================================
  # IDENTIFY REPRODUCTION WORKSHEET
  # =======================================================
  
  reproduction_list <- list()
  
  for (sheet in sheets) {
    
    df <- workbook[[sheet]]
    
    birth_col <- find_column(
      df,
      c(
        "Birth Date",
        "Birth_Date",
        "Date Born",
        "Calving Date",
        "Calf DOB"
      )
    )
    
    mother_col <- find_column(
      df,
      c(
        "Mother ID",
        "Mother_ID",
        "Dam ID",
        "Female ID"
      )
    )
    
    calf_col <- find_column(
      df,
      c("Calf ID", "Calf_ID", "Offspring ID")
    )
    
    sheet_name <- clean_names(sheet)
    
    if (
      !is.na(birth_col) &&
      (
        !is.na(mother_col) ||
        grepl("reproduction|birth", sheet_name)
      )
    ) {
      
      reproduction_list[[sheet]] <- data.frame(
        
        Mother_ID = as.character(
          get_column(df, mother_col)
        ),
        
        Species = as.character(
          get_column(
            df,
            find_column(df, "Species")
          )
        ),
        
        Birth_Date = safe_date(
          get_column(df, birth_col)
        ),
        
        Calf_ID = as.character(
          get_column(df, calf_col)
        ),
        
        Calf_Outcome = as.character(
          get_column(
            df,
            find_column(
              df,
              c("Calf Outcome", "Birth Outcome", "Outcome")
            )
          )
        ),
        
        stringsAsFactors = FALSE
      )
    }
  }
  
  reproduction <- if (length(reproduction_list) > 0) {
    dplyr::bind_rows(reproduction_list)
  } else {
    empty_reproduction()
  }
  
  
  # =======================================================
  # IDENTIFY SIGHTING WORKSHEET
  # =======================================================
  
  sighting_list <- list()
  
  for (sheet in sheets) {
    
    df <- workbook[[sheet]]
    
    id_col <- find_column(
      df,
      c("Animal ID", "ID/Name", "ID", "Name")
    )
    
    date_col <- find_column(
      df,
      c(
        "Date Seen",
        "Date_Seen",
        "Sighting Date",
        "Observation Date"
      )
    )
    
    sheet_name <- clean_names(sheet)
    
    if (
      !is.na(id_col) &&
      !is.na(date_col) &&
      grepl("sighting|observation", sheet_name)
    ) {
      
      sighting_list[[sheet]] <- data.frame(
        
        Animal_ID = as.character(
          get_column(df, id_col)
        ),
        
        Species = as.character(
          get_column(
            df,
            find_column(df, "Species")
          )
        ),
        
        Date_Seen = safe_date(
          get_column(df, date_col)
        ),
        
        Time_Seen = as.character(
          get_column(
            df,
            find_column(df, c("Time Seen", "Time"))
          )
        ),
        
        Location = as.character(
          get_column(
            df,
            c(
              find_column(df, "Location"),
              find_column(df, "Area"),
              find_column(df, "Last Seen Location")
            )[1]
          )
        ),
        
        Observer = as.character(
          get_column(df, c(
            find_column(df, "Observer"),
            find_column(df, "Recorded By")
          )[1])
        ),
        
        Notes = as.character(
          get_column(df, find_column(df, "Notes"))
        ),
        
        stringsAsFactors = FALSE
      )
    }
  }
  
  sightings <- if (length(sighting_list) > 0) {
    dplyr::bind_rows(sighting_list)
  } else {
    empty_sightings()
  }
  
  
  # =======================================================
  # IDENTIFY MORTALITY WORKSHEET
  # =======================================================
  
  mortality_list <- list()
  
  for (sheet in sheets) {
    
    df <- workbook[[sheet]]
    
    id_col <- find_column(
      df,
      c("Animal ID", "ID/Name", "ID", "Name")
    )
    
    death_col <- find_column(
      df,
      c(
        "Date of Death",
        "Date_of_Death",
        "Death Date",
        "Date Died"
      )
    )
    
    sheet_name <- clean_names(sheet)
    
    if (
      !is.na(id_col) &&
      !is.na(death_col) &&
      grepl("mortality|death", sheet_name)
    ) {
      
      mortality_list[[sheet]] <- data.frame(
        
        Animal_ID = as.character(
          get_column(df, id_col)
        ),
        
        Species = as.character(
          get_column(
            df,
            find_column(df, "Species")
          )
        ),
        
        Date_of_Death = safe_date(
          get_column(df, death_col)
        ),
        
        Sex = as.character(
          get_column(df, find_column(df, "Sex"))
        ),
        
        Cause_of_Death = as.character(
          get_column(
            df,
            c(
              find_column(df, "Cause of Death"),
              find_column(df, "Cause")
            )[1]
          )
        ),
        
        stringsAsFactors = FALSE
      )
    }
  }
  
  mortality <- if (length(mortality_list) > 0) {
    dplyr::bind_rows(mortality_list)
  } else {
    empty_mortality()
  }
  
  
  # Return all processed datasets
  list(
    population = population,
    reproduction = reproduction,
    sightings = sightings,
    mortality = mortality
  )
}


# =========================================================
# SHINY SERVER
# =========================================================

server <- function(input, output, session) {
  
  
  # =======================================================
  # READ UPLOADED WORKBOOK
  # =======================================================
  
  workbook_data <- shiny::reactive({
    
    shiny::req(input$file)
    
    file_path <- input$file$datapath
    
    shiny::req(
      is.character(file_path),
      length(file_path) == 1,
      !is.na(file_path),
      nzchar(file_path),
      file.exists(file_path)
    )
    
    process_workbook(file_path)
  })
  
  
  # =======================================================
  # INDIVIDUAL DATASETS
  # =======================================================
  
  population_data <- shiny::reactive({
    workbook_data()$population
  })
  
  reproduction_data <- shiny::reactive({
    workbook_data()$reproduction
  })
  
  sightings_data <- shiny::reactive({
    workbook_data()$sightings
  })
  
  mortality_data <- shiny::reactive({
    workbook_data()$mortality
  })
  
  
  # =======================================================
  # UPDATE FILTERS
  # =======================================================
  
  observeEvent(population_data(), {
    
    data <- population_data()
    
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
      "sex_filter",
      choices = c(
        "All",
        sort(unique(data$Sex))
      ),
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "age_class_filter",
      choices = c(
        "All",
        sort(unique(data$Age_Class))
      ),
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "age_category_filter",
      choices = c(
        "All",
        sort(unique(data$Age_Category))
      ),
      selected = "All"
    )
    
  })
  
  
  # =======================================================
  # FILTER POPULATION DATA
  # =======================================================
  
  filtered_data <- shiny::reactive({
    
    data <- population_data()
    
    if (!is.null(input$sheet_filter) &&
        input$sheet_filter != "All Worksheets") {
      
      data <- data %>%
        dplyr::filter(
          Source_Sheet == input$sheet_filter
        )
    }
    
    if (!is.null(input$sex_filter) &&
        input$sex_filter != "All") {
      
      data <- data %>%
        dplyr::filter(
          Sex == input$sex_filter
        )
    }
    
    if (!is.null(input$age_class_filter) &&
        input$age_class_filter != "All") {
      
      data <- data %>%
        dplyr::filter(
          Age_Class == input$age_class_filter
        )
    }
    
    if (!is.null(input$age_category_filter) &&
        input$age_category_filter != "All") {
      
      data <- data %>%
        dplyr::filter(
          Age_Category == input$age_category_filter
        )
    }
    
    data
  })
  
  
  # =======================================================
  # POPULATION OVERVIEW VALUE BOXES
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
      "Male Population",
      icon = icon("mars"),
      color = "blue"
    )
  })
  
  
  output$female_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      sum(data$Sex == "Female", na.rm = TRUE),
      "Female Population",
      icon = icon("venus"),
      color = "purple"
    )
  })
  
  
  output$unknown_population <- renderValueBox({
    
    data <- filtered_data()
    
    valueBox(
      sum(data$Sex == "Unknown", na.rm = TRUE),
      "Unknown Sex",
      icon = icon("question-circle"),
      color = "yellow"
    )
  })
  
  
  # =======================================================
  # POPULATION OVERVIEW GRAPHS
  # =======================================================
  
  output$sex_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(data, aes(x = Sex, fill = Sex)) +
      geom_bar() +
      theme_minimal() +
      labs(x = "Sex", y = "Number of Animals") +
      theme(legend.position = "none")
  })
  
  
  output$age_class_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(data, aes(x = Age_Class, fill = Age_Class)) +
      geom_bar() +
      theme_minimal() +
      labs(x = "Age Class", y = "Number of Animals") +
      theme(
        legend.position = "none",
        axis.text.x = element_text(angle = 30, hjust = 1)
      )
  })
  
  
  output$age_category_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(data, aes(x = Age_Category, fill = Age_Category)) +
      geom_bar() +
      theme_minimal() +
      labs(x = "Age Category", y = "Number of Animals") +
      theme(
        legend.position = "none",
        axis.text.x = element_text(angle = 30, hjust = 1)
      )
  })
  
  
  output$notch_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(data, aes(x = Notch_Status, fill = Notch_Status)) +
      geom_bar() +
      theme_minimal() +
      labs(x = "Notch Status", y = "Number of Animals") +
      theme(legend.position = "none")
  })
  
  
  # =======================================================
  # POPULATION DEMOGRAPHICS GRAPHS
  # =======================================================
  
  output$demographic_sex_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(data, aes(x = Sex, fill = Sex)) +
      geom_bar() +
      theme_minimal() +
      labs(
        title = "Population by Sex",
        x = "Sex",
        y = "Number of Animals"
      ) +
      theme(legend.position = "none")
  })
  
  
  output$sex_age_class_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(
      data,
      aes(x = Age_Class, fill = Sex)
    ) +
      geom_bar(position = "dodge") +
      theme_minimal() +
      labs(
        x = "Age Class",
        y = "Number of Animals",
        fill = "Sex"
      ) +
      theme(
        axis.text.x = element_text(angle = 30, hjust = 1)
      )
  })
  
  
  output$age_category_sex_plot <- renderPlot({
    
    data <- filtered_data()
    
    ggplot(
      data,
      aes(x = Age_Category, fill = Sex)
    ) +
      geom_bar(position = "dodge") +
      theme_minimal() +
      labs(
        x = "Age Category",
        y = "Number of Animals",
        fill = "Sex"
      ) +
      theme(
        axis.text.x = element_text(angle = 30, hjust = 1)
      )
  })
  
  
  # =======================================================
  # ANNUAL MORTALITY GRAPH
  # =======================================================
  
  output$mortality_year_plot <- renderPlot({
    
    data <- mortality_data()
    
    data <- data %>%
      dplyr::filter(!is.na(Date_of_Death)) %>%
      dplyr::mutate(
        Death_Year = lubridate::year(Date_of_Death)
      ) %>%
      dplyr::count(Death_Year, name = "Deaths")
    
    if (nrow(data) == 0) {
      return(
        ggplot() +
          annotate(
            "text",
            x = 1,
            y = 1,
            label = "No mortality records with valid death dates available."
          ) +
          theme_void()
      )
    }
    
    ggplot(
      data,
      aes(x = Death_Year, y = Deaths)
    ) +
      geom_col(fill = "firebrick") +
      geom_text(
        aes(label = Deaths),
        vjust = -0.4
      ) +
      scale_x_continuous(
        breaks = scales::pretty_breaks()
      ) +
      theme_minimal() +
      labs(
        x = "Year of Death",
        y = "Number of Deaths"
      )
  })
  
  
  output$total_mortality <- renderValueBox({
    
    data <- mortality_data()
    
    valueBox(
      nrow(
        data %>%
          dplyr::filter(!is.na(Date_of_Death))
      ),
      "Recorded Deaths",
      icon = icon("heart-crack"),
      color = "red"
    )
  })
  
  
  output$latest_mortality_year <- renderValueBox({
    
    data <- mortality_data()
    
    years <- lubridate::year(data$Date_of_Death)
    years <- years[!is.na(years)]
    
    latest <- if (length(years) == 0) {
      "N/A"
    } else {
      max(years)
    }
    
    valueBox(
      latest,
      "Latest Death Year",
      icon = icon("calendar"),
      color = "yellow"
    )
  })
  
  
  output$mortality_records <- renderValueBox({
    
    data <- mortality_data()
    
    valueBox(
      nrow(data),
      "Mortality Records",
      icon = icon("file-lines"),
      color = "blue"
    )
  })
  
  
  # =======================================================
  # REPRODUCTION VALUE BOXES
  # =======================================================
  
  output$total_births <- renderValueBox({
    
    data <- reproduction_data()
    
    births <- data %>%
      dplyr::filter(!is.na(Birth_Date))
    
    valueBox(
      nrow(births),
      "Recorded Births",
      icon = icon("baby"),
      color = "green"
    )
  })
  
  
  output$mature_females <- renderValueBox({
    
    data <- filtered_data()
    
    number <- sum(
      data$Sex == "Female" &
        grepl(
          "mature|adult",
          data$Age_Class,
          ignore.case = TRUE
        ),
      na.rm = TRUE
    )
    
    valueBox(
      number,
      "Mature Females",
      icon = icon("venus"),
      color = "purple"
    )
  })
  
  
  output$mature_males <- renderValueBox({
    
    data <- filtered_data()
    
    number <- sum(
      data$Sex == "Male" &
        grepl(
          "mature|adult",
          data$Age_Class,
          ignore.case = TRUE
        ),
      na.rm = TRUE
    )
    
    valueBox(
      number,
      "Mature Males",
      icon = icon("mars"),
      color = "blue"
    )
  })
  
  
  # =======================================================
  # ANNUAL BIRTH TREND
  # =======================================================
  
  output$birth_trend_plot <- renderPlot({
    
    data <- reproduction_data()
    
    births <- data %>%
      dplyr::filter(!is.na(Birth_Date)) %>%
      dplyr::mutate(
        Birth_Year = lubridate::year(Birth_Date)
      ) %>%
      dplyr::count(Birth_Year, name = "Births")
    
    if (nrow(births) == 0) {
      return(
        ggplot() +
          annotate(
            "text",
            x = 1,
            y = 1,
            label = "No valid birth-date information is available."
          ) +
          theme_void()
      )
    }
    
    ggplot(
      births,
      aes(x = Birth_Year, y = Births)
    ) +
      geom_line(
        colour = "darkgreen",
        linewidth = 1.2
      ) +
      geom_point(
        colour = "darkgreen",
        size = 3
      ) +
      geom_text(
        aes(label = Births),
        vjust = -0.8
      ) +
      scale_x_continuous(
        breaks = scales::pretty_breaks()
      ) +
      theme_minimal() +
      labs(
        x = "Year",
        y = "Number of Births"
      )
  })
  
  
  # =======================================================
  # MATURE FEMALE VS MATURE MALE GRAPH
  # =======================================================
  
  output$mature_sex_plot <- renderPlot({
    
    data <- filtered_data()
    
    mature <- data %>%
      dplyr::filter(
        grepl(
          "mature|adult",
          Age_Class,
          ignore.case = TRUE
        ),
        Sex %in% c("Female", "Male")
      ) %>%
      dplyr::count(Sex, name = "Animals")
    
    if (nrow(mature) == 0) {
      return(
        ggplot() +
          annotate(
            "text",
            x = 1,
            y = 1,
            label = paste(
              "No mature animals found.",
              "Check the Age_Class values."
            )
          ) +
          theme_void()
      )
    }
    
    ggplot(
      mature,
      aes(x = Sex, y = Animals, fill = Sex)
    ) +
      geom_col(width = 0.6) +
      geom_text(
        aes(label = Animals),
        vjust = -0.5
      ) +
      theme_minimal() +
      labs(
        x = "Sex",
        y = "Number of Mature Animals"
      ) +
      theme(legend.position = "none")
  })
  
  
  # =======================================================
  # SIGHTING LOG: LATEST SIGHTING PER ANIMAL
  # =======================================================
  
  latest_sightings <- shiny::reactive({
    
    population <- population_data()
    
    sightings <- sightings_data()
    
    if (nrow(sightings) > 0) {
      
      latest <- sightings %>%
        dplyr::filter(
          !is.na(Animal_ID),
          Animal_ID != "",
          !is.na(Date_Seen)
        ) %>%
        dplyr::arrange(
          Animal_ID,
          dplyr::desc(Date_Seen)
        ) %>%
        dplyr::group_by(Animal_ID) %>%
        dplyr::slice(1) %>%
        dplyr::ungroup() %>%
        dplyr::select(
          Animal_ID,
          Last_Seen = Date_Seen,
          Last_Location = Location
        )
      
    } else {
      
      latest <- data.frame(
        Animal_ID = character(),
        Last_Seen = as.Date(character()),
        Last_Location = character()
      )
    }
    
    
    # Use unique animals from the population
    animals <- population %>%
      dplyr::filter(
        !is.na(Animal_ID),
        Animal_ID != ""
      ) %>%
      dplyr::distinct(Animal_ID)
    
    
    result <- dplyr::left_join(
      animals,
      latest,
      by = "Animal_ID"
    )
    
    result <- result %>%
      dplyr::mutate(
        
        Days_Since_Seen = as.integer(
          Sys.Date() - Last_Seen
        ),
        
        Monitoring_Status = dplyr::case_when(
          
          is.na(Last_Seen) ~ "No Record",
          
          Days_Since_Seen <= 7 ~ "Green",
          
          Days_Since_Seen <= 14 ~ "Amber",
          
          Days_Since_Seen > 14 ~ "Red"
          
        )
      )
    
    result
  })
  
  
  # =======================================================
  # SIGHTING STATUS VALUE BOXES
  # =======================================================
  
  output$green_rhinos <- renderValueBox({
    
    data <- latest_sightings()
    
    valueBox(
      sum(data$Monitoring_Status == "Green"),
      "Green: 0–7 Days",
      icon = icon("check-circle"),
      color = "green"
    )
  })
  
  
  output$amber_rhinos <- renderValueBox({
    
    data <- latest_sightings()
    
    valueBox(
      sum(data$Monitoring_Status == "Amber"),
      "Amber: 8–14 Days",
      icon = icon("clock"),
      color = "yellow"
    )
  })
  
  
  output$red_rhinos <- renderValueBox({
    
    data <- latest_sightings()
    
    valueBox(
      sum(data$Monitoring_Status == "Red"),
      "Red: Over 14 Days",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
  })
  
  
  output$unrecorded_rhinos <- renderValueBox({
    
    data <- latest_sightings()
    
    valueBox(
      sum(data$Monitoring_Status == "No Record"),
      "No Sighting Record",
      icon = icon("question-circle"),
      color = "blue"
    )
  })
  
  
  # =======================================================
  # SIGHTING STATUS TABLE
  # =======================================================
  
  output$sighting_status_table <- DT::renderDT({
    
    data <- latest_sightings() %>%
      dplyr::arrange(
        factor(
          Monitoring_Status,
          levels = c(
            "Red",
            "Amber",
            "Green",
            "No Record"
          )
        )
      )
    
    data$Last_Seen <- as.character(data$Last_Seen)
    
    DT::datatable(
      data,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    ) %>%
      DT::formatStyle(
        "Monitoring_Status",
        target = "row",
        backgroundColor = DT::styleEqual(
          c("Green", "Amber", "Red", "No Record"),
          c(
            "#d4edda",
            "#fff3cd",
            "#f8d7da",
            "#e2e3e5"
          )
        )
      )
  })
  
  
  # =======================================================
  # COMPLETE SIGHTING HISTORY
  # =======================================================
  
  output$sighting_history_table <- DT::renderDT({
    
    data <- sightings_data()
    
    if (nrow(data) > 0) {
      
      data <- data %>%
        dplyr::mutate(
          Days_Since_Sighting = as.integer(
            Sys.Date() - Date_Seen
          )
        ) %>%
        dplyr::arrange(
          dplyr::desc(Date_Seen)
        )
    }
    
    DT::datatable(
      data,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  
  # =======================================================
  # AGE ANALYSIS VALUE BOXES
  # =======================================================
  
  output$average_age <- renderValueBox({
    
    data <- filtered_data()
    
    average <- if (
      all(is.na(data$Age))
    ) {
      "N/A"
    } else {
      round(mean(data$Age, na.rm = TRUE), 1)
    }
    
    valueBox(
      average,
      "Average Age (Years)",
      icon = icon("calculator"),
      color = "green"
    )
  })
  
  
  output$youngest_age <- renderValueBox({
    
    data <- filtered_data()
    
    youngest <- if (
      all(is.na(data$Age))
    ) {
      "N/A"
    } else {
      min(data$Age, na.rm = TRUE)
    }
    
    valueBox(
      youngest,
      "Youngest Age (Years)",
      icon = icon("child"),
      color = "blue"
    )
  })
  
  
  output$oldest_age <- renderValueBox({
    
    data <- filtered_data()
    
    oldest <- if (
      all(is.na(data$Age))
    ) {
      "N/A"
    } else {
      max(data$Age, na.rm = TRUE)
    }
    
    valueBox(
      oldest,
      "Oldest Age (Years)",
      icon = icon("paw"),
      color = "purple"
    )
  })
  
  
  # =======================================================
  # AGE HISTOGRAM
  # =======================================================
  
  output$age_histogram <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(
        !is.na(Age),
        Age >= 0
      )
    
    if (nrow(data) == 0) {
      return(
        ggplot() +
          annotate(
            "text",
            x = 1,
            y = 1,
            label = "No valid age information is available."
          ) +
          theme_void()
      )
    }
    
    ggplot(data, aes(x = Age)) +
      geom_histogram(
        bins = 15,
        fill = "darkgreen",
        colour = "white"
      ) +
      theme_minimal() +
      labs(
        x = "Age (Years)",
        y = "Number of Animals"
      )
  })
  
  
  # =======================================================
  # BIRTH YEAR GRAPH
  # =======================================================
  
  output$birth_year_plot <- renderPlot({
    
    data <- filtered_data() %>%
      dplyr::filter(!is.na(DOB)) %>%
      dplyr::mutate(
        Birth_Year = lubridate::year(DOB)
      ) %>%
      dplyr::count(Birth_Year, name = "Animals")
    
    if (nrow(data) == 0) {
      return(
        ggplot() +
          annotate(
            "text",
            x = 1,
            y = 1,
            label = "No valid date-of-birth information is available."
          ) +
          theme_void()
      )
    }
    
    ggplot(
      data,
      aes(x = Birth_Year, y = Animals)
    ) +
      geom_col(fill = "darkgreen") +
      theme_minimal() +
      labs(
        x = "Birth Year",
        y = "Number of Animals"
      )
  })
  
  
  # =======================================================
  # ANIMAL REGISTER
  # =======================================================
  
  output$animal_table <- DT::renderDT({
    
    data <- filtered_data()
    
    DT::datatable(
      data,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  
  # =======================================================
  # DOWNLOAD ANIMAL REGISTER
  # =======================================================
  
  output$download_data <- downloadHandler(
    
    filename = function() {
      paste0(
        "Wildlife_Population_Register_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        filtered_data(),
        file,
        row.names = FALSE
      )
    }
  )
  
}

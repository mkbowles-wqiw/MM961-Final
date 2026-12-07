### Note: repository contains functions.R file since the project brief mentioned that, but this app loads them in directly
### All CSS styling is contained here as well; no separate CSS file is used


library(shiny)
library(tidyverse)
library(ggplot2)
library(ggiraph)
library(nortest)

#load in flagging function from company statistician
flag_points <- function(values, run_threshold = 70, run_length = 3, single_threshold = 140) {
  if (!is.numeric(values)) stop("`values` must be a numeric vector.")
  if (anyNA(values)) stop("`values` contains missing values")
  above <- values > run_threshold
  runs <- rle(above)
  in_long_run <- rep(runs$values & runs$lengths >= run_length, runs$lengths)
  in_long_run | values > single_threshold
}

#load in AD test function from company statistician
ad_pvalue <- function(values) {
  nortest::ad.test(values)$p.value
}

### Specify the UI

ui <- fluidPage(
  title = "Residue Explorer — ThinTin Toy Traders",
  tags$html(lang = "en"),
  tags$header(
    class = "app-header",
    h1("Residue Explorer")
  ),
  tags$head(
    tags$title("Residue Explorer — ThinTin Toy Traders"),
    tags$style(
      HTML(

        ".app-header {
          background-color:#2F7F7B;
          color: white;
          padding: 0.5rem 1rem;
          margin: 0 -15px 1rem -15px;
        }
        
        h1 {
        font-size: 3rem;
        }
        
        h2 {
        font-size: 2.2rem;
        color: #2F7F7B
        }
        
        body {
    font-family: Nunito, sans-serif;
    background-color: #FFF8EE;
        }
        
        .well {
    background-color: #D14069;
    color: #FFFFFF;
        }
        
        .nav-tabs>li.active>a, .nav-tabs>li.active>a:focus, .nav-tabs>li.active>a:hover {
    background-color: #FFF8EE;
        }
        
        .nav-tabs>li>a {
    color: #2F7F7B;
        }
        
        .btn-default {
    background-color: #F2B705;
        }
        
        .shiny-output-error-validation {
    color: white;
        }
        
        .shiny-output-error {
    color: white;
        }
        
        .girafe_container_std svg {
    max-height: none !important;
        }"

      )
    )
  ),
  fluidRow(
    column(
      width = 3,
      h2("Inputs Selection"),
    wellPanel(
      fileInput(inputId =  "selected_file",
                label = "Upload a CSV file:",
                accept = c(".csv")),
      p("Only files in CSV format accepted"),
      uiOutput(outputId = "upload_error"),
      br(),
      selectInput(inputId = "toy_code",
                  label = "Select a product code:",
                  choices = NULL),
      dateRangeInput(inputId = "selected_dates",
                     label = "Select a date range:",
                     start = NA,
                     end = NA),
      checkboxInput(inputId = "RG_toggle",
                    label = strong("Toggle red-green bar plot theme"),
                    value = T),
      numericInput(inputId = "run_threshold",
                   label = "Enter a run threshold:",
                   value = 70,
                   min = 1),
      uiOutput(outputId = "run_threshold_error"),
      numericInput(inputId = "run_length",
                   label = "Enter a run length",
                   value = 3,
                   min = 1),
      uiOutput(outputId = "run_length_error"),
      numericInput(inputId = "single_threshold",
                   label = "Enter a single threshold",
                   value = 140,
                   min = 1),
      uiOutput(outputId = "single_threshold_error")
    ),
    ),
    column(
      width = 9,
      tabsetPanel(
        tabPanel(
        "Tab 1: Residue over time",
            h2("Plot: lubricant residue over time"),
            wellPanel(
              div(role = "img",
                  'aria-label' = "Bar plot showing dates on the x axis and amount of lubricant residue measured on the y axis Points are colored by whether they cross a chosen threshold value.",
                  girafeOutput(outputId = "time_barplot"))
              ),
            br(),
            h2("Table: dates of interest"),
            wellPanel(
              tableOutput(outputId = "table"),
              actionButton(inputId = "clear_button",
                           label = "Clear selected points"),
              actionButton(inputId = "remove_button",
                           label = "Remove points from data"),
              actionButton(inputId = "restore_button",
                           label = "Restore removed points")
              )
            ),
          
      
        tabPanel(
          "Tab 2: Other results",
            h2("Plot: density of positive residue values"),
            wellPanel(
              div(role = "img",
                  'aria-label' = "Density plot showing the freqency of positive residue values",
                  girafeOutput(outputId = "density_plot"))
            ),
            br(),
            h2("Other Results"),
            wellPanel(
              br(),
              strong("Anderson-Darling normality test p-value: "),
              textOutput(outputId = "AD_pvalue", 
                         inline=T),
              br(),
              br(),
              strong("Number of tests with a lubricant residue measurement of 0: "),
              textOutput(outputId = "zero_count", 
                         inline = T)
            )
          )
        )
      )
    )
  )



server <- function(input, output, session) {
  
### Read in data and check for necessary requirements
  data <- reactive({
    req(input$selected_file)
    uploaded <- read.csv(input$selected_file$datapath)
    
    validate(need(names(uploaded)[1] == "date", 
                  "The name of the first column in the uploaded file must be 'date' (case-sensitive)"))
    validate(need(!anyNA(as.Date(uploaded$date, format = "%Y-%m-%d")), 
                  "The 'date' column must have dates in yyyy-mm-dd format"))
    validate(need(!is.unsorted(as.Date(uploaded$date, format = "%Y-%m-%d"), strictly = T), 
                  "Values in the 'date' column must be in chronological order with no duplicates"))
    validate(need(ncol(uploaded) >=2, "The uploaded file must have at least two colums: 'date' and at least one product code"))
    validate(need(all(sapply(uploaded[-1], is.numeric)), "Columns other than 'date' must contain only numeric values"))
    uploaded
  })
  
### Creates output for file upload error messaging (in input panel)
  output$upload_error <- renderUI({
    data()
    NULL
  })
  
### Numeric Input Error checks (in input panel)
  output$run_threshold_error <- renderUI({
    validate(need(!is.na(input$run_threshold), "Error: Input must be a number"))
    validate(need(input$run_threshold %% 1 == 0, "Error: Input must be a whole number"))
    validate(need(input$run_threshold >= 1, "Error: Input must be at least 1"))
  })
  
  output$run_length_error <- renderUI({
    validate(need(!is.na(input$run_length), "Error: Input must be a number"))
    validate(need(input$run_length %% 1 == 0, "Error: Input must be a whole number"))
    validate(need(input$run_length >= 1, "Error: Input must be at least 1"))
  })
  
  output$single_threshold_error <- renderUI({
    validate(need(!is.na(input$single_threshold), "Error: Input must be a number"))
    validate(need(input$single_threshold %% 1 == 0, "Error: Input must be a whole number"))
    validate(need(input$single_threshold >= 1, "Error: Input must be at least 1"))
  })
  
### Update the options for product code selection after file upload
  observeEvent(input$selected_file,
               updateSelectInput(session, 
                                 "toy_code",
                                 choices = names(verified_data()[-1]))) 
  
### Update the options for date range selection after file upload
  observeEvent(input$selected_file,
               updateDateRangeInput(session,
                                    "selected_dates",
                                    start = verified_data()[1,1],
                                    end = verified_data()[nrow(verified_data()), 1],
                                    min = verified_data()[1,1],
                                    max = verified_data()[nrow(verified_data()), 1]))
  
### Create a version of data() that doesn't print errors in the output well panels
  verified_data <- reactive({
    tryCatch(data(), error = function(e) NULL)
  })
  
### Create a version of data that allows for removing points
  analysis_data <- reactive({
    req(verified_data())
    
    df <- verified_data()
    for(i in strsplit(removed_points(), ",")) {
      rows <- as.Date(df$date, format = "%Y-%m-%d") == as.Date(i[2])
      df[rows, i[1]] <- NA
    }
    df
  })
    
### Bar plot over time output
  data_time_plot <- reactive({
    req(analysis_data())
    
    analysis_data() |>
      mutate(date = as.Date(date)) |> 
      rowid_to_column("index") |> 
      select(all_of(input$toy_code), index,date) |> 
      drop_na(all_of(input$toy_code)) |> 
      mutate(flagged = flag_points(.data[[input$toy_code]],input$run_threshold,input$run_length,input$single_threshold))
  })
  
  output$time_barplot <- renderGirafe({
    
    validate(need(input$selected_file, "Note: must upload a file to generate plot"))
    req(data_time_plot())
    
    date_filter_bar <- data_time_plot() |> 
      filter(date >= input$selected_dates[1],
             date <= input$selected_dates[2])
    
    if(input$RG_toggle) {
      values <- c("TRUE" = "#CC0000", 
                  "FALSE" = "#1E7B34")
    }
    else{
      values <- c("TRUE" = "#C75B00", 
                  "FALSE" = "#0B2559")
    }
    
    bar_plot <- date_filter_bar |> 
      ggplot(aes(x = date, 
                 y = .data[[input$toy_code]], 
                 data_id = date,
                 tooltip = paste("Date:",date,"\n Amount: ",.data[[input$toy_code]], "µg"),
                 fill = flagged)) + 
      geom_col_interactive() + 
      scale_fill_manual_interactive(values = values,
                                    labels = c("TRUE" = "Above threshold(s)",
                                               "FALSE" = "Not above threshold(s)"),
                                    name = "Legend") +
      labs(y = "Measured lubricant residue (µg)",
           x = "Date",
           title = "Bar plot of measured residue over time")
    girafe(ggobj = bar_plot,
           width_svg = 10,
           height_svg = 5,
           options = list(opts_hover(css = "fill: gray"),
                          opts_selection(css = "fill: black"),
                          opts_sizing(rescale = T, width = 1)))
  })
  
### Table with points from bar plot
  
  output$table <- renderTable({
    
    validate(need(input$time_barplot_selected, "Note: must select at least one point to generate table"))
    
    data_time_plot() |> 
      filter(date %in% as.Date(input$time_barplot_selected)) |> 
      mutate(date = format(date, "%Y-%m-%d")) |> 
      mutate(Threshold = if_else(flagged, "Above", "Below")) |> 
      select(-flagged) |> 
      rename("measurement (µg)" = input$toy_code)
  })
  
### Create the button to clear the bar plot's selections, and thus the table:
  
  observeEvent(input$clear_button, {
    session$sendCustomMessage(type = "time_barplot_set",
                              message = character(0))
  })
  
### Create the button that removes the selected points from the data
  
  removed_points <- reactiveVal(character(0))
  
  observeEvent(input$remove_button, {
    req(input$time_barplot_selected, input$toy_code)
    
    selection <- paste(input$toy_code, input$time_barplot_selected, sep = ",")
    removed_points(unique(c(removed_points(),selection)))
  })
  
### Create the button that restores the removed data
  
  observeEvent(input$restore_button, {
    removed_points(character(0))
  })
  
### Density Plot 
  
  data_density_plot <- reactive({
    req(analysis_data())
    
    analysis_data() |> 
      select(input$toy_code, date) |> 
      filter(.data[[input$toy_code]] >= 1) |> 
      filter(date >= input$selected_dates[1],
             date <= input$selected_dates[2])
  })
  
  output$density_plot <- renderGirafe({
    validate(need(input$selected_file, "Note: must upload a file to generate plot"))
    req(data_density_plot())
    
    residue_density_Plot <- data_density_plot() |>
      ggplot(aes(x = .data[[input$toy_code]])) +
      geom_histogram_interactive(fill = "#0072B2",
                                 color = "white") + 
      labs(y = "Count",
           x = "Amount of lubricant residue (µg)",
           title = "Histogram of positive residue values")
    girafe(ggobj = residue_density_Plot,
           width_svg = 10,
           height_svg = 5,
           options = list(
             opts_sizing(rescale = T, width = 1)
          )
         )
  })
  
### Other Results Section
  
  # 0 count section
  data_for_0_count <- reactive({
    req(analysis_data(), input$toy_code, input$selected_dates)
    
    analysis_data() |> 
      select(input$toy_code, date) |>
      filter(date >= input$selected_dates[1],
             date <= input$selected_dates[2])
  })

  output$zero_count <- renderText({
    req(data_for_0_count())
    
    zeros <- data_for_0_count()[[input$toy_code]]
    sum(zeros == 0, na.rm = T)
  })
  
  #AD normality test section
  output$AD_pvalue <- renderText({
    req(data_density_plot())
    AD_value <- ad_pvalue(data_density_plot()[[input$toy_code]])
    AD_value
  })
  
}

shinyApp(ui, server)

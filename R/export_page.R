#' UI for the export page.
#'
#' @param id ID of the module.
#'
#' @return Div containing page
export_page_ui <- function(id) {
  ns = NS(id)
  div(
    fluidRow(
      column(8, checkboxGroupInput(inputId = ns("download_choice"),
                                   label = "Select which pieces of information to download:",
                                   choices = c("Summary of latest data (.csv)" = "latest_data",
                                               "Summary of latest results (.csv)" = "latest_results",
                                               "Forest plots (.svg)" = "forest")),
             conditionalPanel(condition = "input.download_choice.includes('forest')", ns = ns,
                              fluidRow(
                                column(6, checkboxGroupInput(inputId = ns("forest_outcome"), label = "Forest plot outcomes",
                                                             choices = c("Cessation" = "cess",
                                                                         "Adverse events" = "AE",
                                                                         "Serious adverse events" = "SAE"))),
                                column(6, checkboxGroupInput(inputId = ns("forest_comparator"), label = "Forest plot comparator",
                                                             choices = c("Nicotine replacement therapy" = "NRT",
                                                                         "Non-nicotine EC" = "Non-nicotine EC",
                                                                         "Behavioural support (or none)" = "Behavioural or none")))
                              ))),
      column(3, downloadButton(ns("download"), label = "Download (.zip)", class = "btn-success", icon = shiny::icon("download")),
             offset = 1)
    )
  )
}


#' Server for the export page.
#'
#' @param id ID of the module.
#' @param latest_data_df Reactive dataframe of summarised latest data
#' @param latest_results_df Reactive dataframe of latest results
#' @param data Complete dataset
#'
#' @return nothing yet
export_page_server <- function(id, latest_data_df, latest_results_df, data) {
  moduleServer(
    id,
    function(input, output, session) {
      
      # Export various items when selected
      output$download <- downloadHandler(
        
        filename = function() {
          "LivingStudios_export.zip"
        },
        
        content = function(file) {
          
          # date of last update
          update_search_date <- latest_data_df() %>% filter(stringr::str_detect(Status, " update")) %>% pull(Search_date) %>% max()
          
          # Indicator for whether latest update is under peer-review
          under_peer_review <- as.logical(max(stringr::str_detect(latest_data_df()$Status, "subject to peer-review")))
          
          # Create temporary directory
          temp_dir <- tempfile()
          dir.create(temp_dir)
          
          # Remove temporary files afterwards
          on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

          # .csv of latest data
          if ("latest_data" %in% input$download_choice) {
            write.csv(latest_data_df(), file.path(temp_dir, "latest_data.csv"), row.names = FALSE)
          }
        
          #.csv of latest results
          if ("latest_results" %in% input$download_choice) {
            write.csv(latest_results_df(), file.path(temp_dir, "latest_results.csv"), row.names = FALSE)
          }
        
          # .svgs of forest plots
          if ("forest" %in% input$download_choice) {
          
            # Generate all selected outcome-comparator combinations
            combinations <- expand.grid(
              outcome = input$forest_outcome,
              comparator = input$forest_comparator,
              stringsAsFactors = FALSE
            )
          
            # Loop through each combination
            for (i in seq_len(nrow(combinations))) {
            
              outcome <- combinations$outcome[i]
              comparator <- combinations$comparator[i]
            
              # Filter to chosen outcome dataset
              if (outcome == "cess") {
                data_df <- data()$cess_df
              } else if (outcome == "AE") {
                data_df <- data()$AE_df
              } else if (outcome == "SAE") {
                data_df <- data()$SAE_df
              }
            
              # Filter to chosen comparator and date
              data_df <- data_df %>%
                filter(
                  Comparator == comparator,
                  Included_Date <= update_search_date &
                    (is.na(Excluded_Date) | Excluded_Date > update_search_date)
                )
            
              # Run meta-analysis
              MA_obj <- metafor::rma.mh(ai = Experimental_cases, ci = Control_cases, n1i = Experimental_N, n2i = Control_N, slab = Study, data = data_df, 
                                        measure = "RR", drop00 = c(TRUE, TRUE), add = c(0.5, 0.5), to = c("only0", "only0"))
            
              # Create SVG file
              svg(
                filename = file.path(temp_dir, paste0("forest_", outcome, "_", comparator, ".svg")),
                width = 12,
                height = 8
              )
            
              # Create forest plot
              metafor::forest(MA_obj, atransf = exp,
                              xlim = c(-8, 5), top = 5, alim = c(log(0.25), log(8)), at = c(log(0.25), log(0.5), log(1), log(2), log(4), log(8)), shade = TRUE,
                              ilab = cbind(Experimental_cases, Experimental_N, Control_cases, Control_N), ilab.xpos = c(-5.75, -4.75, -3.25, -2.25),
                              ilab.lab = c("Events", "Total", "Events", "Total"), cex = 1.25)
              text(c(-5.25, -2.75), MA_obj$k + 2.8, c("EC", comparator), font = 2, cex = 1.3)
              if (under_peer_review) {text(-6, MA_obj$k + 4, "Subject to peer-review", font = 2, cex = 1.5)}
            
              # Close SVG device to save file
              dev.off()
            
            }
          }
          
          # Create ZIP containing all generated files
          files <- list.files(temp_dir, full.names = TRUE)
          
          if (length(files) == 0) {
            stop("No files were selected to be exported.")
          }
          
          zip::zipr(
            zipfile = file,
            files = basename(files),
            root = temp_dir
          )
          
          # Notification of download
          showNotification("Export preparation complete", type = "message", duration = 10)
        
      })
      
    }
  )
}
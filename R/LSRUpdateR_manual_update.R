#' UI for the manual update page of LSRUpdateR page.
#'
#' @param id ID of the module.
#'
#' @return Div containing page
LSRUpdateR_manual_update_ui <- function(id) {
  ns = NS(id)
  
  div(
    fluidRow(
      column(10, bslib::card(
        card_header("User-specified reason for update"),
        card_body(
          uiOutput(ns("update_inputs"))
        )
      )),
      column(2, div(style = "display: flex; flex-direction: column; gap: 20px; margin-bottom: 20px;",
                    actionButton(ns("cancel"), label = "Cancel", icon = shiny::icon("circle-xmark"), class = "btn-warning"),
                    actionButton(ns("confirm"), label = "Confirm", class = "btn-success", icon = shiny::icon("circle-check"))))
    )
  )
  
}

#' Server for the manual update page for LSRUpdateR page.
#'
#' @param id ID of the module
#' @param LSRUpdateR_session Session from LSRUpdateR page (needed for navbar_select)
#' @param new_studies Reactive vector of names of new studies
#' @param activity The latest activity log
#' @param demo_date The current date for the demo
#' @param latest_data_df Reactive dataframe of summarised latest data
#' @param non_peer_review_update ReactiveVal of non-peer reviewed update summary
#' @param results_summary Reactive dataframe of summary of results
#' @param data_object Data object from data page containing reactive objects (includes datasets, last search date, and unique studies)
#' @param thresholds User defined thresholds for LSRUpdateR
#'
#' @return 
LSRUpdateR_manual_update_server <- function(id, LSRUpdateR_session, new_studies, activity, demo_date, latest_data_df, non_peer_review_update, results_summary, data_object, thresholds) {
  moduleServer(
    id,
    function(input, output, session) {
      
      ns <- session$ns
      
      ## Reactive update inputs ##
      #--------------------------#
      output$update_inputs <- renderUI({
        
        fluidRow(
          column(6, checkboxGroupInput(inputId = ns("update_reason"),
                                  label = "Data now available for:",
                                  choices = c("New primary outcome" = "primary",
                                              "New secondary outcome" = "secondary",
                                              "New population group" = "population",
                                              "New intervention type" = "intervention"))),
          column(5, conditionalPanel(condition = "input.update_reason.includes('primary')", ns = ns,
                              textInput(inputId = ns("new_primary"),
                              label = "Specify new primary outcome",
                              placeholder = "Please type the primary outcome(s) for which there is new data available.")),
                    conditionalPanel(condition = "input.update_reason.includes('secondary')", ns = ns,
                                  textInput(inputId = ns("new_secondary"),
                                            label = "Specify new seconday outcome",
                                            placeholder = "Please type the secondary outcome(s) for which there is new data available.")),
                    conditionalPanel(condition = "input.update_reason.includes('population')", ns = ns,
                                  textInput(inputId = ns("new_pop"),
                                            label = "Specify new population group",
                                            placeholder = "Please type the population group(s) for which there is new data available.")),
                    conditionalPanel(condition = "input.update_reason.includes('intervention')", ns = ns,
                                  textInput(inputId = ns("new_int"),
                                            label = "Specify new intervention type",
                                            placeholder = "Please type the intervention type(s) for which there is new data available.")),
                 conditionalPanel(condition = "input.update_reason && input.update_reason.length > 0", ns = ns,
                                  checkboxGroupInput(inputId = ns("studies"),
                                            label = "Select relevant studies",
                                            choices = new_studies() %>% pull(Study))),
                 offset = 1)
        )
        
      })
      
      ## Create reactive text that summarises update ##
      #-----------------------------------------------#
      manual_update_wording <- function(reason, primary_reason, secondary_reason, pop_reason, int_reason, studies) {
        
        # Compile intro sentence regarding studies indicated
        if (length(studies) == 1) {
          study_text <- paste0("The review was updated due to the inclusion of the ", studies, " study, which has data related to ")
        } else if (length(studies) == 2) {
          study_text <- paste0("The review was updated due to the inclusion of the ", studies[1], " and ", studies[2], " studies, which has data related to ")
        } else if (length(studies) >= 3) {
          study_text <- paste0("The review was updated due to the inclusion of the ", paste(studies[-length(studies)], collapse = ", "), " and ", studies[length(studies)], " studies, which has data related to ")
        }
        
        # Ensure words are in lower case
        primary_reason <- tolower(primary_reason)
        secondary_reason <- tolower(secondary_reason)
        pop_reason <- tolower(pop_reason)
        int_reason <- tolower(int_reason)
        
        # Create templates for each update reason
        templates <- list(
          primary = paste0("primary outcome(s), ", primary_reason),
          secondary = paste0("secondary outcome(s), ", secondary_reason),
          population = paste0("population group(s), ", pop_reason),
          intervention = paste0("intervention type(s), ", int_reason)
        )
        
        # Compile depending on number of reasons #
        if (length(reason) == 1) {
          reason_text <- templates[[reason]]
        } else if (length(reason) == 2) {
          reason_text <- paste0(templates[[reason[1]]], ", and ", templates[[reason[2]]])
        } else if (length(reason) == 3) {
          reason_text <- paste0(templates[[reason[1]]], ", ", templates[[reason[2]]], ", and ", templates[[reason[3]]])
        } else if (length(reason) == 4) {
          reason_text <- paste0(templates[[reason[1]]], ", ", templates[[reason[2]]], ", ", templates[[reason[3]]], ", and ", templates[[reason[4]]])
        }
        
        return(
          paste0(study_text, reason_text, ", which previously had no data available in the review.")
        )
      }
      
      
      update_text <- reactive({
        manual_update_wording(reason = input$update_reason, 
                              primary_reason = input$new_primary, 
                              secondary_reason = input$new_secondary, 
                              pop_reason = input$new_pop, 
                              int_reason = input$new_int, 
                              studies = input$studies)
      })
      

      ## User cancels manual update ##
      #------------------------------#
      observe({
      # Do nothing and return to home
        bslib::nav_select("LSRUpdateR_navbar", selected = "home", session = LSRUpdateR_session)
      }) |>
        bindEvent(input$cancel)
      
      ## Update everything when users clicks to confirm ##
      #--------------------------------------------------#
      observe({
        
        # Run LSRUpdateR to obtain new GRADE and interpretation results
        results <- {
          
          # Start spinner
          shinycssloaders::showPageSpinner(type = 7, size = 1.5, caption = "Updating Results")
          
          # Import LSRUpdateR
          source("C:/Users/crn4/OneDrive - University of Leicester/PhD/WP2/3. Create tool/UpdatePredictor.R")
          
          # Unpack data objects
          data <- data_object$data()
          most_recent_search_date <- max(latest_data_df()$Search_date)
          last_update_search_date <- latest_data_df() %>% filter(stringr::str_detect(Status, "update")) %>% pull(Search_date) %>% max()
          
          # Remove any expired studies
          if(nrow(filter(data$cess_df, Excluded_Date < most_recent_search_date)) != 0) {
            data$cess_df <- data$cess_df %>%
              filter(Excluded_Date >= most_recent_search_date | is.na(Excluded_Date))
          }
          if(nrow(filter(data$AE_df, Excluded_Date < most_recent_search_date)) != 0) {
            data$AE_df <- data$AE_df %>%
              filter(Excluded_Date >= most_recent_search_date | is.na(Excluded_Date))
          }
          if(nrow(filter(data$SAE_df, Excluded_Date < most_recent_search_date)) != 0) {
            data$SAE_df <- data$SAE_df %>%
              filter(Excluded_Date >= most_recent_search_date | is.na(Excluded_Date))
          }
          
          # Create combination grid (i.e., all 9 scenarios)
          combinations <- expand.grid(
            dataset = c("cess_df", "AE_df", "SAE_df"),
            comparator = c("NRT", "Non-nicotine EC", "Behavioural or none")
          )
          combinations$outcome <- rep(c("Cessation", "Adverse Events", "Serious Adverse Events"), 3)
          combinations <- combinations %>%
            mutate(
              dataset_short = sub("_df$", "", dataset),
              comparator_short = case_when(
                comparator == "NRT" ~ "NRT",
                comparator == "Non-nicotine EC" ~ "Non-nic",
                comparator == "Behavioural or none" ~ "Behavioural"
              ),
              result_name = paste(comparator_short, dataset_short, sep = "_")
            )
          
          # Run LSRUpdateR for each scenario
          LSRUpdateR_results <- purrr::pmap(
            combinations,
            ~ run_LSRUpdateR(data_obj = data, df_name = ..1, comparator = ..2, outcome = ..3,
                             last_update_search_date, thresholds(), results_summary())
          )
          
          # Assign names to named list
          names(LSRUpdateR_results) <- combinations$result_name
          
          # End spinner
          shinycssloaders::hidePageSpinner()
          
          LSRUpdateR_results
          
        }
        
        ## Extract new GRADE and interpretation ##
        new_results <- {
          # Initialise dataframe
          initial_df <- results_summary() %>% select("Outcome", "Comparator")
          initial_df <- initial_df %>% mutate(GRADE = NA_character_, RoB = NA_integer_, Imprecision = NA_integer_, Inconsistency = NA_integer_, 
                                              Indirectness = NA_integer_, Pubbias = NA_integer_, RR = NA_real_, RR_clin = NA_character_)
          
          # For loop to go through each result and add the relevant data
          for (scenario_name in names(results)) {
            
            # Extract the individual result
            x <- results[[scenario_name]]
            
            # Split item name into components 
            name_parts <- strsplit(scenario_name, "_")[[1]]
            comparator <- name_parts[1]
            outcome <- name_parts[2]
            
            # Identify relevant row
            comparator_label <- unname(comparator_lookup[comparator])
            outcome_label <- unname(outcome_lookup[outcome])
            row_index <- initial_df$Outcome == outcome_label &
              initial_df$Comparator == comparator_label
            
            # Assign GRADE elements
            initial_df$GRADE[row_index] <- tolower(x$GRADE_results$result)
            initial_df$RoB[row_index] <- x$GRADE_results$RoB
            initial_df$Imprecision[row_index] <- x$GRADE_results$Imprecision
            initial_df$Inconsistency[row_index] <- x$GRADE_results$Inconsistency
            initial_df$Indirectness[row_index] <- x$GRADE_results$Indirectness
            initial_df$Pubbias[row_index] <- x$GRADE_results$Pubbias
            
            # Assign estimate
            RR <- as.numeric(exp(x$pooled_results$new_ma$b))
            initial_df$RR[row_index] <- round(RR, 2)
            
            # Obtain clinical thresholds for this scenario
            sub_thresholds <- thresholds() %>% filter(Comparator == comparator_label & Outcome == outcome_label)
            clin_thresholds <- sort(c(sub_thresholds$Value[sub_thresholds$Input == 'pos_clin'],
                                      sub_thresholds$Value[sub_thresholds$Input == 'neg_clin']))
            
            # Add clinical interpretation
            RR_clin <- if (RR > clin_thresholds[2]) {"increase"} else if (RR < clin_thresholds[1]) {"decrease"} else {"no_difference"}
            initial_df$RR_clin[row_index] <- RR_clin
          }
          
          initial_df
        }
        
        # Update activity log
        search_date = max(latest_data_df()$Search_date)
        activity_log <- activity() %>%
          add_row(Date = demo_date(), Category = "Manual Update",
                  Details = paste0("The review was updated to include studies identified up to ", format(search_date, "%d %B %Y"), ".",
                                     update_text()))
        activity(activity_log)
        
        # Update latest unpublished results
        latest_summary <- data.frame(Search_date = search_date,
                                     No_studies = max(latest_data_df()$No_studies),
                                     Reason = update_text())
        non_peer_review_update(latest_summary)
        
        # Navigate back to home page
        bslib::nav_select("LSRUpdateR_navbar", selected = "home", session = LSRUpdateR_session)
        
        # Notify update has happened
        showNotification("Review has been updated. Data throughout LivingStudios will now represent this update.", type = "message", duration = 5)
        
        # Update results_summary LAST
        session$onFlushed(
          function() {
            results_summary(new_results)
          },
          once = TRUE
        )
        
      }) |>
        bindEvent(input$confirm)
      
    }
  )
}
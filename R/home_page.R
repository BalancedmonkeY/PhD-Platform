#' UI for the home page.
#'
#' @param id ID of the module.
#'
#' @return Div containing page
home_page_ui <- function(id) {
  ns = NS(id)
  div(
    # UI components
    fluidRow(
      column(7, 
        home_latest_data_ui(id = ns("latest_data")),
        home_latest_results_ui(id = ns("results"))
      ),
      column(5,
        home_latest_activity_ui(id = ns("latest_activity")),
        home_protocol_ui(id = ns("protocol")),
        home_version_history_ui(id = ns("version_history"))
      )
    )
  )
}


#' Server for the home page.
#'
#' @param id ID of the module
#' @param demo_date The current date for the demo
#' @param activity Reactive activity log
#' @param last_search_date Reactive date for most recent search
#' @param studies Reactive dataframe of unique studies that are included in the review
#' @param results_summary Reactive dataframe of summary of results
#' @param non_peer_review_update ReactiveVal of non-peer reviewed update summary
#' @param published_updates ReactiveVal of all the published updates
#' @param parent_session Parameter to pass the app session through to the other modules
#'
#' @return nothing yet
home_page_server <- function(id, demo_date, activity, last_search_date, studies, results_summary, non_peer_review_update, published_updates, parent_session) {
  moduleServer(
    id,
    function(input, output, session) {
      
      ### Latest Data ###
      #-----------------#
      
      # Take most recent published update
      latest_published_update <- reactive({
        df <- published_updates() %>% filter(Publish_date == max(published_updates()$Publish_date)) %>% select(c("Search_date", "No_studies"))
        df$Status <- paste0("Most recent peer-reviewed update: <a href='", published_updates()$DOI[published_updates()$Publish_date == max(published_updates()$Publish_date)], "' target='_blank'>link here</a>")
        df
      })
      
      # Vector of new studies #
      new_studies <- reactive({
        # Extract last data activity (and what search date was reported)
        previous_search_date <- ifelse(is.null(non_peer_review_update()),
                                       published_updates() %>% filter(Publish_date == max(published_updates()$Publish_date)) %>% select("Search_date"),
                                       non_peer_review_update()$Search_date)
        # Obtain vector of names of latest
        studies() %>% filter(Included_Date > previous_search_date & Included_Date <= last_search_date()) %>%
          select("Study")
      })
      
      # Summary of latest data regardless of update
      latest_data_row <- reactive({
        status_text <- if (nrow(new_studies()) == 0) {
          "All studies are included in latest analysis."
        } else {
          paste0(nrow(new_studies()), 
                 ifelse(nrow(new_studies()) == 1, " study has", " studies have"),
                 " data extracted/updated but not yet included in the analysis")
        }
        df <- data.frame(
          Search_date = as.Date(last_search_date(), "%d-%b-%Y"),
          No_studies = nrow(studies()[studies()$Included_Date <= last_search_date() & studies()$Excluded_Date > last_search_date(),]),
          Status = status_text
        )
        return(df)
      })
      
      
      # Build latest data table #
      latest_data_df <- reactive({
        if (is.null(non_peer_review_update())) {
          rbind(latest_data_row(),
                latest_published_update())
        } else {
          rbind(latest_data_row(),
            non_peer_review_update() %>% select(c("Search_date", "No_studies")) %>% mutate(Status = "Latest update (subject to peer-review)"),
            latest_published_update())
        }
      })
      
      # Render latest data table #
      new_publication <- home_latest_data_server(
        id = "latest_data",
        demo_date = demo_date,
        activity = activity,
        df = latest_data_df,
        non_published_update = non_peer_review_update,
        published = published_updates
      )
      
      
      ### Version History ###
      #---------------------#
      
      # Build version history table #
      version_history_df <- reactive({
        # Published updates
        published <- published_updates() %>%
          mutate(Publish_link = paste0("<a href='", DOI, "' target = '_blank'>", format(Publish_date, "%d %b %Y"), "</a>")) %>%
          select("Publish_link", "Search_date", "Reason") 
        # Latest non-published update (if exists)
        if (!is.null(non_peer_review_update())) {
          latest <- data.frame(
            Publish_link = "In peer-review",
            Search_date = non_peer_review_update()$Search_date,
            Reason = non_peer_review_update()$Reason
          )
        }
        # Combine
        if (is.null(non_peer_review_update())) {
          df <- published
        } else {
          df <- rbind(latest, published)
        }
        df$Search_date <- format(df$Search_date, "%d %B %Y")
        df <- df %>%
          rename("Publication Date" = "Publish_link", "Search Date" = "Search_date", "Reason for Update" = "Reason")
        return(df)
      })
      
      # Render version history table #
      home_version_history_server(
        id = "version_history",
        df = version_history_df
      )
      
      
      ### Latest Activity ###
      #---------------------#
      
      # Render latest activity box
      home_latest_activity_server(
        id = "latest_activity",
        activity_df = activity,
        parent_session = parent_session
      )
      
      
      ### Protocol ###
      #--------------#
      
      # Read in current table of protocol details
      protocol_updates <- reactiveVal(
        readRDS("Saved_dfs/protocol_updates.rds")
      )
      
      # Render protocol updates box
      home_protocol_server(
        id = "protocol",
        demo_date = demo_date,
        activity = activity,
        protocol_df = protocol_updates
      )
      
      # Save activity log for future loads
      
      observe({
        saveRDS(published_updates(), 'Saved_dfs/published_updates.rds')
        saveRDS(protocol_updates(), 'Saved_dfs/protocol_updates.rds')
      })
      
      
      ### Latest Results ###
      #--------------------#
      
      # Render latest results box
      home_latest_results_server(
        id = "results",
        results_summary = results_summary,
        latest_data_df = latest_data_df
      )
      
      
      # Return any objects
      return(list(
        latest_data_df = latest_data_df
      ))
      
    }
  )
}
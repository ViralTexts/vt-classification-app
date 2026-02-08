# Genre Tagging Shiny App
# For tagging 19th century newspaper texts to build training data

library(shiny)
library(tidyverse)
library(googlesheets4)

# ============================================================================
# CONFIGURATION
# ============================================================================

DATA_DIR <- "data"

# Google Sheet for storing tags (replace with your sheet ID)
SHEET_ID <- "1rGukmm7N21xiVogtfzDEcu_I1DxwS_efMlSArNeE-V8"

# Authenticate with cached OAuth token
gs4_auth(cache = ".secrets", email = TRUE)

# Genre taxonomy
GENRES <- c(
  "news", "political", "informational", "anecdote", "humor", "poem",
  "fiction", "opinion", "advice", "religious", "advertisement",
  "commercial", "historical", "domestic", "philosophical", "legal",
  "society", "other"
)

# Genre descriptions to help taggers
GENRE_DESCRIPTIONS <- list(
  news = "Current events, reports of incidents, dispatches",
  political = "Government actions, elections, legislation, political speeches",
  informational = "Facts, statistics, educational content, how-to",
  anecdote = "Short narrative stories, often humorous or moralistic",
  humor = "Jokes, satire, comedic pieces",
  poem = "Poetry, verse",
  fiction = "Narrative fiction, short stories, serialized novels",
  opinion = "Editorials, commentary, letters to the editor",
  advice = "Guidance, recommendations, self-help content",
  religious = "Sermons, prayers, religious commentary",
  advertisement = "Product/service advertisements, notices",
  commercial = "Business news, market reports, trade information",
  historical = "Historical accounts, retrospectives",
  domestic = "Household tips, recipes, home management",
  philosophical = "Abstract reasoning, philosophical essays",
  legal = "Laws, court proceedings, legal notices",
  society = "Social events, gatherings, community news",
  other = "Doesn't fit other categories"
)

# Simplified genre mapping for reference
SIMPLE_MAPPING <- list(
  literary = c("poem", "fiction", "anecdote", "humor", "philosophical"),
  news = c("news", "political", "society", "legal", "commercial", "opinion"),
  informational = c("informational", "historical", "domestic", "advice"),
  advertisement = c("advertisement"),
  religious = c("religious"),
  other = c("other")
)

# Grouped choices for dropdown menus (named list -> <optgroup> in selectInput)
GENRE_CHOICES <- list(
  Literary = c("Poem" = "poem", "Fiction" = "fiction", "Anecdote" = "anecdote",
               "Humor" = "humor", "Philosophical" = "philosophical"),
  News = c("News" = "news", "Political" = "political", "Opinion" = "opinion",
           "Commercial" = "commercial", "Legal" = "legal", "Society" = "society"),
  Informational = c("Informational" = "informational", "Historical" = "historical",
                     "Domestic" = "domestic", "Advice" = "advice"),
  Other = c("Advertisement" = "advertisement", "Religious" = "religious",
            "Other" = "other")
)

# ============================================================================
# LOAD DATA
# ============================================================================

load_untagged_texts <- function() {
  texts <- read_csv(file.path(DATA_DIR, "vt-clusters-untagged.csv"),
                    show_col_types = FALSE)

  # Filter to texts with actual content
  texts <- texts %>%
    filter(!is.na(text) & nchar(text) > 50) %>%
    select(cluster, text, url)

  return(texts)
}

load_existing_tags <- function() {
  tryCatch({
    df <- read_sheet(SHEET_ID, col_types = "c")
    if (nrow(df) == 0) stop("empty")
    df
  }, error = function(e) {
    tibble(cluster = character(),
           primary_genre = character(), primary_confidence = character(),
           secondary_genre = character(), secondary_confidence = character(),
           genre_suggestion = character(),
           tagger = character(), timestamp = character(),
           notes = character())
  })
}

save_tag <- function(cluster, primary_genre, primary_confidence,
                     secondary_genre, secondary_confidence,
                     genre_suggestion, tagger, notes) {
  new_row <- tibble(
    cluster = as.character(cluster),
    primary_genre = primary_genre,
    primary_confidence = primary_confidence,
    secondary_genre = secondary_genre,
    secondary_confidence = secondary_confidence,
    genre_suggestion = genre_suggestion,
    tagger = tagger,
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    notes = notes
  )

  sheet_append(SHEET_ID, new_row)
}

# ============================================================================
# UI
# ============================================================================

ui <- fluidPage(

  # Custom CSS
  tags$head(
    tags$style(HTML("
      body {
        background-color: #f5f5f5;
        font-family: 'Georgia', serif;
        font-size: 18px;
      }
      .main-container {
        max-width: 1000px;
        margin: 0 auto;
        padding: 20px;
      }
      .text-display {
        background-color: #fffef0;
        border: 1px solid #d4d4d4;
        border-radius: 5px;
        padding: 20px;
        margin: 15px 0 20px 0;
        font-size: 19px;
        line-height: 1.7;
        max-height: 400px;
        overflow-y: auto;
        box-shadow: 0 2px 5px rgba(0,0,0,0.1);
      }
      .selectize-input {
        font-size: 16px;
      }
      .selectize-dropdown {
        font-size: 16px;
      }
      .genre-description {
        font-size: 14px;
        color: #666;
        font-style: italic;
      }
      .progress-text {
        font-size: 16px;
        color: #666;
      }
      .header {
        text-align: center;
        margin-bottom: 30px;
        padding-bottom: 20px;
        border-bottom: 2px solid #333;
      }
      .cluster-id {
        font-family: monospace;
        color: #666;
        font-size: 14px;
      }
      .page-image-link {
        font-size: 14px;
        margin-top: 5px;
      }
      .btn-submit {
        font-size: 20px;
        padding: 10px 40px;
      }
      .control-label {
        font-weight: 600;
        font-size: 16px;
      }
      .radio label, .form-control {
        font-size: 16px;
      }
    "))
  ),

  div(class = "main-container",

      # Header
      div(class = "header",
          h1("19th Century Newspaper Genre Tagger"),
          p("Help build training data for genre classification"),
          textInput("tagger_name", "Your name/initials:", value = "", width = "200px")
      ),

      # Progress
      fluidRow(
        column(6,
               div(class = "progress-text",
                   textOutput("progress_text")
               )
        ),
        column(6, align = "right",
               actionButton("skip_btn", "Skip This Text", class = "btn-warning"),
               actionButton("random_btn", "Random Text", class = "btn-info")
        )
      ),

      # Text display
      div(class = "cluster-id", textOutput("cluster_id")),
      div(class = "page-image-link", uiOutput("page_image_link")),
      div(class = "text-display",
          textOutput("text_content")
      ),

      hr(),

      # Genre selection
      h4("Select Genre:"),

      fluidRow(
        column(6,
               selectInput("primary_genre", "Primary Genre:",
                           choices = c("-- Select genre --" = "", GENRE_CHOICES),
                           selected = "", width = "100%"),
               radioButtons("primary_confidence", "Confidence:",
                            choices = c("High" = "high",
                                        "Medium" = "medium",
                                        "Low/Uncertain" = "low"),
                            selected = "medium", inline = TRUE),
               div(class = "genre-description", textOutput("primary_genre_desc"))
        ),
        column(6,
               selectInput("secondary_genre", "Secondary Genre (optional):",
                           choices = c("-- Select genre --" = "", GENRE_CHOICES),
                           selected = "", width = "100%"),
               radioButtons("secondary_confidence", "Confidence:",
                            choices = c("High" = "high",
                                        "Medium" = "medium",
                                        "Low/Uncertain" = "low"),
                            selected = "medium", inline = TRUE),
               div(class = "genre-description", textOutput("secondary_genre_desc"))
        )
      ),

      # Genre suggestion
      textInput("genre_suggestion",
                "Genre suggestion:",
                placeholder = "If you would assign a genre other than those in this list, please type it here.",
                width = "100%"),

      # Notes
      textInput("notes", "Notes (optional):", width = "100%"),

      # Submit button
      div(align = "center", style = "margin-top: 20px;",
          actionButton("submit_btn", "Submit & Next",
                       class = "btn btn-success btn-submit",
                       icon = icon("check"))
      ),

      hr(),

      # Stats
      h4("Session Statistics:"),
      fluidRow(
        column(4,
               wellPanel(
                 h5("Tagged This Session"),
                 h3(textOutput("session_count"))
               )
        ),
        column(4,
               wellPanel(
                 h5("Total Tagged (All Users)"),
                 h3(textOutput("total_count"))
               )
        ),
        column(4,
               wellPanel(
                 h5("Your Remaining"),
                 h3(textOutput("remaining_count"))
               )
        )
      ),

      # Genre guide (collapsible)
      hr(),
      h4(actionLink("toggle_guide", "Genre Guide (click to expand)")),
      conditionalPanel(
        condition = "input.toggle_guide % 2 == 1",
        wellPanel(
          h5("Genre Descriptions:"),
          tableOutput("genre_guide")
        )
      )
  )
)

# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {

  # Reactive values
  rv <- reactiveValues(
    texts = NULL,
    current_index = 1,
    session_count = 0,
    all_tags = tibble(cluster = character(), tagger = character())
  )

  # Initialize
  observe({
    rv$texts <- load_untagged_texts()
    existing <- load_existing_tags()
    rv$all_tags <- existing %>% select(cluster, tagger)

    # Start at a random text
    rv$current_index <- sample(nrow(rv$texts), 1)
  })

  # Clusters tagged by the current tagger
  my_tagged_clusters <- reactive({
    req(input$tagger_name != "")
    rv$all_tags %>%
      filter(tagger == input$tagger_name) %>%
      pull(cluster)
  })

  # Current text
  current_text <- reactive({
    req(rv$texts)
    rv$texts[rv$current_index, ]
  })

  # Display outputs
  output$cluster_id <- renderText({
    req(current_text())
    paste("Cluster ID:", current_text()$cluster)
  })

  output$page_image_link <- renderUI({
    req(current_text())
    url <- current_text()$url
    if (!is.na(url) && nchar(url) > 0) {
      tags$a(href = url, target = "_blank",
             "See the page image that includes this text")
    }
  })

  output$text_content <- renderText({
    req(current_text())
    current_text()$text
  })

  output$progress_text <- renderText({
    req(rv$texts)
    total <- nrow(rv$texts)
    my_tagged <- length(my_tagged_clusters())
    sprintf("Your progress: %d / %d texts tagged (%.1f%%)", my_tagged, total, 100 * my_tagged / total)
  })

  output$primary_genre_desc <- renderText({
    req(input$primary_genre != "")
    GENRE_DESCRIPTIONS[[input$primary_genre]]
  })

  output$secondary_genre_desc <- renderText({
    req(input$secondary_genre != "")
    GENRE_DESCRIPTIONS[[input$secondary_genre]]
  })

  output$session_count <- renderText({
    as.character(rv$session_count)
  })

  output$total_count <- renderText({
    as.character(nrow(rv$all_tags))
  })

  output$remaining_count <- renderText({
    req(rv$texts)
    as.character(nrow(rv$texts) - length(my_tagged_clusters()))
  })

  output$genre_guide <- renderTable({
    tibble(
      Genre = names(GENRE_DESCRIPTIONS),
      Description = unlist(GENRE_DESCRIPTIONS)
    )
  })

  # Move to next untagged text (for this tagger)
  next_text <- function() {
    untagged_indices <- which(!(rv$texts$cluster %in% my_tagged_clusters()))
    if (length(untagged_indices) > 0) {
      rv$current_index <- sample(untagged_indices, 1)
    } else {
      showModal(modalDialog(
        title = "All Done!",
        "All texts have been tagged. Thank you!",
        easyClose = TRUE
      ))
    }
    updateSelectInput(session, "primary_genre", selected = "")
    updateSelectInput(session, "secondary_genre", selected = "")
    updateRadioButtons(session, "primary_confidence", selected = "medium")
    updateRadioButtons(session, "secondary_confidence", selected = "medium")
    updateTextInput(session, "genre_suggestion", value = "")
    updateTextInput(session, "notes", value = "")
  }

  # Skip button
  observeEvent(input$skip_btn, {
    next_text()
  })

  # Random button
  observeEvent(input$random_btn, {
    rv$current_index <- sample(nrow(rv$texts), 1)
    updateSelectInput(session, "primary_genre", selected = "")
    updateSelectInput(session, "secondary_genre", selected = "")
    updateRadioButtons(session, "primary_confidence", selected = "medium")
    updateRadioButtons(session, "secondary_confidence", selected = "medium")
    updateTextInput(session, "genre_suggestion", value = "")
    updateTextInput(session, "notes", value = "")
  })

  # Submit button
  observeEvent(input$submit_btn, {
    # Validation
    if (is.null(input$primary_genre) || input$primary_genre == "") {
      showNotification("Please select a primary genre!", type = "error")
      return()
    }

    if (input$tagger_name == "") {
      showNotification("Please enter your name/initials!", type = "error")
      return()
    }

    # Save the tag
    cluster <- current_text()$cluster
    sec_genre <- if (input$secondary_genre == "") NA_character_ else input$secondary_genre
    sec_conf <- if (input$secondary_genre == "") NA_character_ else input$secondary_confidence
    suggestion <- if (input$genre_suggestion == "") NA_character_ else input$genre_suggestion

    total <- save_tag(
      cluster = cluster,
      primary_genre = input$primary_genre,
      primary_confidence = input$primary_confidence,
      secondary_genre = sec_genre,
      secondary_confidence = sec_conf,
      genre_suggestion = suggestion,
      tagger = input$tagger_name,
      notes = input$notes
    )

    # Update state
    rv$all_tags <- bind_rows(rv$all_tags,
                             tibble(cluster = as.character(cluster),
                                    tagger = input$tagger_name))
    rv$session_count <- rv$session_count + 1

    msg <- sprintf("Saved! Primary: '%s'", input$primary_genre)
    if (!is.na(sec_genre)) msg <- sprintf("%s, Secondary: '%s'", msg, sec_genre)

    showNotification(msg, type = "message", duration = 2)

    # Move to next
    next_text()
  })
}

# ============================================================================
# RUN APP
# ============================================================================

shinyApp(ui = ui, server = server)

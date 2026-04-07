library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(purrr)
library(stringr)
library(jsonlite)
library(mongolite)
library(lubridate)
library(ggplot2)
library(scales)

options(shiny.maxRequestSize = 30 * 1024^2)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x

mongo_url <- Sys.getenv("MONGO_URL", unset = "mongodb://localhost")
mongo_db  <- Sys.getenv("MONGO_DB", unset = "genomic_provenance")
mongo_col <- Sys.getenv("MONGO_COLLECTION", unset = "activity_logs")

con <- mongo(collection = mongo_col, db = mongo_db, url = mongo_url)

safe_find <- function() {
  tryCatch(con$find('{}'), error = function(e) data.frame())
}

extract_agent_value <- function(agents, label, field = "version") {
  if (is.null(agents) || length(agents) == 0) return(NA_character_)
  hit <- keep(agents, ~ identical(.x$label %||% "", label))
  if (length(hit) == 0) return(NA_character_)
  hit[[1]][[field]] %||% NA_character_
}

extract_person_label <- function(agents) {
  if (is.null(agents) || length(agents) == 0) return(NA_character_)
  hit <- keep(agents, ~ identical(.x$`@type` %||% "", "Person"))
  if (length(hit) == 0) return(NA_character_)
  hit[[1]]$label %||% NA_character_
}

extract_generated_value <- function(generated, label, field = "value") {
  if (is.null(generated) || length(generated) == 0) return(NA)
  hit <- keep(generated, ~ identical(.x$label %||% "", label))
  if (length(hit) == 0) return(NA)
  hit[[1]][[field]] %||% NA
}

parse_docs <- function(docs_df) {
  if (nrow(docs_df) == 0) return(tibble())
  map_dfr(seq_len(nrow(docs_df)), function(i) {
    raw_doc <- docs_df$json[i]
    doc <- tryCatch(fromJSON(raw_doc, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(doc)) return(NULL)

    start <- ymd_hms(doc$startTime, quiet = TRUE)
    end   <- ymd_hms(doc$endTime, quiet = TRUE)
    size_bytes <- suppressWarnings(as.numeric(extract_generated_value(doc$generated, "FASTQ Files", "totalSizeBytes")))
    file_count <- suppressWarnings(as.numeric(extract_generated_value(doc$generated, "FASTQ Files", "fileCount")))
    sha_val <- extract_generated_value(doc$generated, "Verificació SHA256", "value")
    seq_val <- extract_generated_value(doc$generated, "Verificació Seqfu", "value")

    tibble(
      doc_id = i,
      prov_id = doc$`@id` %||% NA_character_,
      label = doc$label %||% NA_character_,
      startTime = start,
      endTime = end,
      duration_sec = as.numeric(difftime(end, start, units = "secs")),
      executionNode = doc$executionNode %||% "unknown",
      sourceDirectory = doc$sourceDirectory %||% NA_character_,
      destinationDirectory = doc$destinationDirectory %||% NA_character_,
      executor = extract_person_label(doc$wasAssociatedWith),
      seqfu_version = extract_agent_value(doc$wasAssociatedWith, "seqfu", "version"),
      sha256_version = extract_agent_value(doc$wasAssociatedWith, "sha256sum", "version"),
      pipeline_revision = extract_agent_value(doc$wasAssociatedWith, "Pipeline Nextflow fastq_prov", "revision"),
      sha256_status = ifelse(str_detect(str_to_upper(sha_val %||% ""), "OK|COINCIDE"), "PASS", "FAIL"),
      seqfu_status = ifelse(str_detect(str_to_upper(seq_val %||% ""), "^OK"), "PASS", "FAIL"),
      totalSizeBytes = size_bytes,
      totalSizeGB = size_bytes / 1024^3,
      fileCount = file_count,
      category = extract_generated_value(doc$generated, "FASTQ Files", "category"),
      raw_json = prettify(raw_doc)
    )
  })
}

ui <- dashboardPage(
  dashboardHeader(title = "Genomic Provenance Monitor"),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("gauge-high")),
      menuItem("Details", tabName = "details", icon = icon("table"))
    ),
    hr(),
    selectInput("node_filter", "Execution node", choices = NULL, multiple = TRUE),
    selectInput("user_filter", "Executor", choices = NULL, multiple = TRUE),
    dateRangeInput("date_filter", "Date range", start = Sys.Date() - 7, end = Sys.Date()),
    sliderInput("duration_filter", "Duration (seconds)", min = 0, max = 2000, value = c(0, 2000)),
    checkboxGroupInput("status_filter", "Integrity status",
      choices = c("SHA256 PASS", "SHA256 FAIL", "Seqfu PASS", "Seqfu FAIL"),
      selected = c("SHA256 PASS", "SHA256 FAIL", "Seqfu PASS", "Seqfu FAIL")
    ),
    actionButton("refresh", "Refresh data", icon = icon("rotate"))
  ),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "overview",
        fluidRow(
          valueBoxOutput("vb_total", width = 3),
          valueBoxOutput("vb_failed", width = 3),
          valueBoxOutput("vb_gb", width = 3),
          valueBoxOutput("vb_avgdur", width = 3)
        ),
        fluidRow(
          box(title = "Slowest execution nodes", width = 6, solidHeader = TRUE, status = "warning",
              plotOutput("node_plot", height = 320)),
          box(title = "Throughput to long-term storage", width = 6, solidHeader = TRUE, status = "primary",
              plotOutput("throughput_plot", height = 320))
        ),
        fluidRow(
          box(title = "Integrity checks summary", width = 6, solidHeader = TRUE, status = "danger",
              plotOutput("integrity_plot", height = 300)),
          box(title = "Software versions in use", width = 6, solidHeader = TRUE, status = "success",
              tableOutput("software_tbl"))
        )
      ),
      tabItem(
        tabName = "details",
        fluidRow(
          box(title = "Processed activities", width = 7, solidHeader = TRUE, status = "primary",
              DTOutput("activity_table")),
          box(title = "Full PROV-O / JSON-LD schema", width = 5, solidHeader = TRUE, status = "info",
              tags$pre(style = "max-height:650px; overflow-y:auto; white-space:pre-wrap;", textOutput("json_view")))
        )
      )
    )
  )
)

server <- function(input, output, session) {

  docs_data <- reactiveVal(data.frame())

  load_docs <- function() {
    docs_data(safe_find())
  }

  observeEvent(TRUE, { load_docs() }, once = TRUE)
  observeEvent(input$refresh, { load_docs() })

  parsed_data <- reactive({
    raw <- docs_data()
    if (nrow(raw) == 0) return(tibble())
    parse_docs(raw)
  })

  observe({
    df <- parsed_data()
    updateSelectInput(session, "node_filter",
      choices = sort(unique(df$executionNode)),
      selected = isolate(input$node_filter)
    )
    updateSelectInput(session, "user_filter",
      choices = sort(unique(df$executor)),
      selected = isolate(input$user_filter)
    )
    if (nrow(df) > 0) {
      updateSliderInput(session, "duration_filter",
        min = floor(min(df$duration_sec, na.rm = TRUE)),
        max = ceiling(max(df$duration_sec, na.rm = TRUE)),
        value = c(floor(min(df$duration_sec, na.rm = TRUE)), ceiling(max(df$duration_sec, na.rm = TRUE)))
      )
      updateDateRangeInput(session, "date_filter",
        start = as.Date(min(df$startTime, na.rm = TRUE)),
        end = as.Date(max(df$startTime, na.rm = TRUE))
      )
    }
  })

  filtered <- reactive({
    df <- parsed_data()
    if (nrow(df) == 0) return(df)

    if (length(input$node_filter) > 0) {
      df <- df %>% filter(executionNode %in% input$node_filter)
    }
    if (length(input$user_filter) > 0) {
      df <- df %>% filter(executor %in% input$user_filter)
    }
    if (!is.null(input$date_filter)) {
      df <- df %>% filter(as.Date(startTime) >= input$date_filter[1],
                          as.Date(startTime) <= input$date_filter[2])
    }
    if (!is.null(input$duration_filter)) {
      df <- df %>% filter(duration_sec >= input$duration_filter[1],
                          duration_sec <= input$duration_filter[2])
    }

    allowed_sha <- c()
    allowed_seq <- c()
    if ("SHA256 PASS" %in% input$status_filter) allowed_sha <- c(allowed_sha, "PASS")
    if ("SHA256 FAIL" %in% input$status_filter) allowed_sha <- c(allowed_sha, "FAIL")
    if ("Seqfu PASS" %in% input$status_filter) allowed_seq <- c(allowed_seq, "PASS")
    if ("Seqfu FAIL" %in% input$status_filter) allowed_seq <- c(allowed_seq, "FAIL")

    df %>%
      filter(sha256_status %in% allowed_sha, seqfu_status %in% allowed_seq)
  })

  output$vb_total <- renderValueBox({
    valueBox(format(nrow(filtered()), big.mark = ","), "Activities monitored", icon = icon("dna"), color = "aqua")
  })

  output$vb_failed <- renderValueBox({
    df <- filtered()
    failed <- sum(df$sha256_status == "FAIL" | df$seqfu_status == "FAIL", na.rm = TRUE)
    valueBox(failed, "Activities with failed checks", icon = icon("triangle-exclamation"),
             color = ifelse(failed > 0, "red", "green"))
  })

  output$vb_gb <- renderValueBox({
    gb <- sum(filtered()$totalSizeGB, na.rm = TRUE)
    valueBox(comma(round(gb, 2)), "GB moved to storage", icon = icon("hard-drive"), color = "purple")
  })

  output$vb_avgdur <- renderValueBox({
    avg_dur <- mean(filtered()$duration_sec, na.rm = TRUE)
    valueBox(round(avg_dur, 1), "Average duration (s)", icon = icon("clock"), color = "yellow")
  })

  output$node_plot <- renderPlot({
    df <- filtered() %>%
      group_by(executionNode) %>%
      summarise(avg_duration = mean(duration_sec, na.rm = TRUE), runs = n(), .groups = "drop") %>%
      arrange(desc(avg_duration))
    if (nrow(df) == 0) return(NULL)
    ggplot(df, aes(x = reorder(executionNode, avg_duration), y = avg_duration)) +
      geom_col() +
      coord_flip() +
      labs(x = NULL, y = "Average duration (seconds)") +
      theme_minimal(base_size = 13)
  })

  output$throughput_plot <- renderPlot({
    df <- filtered() %>%
      mutate(day = as.Date(startTime)) %>%
      group_by(day) %>%
      summarise(total_gb = sum(totalSizeGB, na.rm = TRUE), .groups = "drop")
    if (nrow(df) == 0) return(NULL)
    ggplot(df, aes(x = day, y = total_gb)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      labs(x = NULL, y = "GB/day") +
      theme_minimal(base_size = 13)
  })

  output$integrity_plot <- renderPlot({
    df <- filtered()
    summary_df <- tibble(
      check = c("SHA256 PASS", "SHA256 FAIL", "Seqfu PASS", "Seqfu FAIL"),
      n = c(sum(df$sha256_status == "PASS", na.rm = TRUE),
            sum(df$sha256_status == "FAIL", na.rm = TRUE),
            sum(df$seqfu_status == "PASS", na.rm = TRUE),
            sum(df$seqfu_status == "FAIL", na.rm = TRUE))
    )
    ggplot(summary_df, aes(x = check, y = n)) +
      geom_col() +
      labs(x = NULL, y = "Count") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 15, hjust = 1))
  })

  output$software_tbl <- renderTable({
    df <- filtered()
    tibble(
      Metric = c("Seqfu versions", "SHA256 versions", "Pipeline revisions"),
      Value = c(
        paste(sort(unique(na.omit(df$seqfu_version))), collapse = ", "),
        paste(sort(unique(na.omit(df$sha256_version))), collapse = ", "),
        paste(sort(unique(na.omit(df$pipeline_revision))), collapse = ", ")
      )
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  output$activity_table <- renderDT({
    df <- filtered() %>%
      mutate(
        startTime = format(startTime, "%Y-%m-%d %H:%M:%S"),
        endTime = format(endTime, "%Y-%m-%d %H:%M:%S"),
        totalSizeGB = round(totalSizeGB, 3)
      ) %>%
      select(label, executionNode, executor, startTime, duration_sec, totalSizeGB, sha256_status, seqfu_status)

    datatable(
      df,
      selection = "single",
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })

  output$json_view <- renderText({
    idx <- input$activity_table_rows_selected
    df <- filtered()
    if (length(idx) == 0 || nrow(df) == 0) return("Click a row in the table to display the full JSON-LD provenance schema.")
    df$raw_json[idx]
  })
}

shinyApp(ui, server)
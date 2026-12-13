library(shiny)
library(ggplot2)
library(shinycssloaders)
source("functions.R", local = TRUE)
source("analysis.R", local = TRUE)
source("plots.R", local = TRUE)

chart <- function(id, click = NULL) {
  withSpinner(plotOutput(id, click = click, height = "355px"),
              color = ink, type = 6, caption = "Preparing chart...")
}

ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders", lang = "en-GB",
  includeCSS("www/styles.css"),
  tags$a(class = "skip", href = "#report", "Skip to report"),
  tags$header(div(class = "bar",
    span(class = "brand", icon("cubes"), "ThinTin Toy Traders"),
    span(class = "lab", "Quality control"))),
  tags$main(
    div(class = "heading", h1("Residue Explorer"),
        div(class = "source", role = "status", textOutput("source"))),
    div(class = "workspace",
      tags$aside(
        h2("Report filters"),
        fileInput("upload", "Equipment CSV", accept = ".csv",
                  buttonLabel = "Upload CSV", placeholder = "Example data"),
        uiOutput("filters"),
        hr(), h2("Investigation rules"),
        numericInput("single", "Single result above (µg/part)", 140, min = 0, step = "any"),
        numericInput("limit", "Run above (µg/part)", 70, min = 0, step = "any"),
        numericInput("size", "Consecutive results", 3, min = 1, step = 1),
        checkboxInput("across", "Include runs crossing the date range", FALSE),
        actionButton("defaults", "Reset rules", icon = icon("rotate-left")),
        tags$details(tags$summary("File format"),
          p("First column: YYYY-MM-DD. Then one column per product. Use whole numbers from 0 upwards. Leave non-production days blank."))),
      tags$section(id = "report", tabindex = "-1",
        div(role = "alert", textOutput("problem")),
        conditionalPanel("output.ready === true",
          div(class = "metrics", role = "status", uiOutput("metrics")),
          div(class = "card",
            div(class = "cardhead", h2("Residue over time"),
                downloadButton("trend_png", "Trend PNG")),
            chart("trend", "point"),
            p("Select a point or choose a CSV row below. A cross marks an excluded result."),
            div(class = "review",
              selectInput("pick", "Inspect a result", NULL, selectize = FALSE),
              actionButton("toggle", "Review result")),
            div(class = "scroll", tabindex = "0", role = "status", tableOutput("chosen")),
            p(class = "hint", "Row 1 is the header. Changing the file, product, dates or rules clears exclusions."),
            tags$details(tags$summary("Review results as a table"),
              checkboxInput("only", "Investigate only", TRUE),
              div(class = "scroll ledger", tabindex = "0", tableOutput("ledger")))),
          div(class = "card",
            div(class = "cardhead", h2("Positive residue density"),
                uiOutput("density_link")),
            div(role = "status", textOutput("ad")),
            uiOutput("distribution"),
            p("Ticks show retained positive readings. Zeros and excluded results are left out."))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  lab <- reactive({
    if (is.null(input$upload)) return(example_lab())
    tryCatch(read_lab(input$upload$datapath), error = function(e) {
      list(error = if (is.null(conditionCall(e))) conditionMessage(e) else
        "Could not read this CSV. Check headings, dates and cell counts.")
    })
  })

  output$filters <- renderUI({
    f <- lab()
    req(is.null(f$error))
    tagList(selectInput("product", "Product", names(f$products), selectize = FALSE),
            div(class = "dates",
                dateInput("start", "From", min(f$date), weekstart = 1),
                dateInput("end", "To", max(f$date), weekstart = 1)))
  })

  observeEvent(input$defaults, {
    updateNumericInput(session, "single", value = 140)
    updateNumericInput(session, "limit", value = 70)
    updateNumericInput(session, "size", value = 3)
    updateCheckboxInput(session, "across", value = FALSE)
  })

  period <- reactive({
    req(input$start, input$end)
    paste(format(input$start, "%d %b %Y"), "to", format(input$end, "%d %b %Y"))
  })
  source_name <- reactive(if (is.null(input$upload)) "Example data" else input$upload$name)
  output$source <- renderText({
    if (!is.null(lab()$error)) return("Check upload")
    paste(source_name(), input$product, period(), sep = "  /  ")
  })

  report <- reactive({
    f <- lab()
    if (!is.null(f$error)) return(f)
    if (!isTRUE(input$product %in% names(f$products))) return(list(error = "Choose a product."))
    dates <- c(input$start, input$end)
    if (length(dates) != 2L || anyNA(dates) || dates[1] > dates[2])
      return(list(error = "Enter both dates as YYYY-MM-DD, with From no later than To."))
    rules <- c(input$limit, input$size, input$single)
    if (length(rules) != 3L || any(!is.finite(rules)) || any(rules < 0))
      return(list(error = "Enter all three rules using numbers of 0 or more."))
    if (input$size < 1 || input$size != floor(input$size))
      return(list(error = "Consecutive results must be a whole number of at least 1."))
    d <- screen_lab(f, input$product, dates, input$limit, input$size, input$single, input$across)
    if (!nrow(d)) return(list(error = "No production results. Choose another product or date range."))
    list(data = d)
  })
  output$problem <- renderText(report()$error)
  output$ready <- reactive(is.null(report()$error))
  outputOptions(output, "ready", suspendWhenHidden = FALSE)
  rows <- reactive(req(report()$data))

  excluded <- reactiveVal(integer())
  observeEvent(report(), {
    excluded(integer())
    d <- rows()
    d <- d[order(!d$flag, d$date, d$row), , drop = FALSE]
    label <- paste("Row", d$row, "|", d$date, "|", d$value, ifelse(d$flag, "- Investigate", ""))
    updateSelectInput(session, "pick", choices = setNames(as.character(d$row), label),
                      selected = as.character(d$row[1]))
  }, priority = 10)

  observeEvent(input$point, {
    hit <- nearPoints(rows(), input$point, xvar = "date", yvar = "value",
                      threshold = 12, maxpoints = 1)
    if (nrow(hit)) updateSelectInput(session, "pick", selected = as.character(hit$row))
  })
  reviewed <- reactive({
    d <- rows()
    d$excluded <- d$row %in% excluded()
    d
  })
  chosen <- reactive({
    d <- reviewed()
    one <- d[d$row == as.integer(req(input$pick)), , drop = FALSE]
    req(nrow(one) == 1L)
    one
  })
  output$chosen <- renderTable(row_table(chosen()), digits = 0)
  observeEvent(chosen(), {
    one <- chosen()
    label <- if (!one$flag) "Within rules - kept" else if (one$excluded) "Restore result" else "Exclude result"
    updateActionButton(session, "toggle", label = label, disabled = !one$flag)
  })
  observeEvent(input$toggle, {
    one <- chosen()
    req(one$flag)
    if (one$excluded) excluded(setdiff(excluded(), one$row))
    else excluded(union(excluded(), one$row))
  })
  output$ledger <- renderTable({
    d <- reviewed()
    if (input$only) d <- d[d$flag, , drop = FALSE]
    validate(need(nrow(d) > 0, "Nothing flagged. Clear Investigate only to view all results."))
    row_table(d)
  }, digits = 0)

  kept <- reactive(subset(reviewed(), !excluded))
  positive <- reactive(kept()$value[kept()$value > 0])
  output$metrics <- renderUI({
    d <- reviewed()
    tile <- function(label, n) div(class = "tile", span(label), strong(n))
    tagList(tile("Investigate", sum(d$flag)), tile("Excluded", sum(d$excluded)),
            tile("Zero residue", sum(kept()$value == 0)), tile("Kept positive", length(positive())))
  })
  output$ad <- renderText({
    paste("Anderson-Darling p-value:", ad_result(positive()))
  })

  trend <- function(compact = FALSE) {
    trend_plot(reviewed(), input$limit, input$size, input$single, compact)
  }
  output$trend <- renderPlot({
    trend(isTRUE(session$clientData$output_trend_width < 530))
  }, res = 90, alt = reactive({
    d <- reviewed()
    sprintf("%s time plot. %d readings, %d flagged, %d excluded. Peak %s micrograms per part on %s. See the results table.",
            input$product, nrow(d), sum(d$flag), sum(d$excluded), max(d$value), d$date[which.max(d$value)])
  }))
  output$density <- renderPlot({
    x <- positive()
    validate(density_issue(x))
    density_plot(x)
  }, res = 90, alt = reactive({
    x <- positive()
    req(is.null(density_issue(x)))
    sprintf("Density of %d retained positive readings from %s to %s micrograms per part. Median %s.",
            length(x), min(x), max(x), median(x))
  }))
  output$distribution <- renderUI({
    issue <- density_issue(positive())
    if (is.null(issue)) chart("density") else p(role = "status", issue)
  })
  output$density_link <- renderUI({
    if (is.null(density_issue(positive()))) downloadButton("density_png", "Density PNG")
  })

  save_chart <- function(kind) {
    downloadHandler(
      filename = function() {
        id <- gsub("[^A-Za-z0-9_-]", "_", input$product)
        paste0(kind, "_", substr(id, 1, 50), "_", input$start, "_", input$end, ".png")
      },
      content = function(file) {
        if (kind == "trend") {
          p <- trend()
          note <- sprintf("%d flagged, %d excluded (crosses). Runs checked %s.",
                          sum(rows()$flag), length(excluded()),
                          if (input$across) "across the file" else "within dates")
        } else {
          req(is.null(density_issue(positive())))
          p <- density_plot(positive())
          note <- sprintf("%d retained positive results. Ticks show observations.", length(positive()))
        }
        title <- paste(strwrap(input$product, width = 60), collapse = "\n")
        p <- p + labs(title = title, subtitle = paste(period(), note, sep = "\n"))
        ggsave(file, p, device = "png", width = 10, height = 6, dpi = 240, bg = "white")
      }, contentType = "image/png")
  }
  output$trend_png <- save_chart("trend")
  output$density_png <- save_chart("density")
}

shinyApp(ui, server)


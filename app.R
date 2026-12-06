library(shiny)
library(ggplot2)
library(plotly)
library(DT)
library(nortest)

# ThinTin Toy Traders supplied functions — unchanged.
flag_points <- function(values, run_threshold = 70, run_length = 3, single_threshold = 140) {
  if (!is.numeric(values)) stop("`values` must be a numeric vector.")
  if (anyNA(values)) stop("`values` contains missing values")
  above <- values > run_threshold
  runs <- rle(above)
  in_long_run <- rep(runs$values & runs$lengths >= run_length, runs$lengths)
  in_long_run | values > single_threshold
}

ad_pvalue <- function(values) nortest::ad.test(values)$p.value

flag_reasons <- function(values, run_threshold = 70, run_length = 3, single_threshold = 140) {
  reasons <- rep("", length(values))
  runs <- rle(values > run_threshold)
  run_end <- cumsum(runs$lengths)
  run_start <- run_end - runs$lengths + 1L
  for (i in seq_along(runs$values)) {
    if (isTRUE(runs$values[i]) && runs$lengths[i] >= run_length) {
      idx <- seq.int(run_start[i], run_end[i])
      msg <- paste0("Part of a run of ", runs$lengths[i],
                    " consecutive recorded results above ", run_threshold, " µg per part")
      reasons[idx] <- ifelse(nzchar(reasons[idx]), paste(reasons[idx], msg, sep = "; "), msg)
    }
  }
  above_single <- values > single_threshold
  msg <- paste0("Exceeds single-result threshold of ", single_threshold, " µg per part")
  reasons[above_single] <- ifelse(nzchar(reasons[above_single]),
                                  paste(reasons[above_single], msg, sep = "; "), msg)
  reasons
}

parse_dates <- function(x) {
  x <- trimws(as.character(x))
  formats <- c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%m-%d-%Y", "%d-%m-%Y", "%Y/%m/%d")
  parsed <- rep(as.Date(NA), length(x))
  for (fmt in formats) {
    missing <- is.na(parsed) & !is.na(x) & nzchar(x)
    if (!any(missing)) break
    parsed[missing] <- as.Date(x[missing], format = fmt)
  }
  parsed
}

read_residue_file <- function(path) {
  raw <- read.csv(path, check.names = FALSE, colClasses = "character",
                  na.strings = c("", "NA"), strip.white = TRUE)
  if (ncol(raw) < 2) stop("The file must contain a date column and at least one product column.")
  date_col <- which(tolower(trimws(names(raw))) == "date")
  if (length(date_col) != 1) stop("The file must contain exactly one column named 'date'.")
  names(raw)[date_col] <- "date"
  dates <- parse_dates(raw$date)
  if (anyNA(dates)) {
    stop(paste0("Some dates could not be read. Check the date values in data row(s): ",
                paste(which(is.na(dates)), collapse = ", "), "."))
  }
  product_cols <- setdiff(names(raw), "date")
  if (!length(product_cols)) stop("No product columns were found.")
  out <- data.frame(date = dates, original_row = seq_len(nrow(raw)) + 1L)
  for (nm in product_cols) {
    vals <- trimws(raw[[nm]])
    vals[vals == ""] <- NA_character_
    numeric_vals <- suppressWarnings(as.numeric(vals))
    invalid <- !is.na(vals) & is.na(numeric_vals)
    if (any(invalid)) {
      stop(paste0("Product column '", nm,
                  "' contains non-numeric result(s) in data row(s): ",
                  paste(which(invalid), collapse = ", "), "."))
    }
    if (any(!is.na(numeric_vals) & numeric_vals %% 1 != 0))
      stop(paste0("Product column '", nm, "' contains a result that is not a whole number."))
    out[[nm]] <- numeric_vals
  }
  attr(out, "products") <- product_cols
  out
}

ui <- fluidPage(
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(href = "https://fonts.googleapis.com/css2?family=Nunito:wght@400;600;700;800&display=swap",
              rel = "stylesheet"),
    tags$style(HTML("
      :root { --teal:#2F7F7B; --teal-dark:#205F5C; --blush:#F4D5DE; --cream:#FFF8EE; --sunshine:#F2B705; }
      body { background:var(--cream); color:var(--teal); font-family:'Nunito',sans-serif; }
      h1,h2,h3,h4,.control-label { color:var(--teal); font-weight:800; }
      .top-banner { background:var(--teal); color:#FFF; padding:18px 24px; margin:-15px -15px 20px; }
      .top-banner h1 { color:#FFF; margin:0; font-size:30px; }
      .top-banner p { color:#FFF; margin:4px 0 0; }
      .panel,.well { background:var(--blush); border:1px solid #D99BAD; border-radius:8px; box-shadow:none; }
      .panel-heading { background:var(--teal)!important; color:#FFF!important; }
      .btn,.btn-default,.btn-primary { background:var(--sunshine); color:var(--teal-dark); border:2px solid var(--teal-dark); font-weight:800; }
      .btn:hover,.btn:focus,.btn:active { background:#D9A400!important; color:#173F3D!important; border-color:#173F3D!important; }
      .form-control { color:var(--teal-dark); border:1px solid var(--teal-dark); }
      .metric-card { background:#FFF; border:2px solid var(--teal); border-radius:8px; padding:12px; margin-bottom:12px; min-height:86px; }
      .metric-label { font-size:14px; font-weight:700; }
      .metric-value { font-size:25px; font-weight:800; }
      .help-text { color:var(--teal-dark); }
      a { color:var(--teal-dark); text-decoration:underline; }
      a:focus,button:focus,input:focus,select:focus { outline:3px solid #173F3D!important; outline-offset:2px!important; }
      table.dataTable { color:var(--teal-dark)!important; }
      .dataTables_wrapper .dataTables_paginate .paginate_button.current { background:var(--sunshine)!important; color:var(--teal-dark)!important; }
      .status-note { padding:10px; border-left:5px solid var(--teal); background:#FFF; margin:8px 0; }
    ")),
    tags$script(HTML("
      (function() {
        var lastDimensions = {}, resizeObserver = null;
        function sendDimension(name, value) {
          if (!value || value <= 0 || lastDimensions[name] === value) return;
          lastDimensions[name] = value;
          Shiny.setInputValue(name, value, {priority:'event'});
        }
        function updatePlotDimensions() {
          var t = document.getElementById('time_plot');
          var d = document.getElementById('density_plot');
          if (t) { sendDimension('time_plot_width', t.clientWidth); sendDimension('time_plot_height', t.clientHeight); }
          if (d) { sendDimension('density_plot_width', d.clientWidth); sendDimension('density_plot_height', d.clientHeight); }
        }
        function observePlots() {
          var t = document.getElementById('time_plot'), d = document.getElementById('density_plot');
          if (typeof ResizeObserver !== 'undefined') {
            if (!resizeObserver) resizeObserver = new ResizeObserver(updatePlotDimensions);
            if (t && !t.dataset.resizeObserved) { resizeObserver.observe(t); t.dataset.resizeObserved = 'true'; }
            if (d && !d.dataset.resizeObserved) { resizeObserver.observe(d); d.dataset.resizeObserved = 'true'; }
          }
          updatePlotDimensions();
        }
        document.addEventListener('DOMContentLoaded', function() {
          observePlots(); setTimeout(observePlots, 500); setTimeout(observePlots, 1500);
          var mo = new MutationObserver(observePlots);
          mo.observe(document.body, {childList:true, subtree:true});
        });
        window.addEventListener('resize', observePlots);
        $(document).on('shiny:connected', observePlots);
        $(document).on('shiny:value', function(e) {
          if (e.name === 'time_plot' || e.name === 'density_plot') setTimeout(observePlots, 100);
        });
      })();
    "))
  ),
  div(class = "top-banner", h1("Residue Explorer"),
      p("ThinTin Toy Traders | Product residue analysis")),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h3("Data and settings"),
      fileInput("file", "Upload testing CSV", accept = c(".csv", "text/csv")),
      helpText("Expected format: one date column followed by one numeric column per product. Blank cells are treated as missing results; zero is a valid result."),
      uiOutput("product_ui"),
      tags$hr(),
      numericInput("run_threshold", "Run threshold (µg per part)", value = 70, min = 0, step = 1),
      numericInput("single_threshold", "Single-result threshold (µg per part)", value = 140, min = 0, step = 1),
      numericInput("run_length", "Consecutive results in a run", value = 3, min = 1, step = 1),
      actionButton("apply_thresholds", "Change"),
      tags$hr(),
      downloadButton("download_time", "Download time plot"),
      br(), br(),
      downloadButton("download_density", "Download density plot")
    ),
    mainPanel(
      width = 9,
      uiOutput("upload_status"),
      h2("Results over time"),
      p(class = "help-text", "Select a point to see its date and original CSV row. Flagged points use a triangle; unflagged points use a circle. Removed results remain visible as grey crosses. Hover over a point to highlight it."),
      plotlyOutput("time_plot", height = "420px"),
      h3("Selected observation"),
      DTOutput("selected_observation"),
      tags$hr(),
      h2("Investigation decisions"),
      p(class = "help-text", "The table lists observations currently flagged by the statistician's function. Choose a flagged observation and mark it retained or removed. Decisions are kept for this Shiny session."),
      uiOutput("decision_ui"),
      fluidRow(column(6, actionButton("mark_retain", "Mark as retained")),
               column(6, actionButton("mark_remove", "Mark as removed"))),
      br(),
      DTOutput("flag_table"),
      tags$hr(),
      h2("Summary statistics"),
      fluidRow(column(4, uiOutput("zero_metric")),
               column(4, uiOutput("positive_metric")),
               column(4, uiOutput("ad_metric"))),
      h3("Positive-residue density"),
      p(class = "help-text", "The density plot uses positive results that have not been marked for removal."),
      plotOutput("density_plot", height = "350px")
    )
  )
)

server <- function(input, output, session) {
  uploaded <- reactiveVal(NULL)
  decisions <- reactiveVal(list())
  selected_key <- reactiveVal(NULL)
  selected_row <- reactiveVal(NULL)
  
  # Settings used by the analysis are only updated when the user clicks Change.
  applied_settings <- reactiveVal(list(
    run_threshold = 70,
    single_threshold = 140,
    run_length = 3
  ))
  
  observeEvent(input$apply_thresholds, {
    rt <- input$run_threshold
    st <- input$single_threshold
    rl <- input$run_length
    
    if (is.null(rt) || !is.finite(rt) || rt < 0 ||
        is.null(st) || !is.finite(st) || st < 0 ||
        is.null(rl) || !is.finite(rl) || rl < 1 || rl != floor(rl)) {
      showNotification(
        "Enter non-negative thresholds and a positive whole number for consecutive results.",
        type = "error", duration = NULL
      )
      return()
    }
    
    applied_settings(list(
      run_threshold = rt,
      single_threshold = st,
      run_length = as.integer(rl)
    ))
    showNotification("Threshold settings updated.", type = "message")
  })
  
  observeEvent(input$file, {
    req(input$file)
    tryCatch({
      dat <- read_residue_file(input$file$datapath)
      uploaded(dat); decisions(list()); selected_key(NULL); selected_row(NULL)
      showNotification("File loaded successfully.", type = "message")
    }, error = function(e) {
      uploaded(NULL); decisions(list()); selected_key(NULL); selected_row(NULL)
      showNotification(conditionMessage(e), type = "error", duration = NULL)
    })
  })
  
  output$upload_status <- renderUI({
    dat <- uploaded()
    if (is.null(dat)) return(div(class = "status-note",
                                 strong("Upload a CSV file to begin."),
                                 p("The app discovers product columns automatically; no product names or date range are hard-coded.")))
    products <- attr(dat, "products")
    div(class = "status-note", strong("File loaded: "),
        paste(nrow(dat), "data rows and", length(products), "product(s):", paste(products, collapse = ", ")))
  })
  
  output$product_ui <- renderUI({
    dat <- uploaded()
    if (is.null(dat)) return(helpText("Upload a file to select a product."))
    selectInput("product", "Product", choices = attr(dat, "products"))
  })
  
  # Threshold-independent data layer.
  base_product_data <- reactive({
    dat <- uploaded()
    req(dat, input$product)
    vals <- dat[[input$product]]
    keep <- !is.na(vals)
    d <- data.frame(date = dat$date[keep], value = vals[keep],
                    original_row = dat$original_row[keep])
    d <- d[order(d$date, d$original_row), , drop = FALSE]
    rownames(d) <- NULL
    d$key <- paste(input$product, d$original_row, sep = "::")
    dec <- decisions()
    d$decision <- vapply(d$key, function(k) {
      if (!is.null(dec[[k]])) dec[[k]] else "Retained"
    }, character(1))
    d
  })
  
  # Recalculate flags using the most recently applied settings.
  product_data <- reactive({
    d <- base_product_data()
    settings <- applied_settings()
    rt <- settings$run_threshold
    st <- settings$single_threshold
    rl <- settings$run_length
    if (nrow(d) > 0) {
      d$flagged <- flag_points(d$value, run_threshold = rt,
                               run_length = rl, single_threshold = st)
      d$flag_reason <- flag_reasons(d$value, run_threshold = rt,
                                    run_length = rl, single_threshold = st)
    } else {
      d$flagged <- logical(0); d$flag_reason <- character(0)
    }
    d$status <- ifelse(d$decision == "Removed", "Removed",
                       ifelse(d$flagged, "Flagged", "Not flagged"))
    d
  })
  
  retained_data <- reactive({
    d <- base_product_data()
    d[d$decision != "Removed", , drop = FALSE]
  })
  
  positive_data <- reactive({
    d <- retained_data()
    d$value[d$value > 0]
  })
  
  make_time_plot <- reactive({
    d <- product_data()
    validate(need(nrow(d) > 0, "There are no recorded results for this product."))
    d$status <- factor(d$status, levels = c("Not flagged", "Flagged", "Removed"))
    p <- ggplot(d, aes(
      x = date, y = value, color = status, shape = status,
      key = original_row,
      text = paste0("Date: ", format(date),
                    "<br>Result: ", value, " µg per part",
                    "<br>Original CSV row: ", original_row,
                    "<br>Status: ", status,
                    ifelse(flagged, paste0("<br><b>Why flagged:</b> ", flag_reason), ""))
    )) +
      geom_line(aes(group = 1), color = "#8A8A8A", linewidth = 0.45, alpha = 0.65) +
      geom_point(size = 3.2, stroke = 1) +
      scale_color_manual(values = c("Not flagged" = "#167447",
                                    "Flagged" = "#B42318",
                                    "Removed" = "#626262")) +
      scale_shape_manual(values = c("Not flagged" = 16, "Flagged" = 17, "Removed" = 4)) +
      labs(x = "Testing date", y = "Residue (µg per part)",
           color = "Investigation status", shape = "Investigation status",
           title = paste("Residue results:", input$product)) +
      theme_minimal(base_family = "Nunito", base_size = 12) +
      theme(plot.title = element_text(color = "#2F7F7B", face = "bold"),
            axis.title = element_text(color = "#2F7F7B"),
            axis.text = element_text(color = "#205F5C"),
            legend.position = "bottom")
    p
  })
  
  output$time_plot <- renderPlotly({
    ggplotly(make_time_plot(), tooltip = "text", source = "residue_plot") %>%
      highlight(
        on = "plotly_hover", off = "plotly_deselect",
        persistent = FALSE, dynamic = FALSE, opacityDim = 0.18,
        selected = list(marker = list(opacity = 1)),
        unselected = list(marker = list(color = "#B8B8B8", opacity = 0.18))
      ) %>%
      layout(legend = list(orientation = "h", x = 0, y = -0.22),
             margin = list(b = 90)) %>%
      config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("lasso2d", "select2d")) %>%
      # Fix for event_data(): explicitly register the click event.
      event_register("plotly_click")
  })
  
  observeEvent(event_data("plotly_click", source = "residue_plot"), {
    click <- event_data("plotly_click", source = "residue_plot")
    if (!is.null(click$key) && length(click$key)) {
      row <- as.integer(click$key[[1]])
      selected_row(row)
      d <- base_product_data()
      hit <- d[d$original_row == row, , drop = FALSE]
      if (nrow(hit)) selected_key(hit$key[[1]])
    }
  })
  
  output$selected_observation <- renderDT({
    dat <- uploaded()
    row <- selected_row()
    if (is.null(dat) || is.null(row)) {
      return(datatable(data.frame(Message = "Click a point on the time plot to identify its source row."),
                       options = list(dom = "t"), rownames = FALSE))
    }
    d <- product_data()
    hit <- d[d$original_row == row, , drop = FALSE]
    if (!nrow(hit)) {
      return(datatable(data.frame(Message = "The selected observation is not in the current product view."),
                       options = list(dom = "t"), rownames = FALSE))
    }
    result <- data.frame(
      Product = input$product, Date = as.character(hit$date),
      `Result (µg per part)` = hit$value,
      `Original CSV row` = hit$original_row,
      `Investigation flag` = ifelse(hit$flagged, "Yes", "No"),
      `Reason flagged` = ifelse(hit$flagged, hit$flag_reason, "—"),
      Decision = hit$decision, check.names = FALSE
    )
    datatable(result, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })
  
  output$decision_ui <- renderUI({
    d <- product_data()
    flagged <- d[d$flagged, , drop = FALSE]
    if (!nrow(flagged))
      return(helpText("There are currently no flagged observations for this product and these thresholds."))
    choices <- setNames(flagged$key,
                        paste0("Row ", flagged$original_row, " | ", format(flagged$date),
                               " | ", flagged$value, " µg/part"))
    selectInput("decision_point", "Flagged observation", choices = choices,
                selected = if (!is.null(selected_key()) && selected_key() %in% choices)
                  selected_key() else choices[[1]])
  })
  
  apply_decision <- function(value) {
    req(input$decision_point)
    dec <- decisions()
    dec[[input$decision_point]] <- value
    decisions(dec)
    selected_key(input$decision_point)
    selected_row(as.integer(sub(".*::", "", input$decision_point)))
    showNotification(paste("Observation marked", tolower(value), "."),
                     type = "message")
  }
  
  observeEvent(input$mark_retain, apply_decision("Retained"))
  observeEvent(input$mark_remove, apply_decision("Removed"))
  
  output$flag_table <- renderDT({
    d <- product_data()
    f <- d[d$flagged, , drop = FALSE]
    if (!nrow(f)) {
      f <- data.frame(Note = "No observations are currently flagged.")
    } else {
      f <- data.frame(Date = as.character(f$date),
                      `Result (µg per part)` = f$value,
                      `Original CSV row` = f$original_row,
                      `Reason flagged` = f$flag_reason,
                      Decision = f$decision, check.names = FALSE)
    }
    datatable(f, rownames = FALSE,
              options = list(pageLength = 5, scrollX = TRUE, lengthChange = FALSE))
  })
  
  output$zero_metric <- renderUI({
    d <- retained_data()
    div(class = "metric-card",
        div(class = "metric-label", "Zero-residue results"),
        div(class = "metric-value", sum(d$value == 0)))
  })
  
  output$positive_metric <- renderUI({
    positive <- positive_data()
    div(class = "metric-card",
        div(class = "metric-label", "Positive results retained"),
        div(class = "metric-value", length(positive)))
  })
  
  ad_result <- reactive({
    positive <- positive_data()
    if (length(positive) < 8) return(NA_real_)
    tryCatch(ad_pvalue(positive), error = function(e) NA_real_)
  })
  
  output$ad_metric <- renderUI({
    positive <- positive_data()
    p <- ad_result()
    label <- if (is.na(p)) "Not available" else format.pval(p, digits = 4, eps = 0.0001)
    div(class = "metric-card",
        div(class = "metric-label", "Anderson–Darling p-value"),
        div(class = "metric-value", label),
        div(class = "help-text",
            if (length(positive) < 8) "At least 8 positive results are needed."
            else "Positive retained results"))
  })
  
  make_density_plot <- reactive({
    positive <- positive_data()
    validate(
      need(length(positive) >= 2,
           "At least two positive retained results are needed for a density plot."),
      need(length(unique(positive)) >= 2,
           "A density plot requires at least two distinct positive values.")
    )
    ggplot(data.frame(value = positive), aes(x = value)) +
      geom_density(fill = "#2F7F7B", color = "#205F5C", alpha = 0.30, linewidth = 1) +
      labs(title = paste("Positive residue distribution:", input$product),
           x = "Residue (µg per part)", y = "Density") +
      theme_minimal(base_family = "Nunito", base_size = 12) +
      theme(plot.title = element_text(color = "#2F7F7B", face = "bold"),
            axis.title = element_text(color = "#2F7F7B"),
            axis.text = element_text(color = "#205F5C"))
  })
  
  output$density_plot <- renderPlot(make_density_plot())
  
  get_plot_dimensions <- function(width_input, height_input,
                                  fallback_width, fallback_height) {
    if (is.null(width_input) || is.null(height_input) ||
        !is.finite(width_input) || !is.finite(height_input) ||
        width_input <= 0 || height_input <= 0) {
      return(list(width = fallback_width, height = fallback_height))
    }
    list(width = width_input, height = height_input)
  }
  
  output$download_time <- downloadHandler(
    filename = function() {
      req(input$product)
      paste0("Residue_Explorer_", input$product, "_time_plot.png")
    },
    content = function(file) {
      dimensions <- get_plot_dimensions(input$time_plot_width, input$time_plot_height,
                                        fallback_width = 960, fallback_height = 420)
      ggsave(filename = file, plot = make_time_plot(),
             width = dimensions$width, height = dimensions$height,
             units = "px", dpi = 300, bg = "#FFF8EE")
    }
  )
  
  output$download_density <- downloadHandler(
    filename = function() {
      req(input$product)
      paste0("Residue_Explorer_", input$product, "_density_plot.png")
    },
    content = function(file) {
      dimensions <- get_plot_dimensions(input$density_plot_width, input$density_plot_height,
                                        fallback_width = 960, fallback_height = 350)
      ggsave(filename = file, plot = make_density_plot(),
             width = dimensions$width, height = dimensions$height,
             units = "px", dpi = 300, bg = "#FFF8EE")
    }
  )
}

shinyApp(ui, server)
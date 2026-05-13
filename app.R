library(shiny)
library(readxl)
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)

count_delimiter <- function(text, delimiter) {
  matches <- gregexpr(delimiter, text, fixed = TRUE)[[1]]

  if (identical(matches, -1L)) {
    return(0L)
  }

  length(matches)
}

read_complaint_file <- function(path, name) {
  extension <- tolower(tools::file_ext(name))

  if (extension == "csv") {
    first_line <- readLines(path, n = 1, warn = FALSE)
    separator <- if (count_delimiter(first_line, ";") > count_delimiter(first_line, ",")) ";" else ","

    return(read.csv(
      path,
      sep = separator,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    ))
  }

  if (extension %in% c("xlsx", "xls")) {
    return(as.data.frame(read_excel(path), stringsAsFactors = FALSE))
  }

  stop("Formato de arquivo não suportado. Use .csv, .xlsx ou .xls.")
}

parse_complaint_dates <- function(values) {
  if (inherits(values, "Date")) {
    return(values)
  }

  if (inherits(values, "POSIXct") || inherits(values, "POSIXlt")) {
    return(as.Date(values))
  }

  suppressWarnings(parse_date_time(
    values,
    orders = c("dmy", "ymd", "mdy", "dmy HMS", "ymd HMS", "mdy HMS")
  ))
}

normalize_complaints <- function(data, product_col, date_col, reason_col) {
  data %>%
    transmute(
      produto = trimws(as.character(.data[[product_col]])),
      data_reclamacao = parse_complaint_dates(.data[[date_col]]),
      motivo = trimws(as.character(.data[[reason_col]]))
    ) %>%
    filter(
      !is.na(produto), produto != "",
      !is.na(data_reclamacao),
      !is.na(motivo), motivo != ""
    ) %>%
    mutate(data_reclamacao = as.Date(data_reclamacao)) %>%
    arrange(data_reclamacao)
}

add_period <- function(data, period) {
  if (period == "mensal") {
    return(data %>% mutate(periodo = floor_date(data_reclamacao, "month"), periodo_rotulo = format(periodo, "%Y-%m")))
  }

  if (period == "trimestral") {
    return(data %>% mutate(
      periodo = floor_date(data_reclamacao, "quarter"),
      periodo_rotulo = paste0(year(data_reclamacao), "-T", quarter(data_reclamacao))
    ))
  }

  if (period == "semestral") {
    return(data %>% mutate(
      semestre = if_else(month(data_reclamacao) <= 6, 1L, 2L),
      periodo = make_date(year(data_reclamacao), if_else(semestre == 1L, 1L, 7L), 1L),
      periodo_rotulo = paste0(year(data_reclamacao), "-S", semestre)
    ))
  }

  stop("Período inválido.")
}

aggregate_variation <- function(data, category, period, top_n = NULL) {
  filtered <- data

  if (!is.null(top_n)) {
    top_values <- data %>%
      count(.data[[category]], sort = TRUE, name = "total") %>%
      slice_head(n = top_n) %>%
      pull(.data[[category]])

    filtered <- data %>% filter(.data[[category]] %in% top_values)
  }

  add_period(filtered, period) %>%
    count(periodo, periodo_rotulo, .data[[category]], name = "quantidade") %>%
    arrange(periodo, desc(quantidade))
}

variation_plot <- function(data, category, period, title, top_n = NULL) {
  plot_data <- aggregate_variation(data, category, period, top_n)

  ggplot(plot_data, aes(x = periodo_rotulo, y = quantidade, color = .data[[category]], group = .data[[category]])) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
      title = title,
      x = "Período",
      y = "Quantidade de reclamações",
      color = if (category == "motivo") "Motivo" else "Produto"
    ) +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")
}

pareto_data <- function(data, category) {
  data %>%
    count(.data[[category]], sort = TRUE, name = "quantidade") %>%
    mutate(
      percentual = quantidade / sum(quantidade),
      percentual_acumulado = cumsum(percentual),
      ordem = row_number(),
      categoria = .data[[category]]
    )
}

pareto_plot <- function(data, category, title) {
  plot_data <- pareto_data(data, category)
  max_count <- max(plot_data$quantidade)

  ggplot(plot_data, aes(x = reorder(categoria, -ordem))) +
    geom_col(aes(y = quantidade), fill = "#2E86AB") +
    geom_line(aes(y = percentual_acumulado * max_count, group = 1), color = "#F18F01", linewidth = 1) +
    geom_point(aes(y = percentual_acumulado * max_count), color = "#F18F01", size = 2) +
    geom_hline(yintercept = 0.8 * max_count, linetype = "dashed", color = "#C73E1D") +
    scale_y_continuous(
      name = "Quantidade de reclamações",
      sec.axis = sec_axis(~ . / max_count, labels = percent, name = "% acumulado")
    ) +
    labs(title = title, x = if (category == "motivo") "Motivo da reclamação" else "Produto") +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

ui <- fluidPage(
  titlePanel("Dashboard de Reclamações de Mercado"),
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Arquivo de reclamações (.csv, .xlsx ou .xls)", accept = c(".csv", ".xlsx", ".xls")),
      uiOutput("column_mapping"),
      radioButtons(
        "pareto_category",
        "Categoria do Pareto",
        choices = c("Motivo reclamado" = "motivo", "Produto" = "produto"),
        selected = "motivo"
      ),
      helpText("A planilha precisa ter produto, data da reclamação e motivo reclamado.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Resumo",
          br(),
          fluidRow(
            column(3, strong("Reclamações válidas"), textOutput("total_complaints")),
            column(3, strong("Produtos"), textOutput("total_products")),
            column(3, strong("Motivos"), textOutput("total_reasons")),
            column(3, strong("Período da base"), textOutput("date_range"))
          ),
          br(),
          tableOutput("preview")
        ),
        tabPanel(
          "Tipos de reclamação",
          h3("Variação por tipo de reclamação"),
          plotOutput("reason_monthly", height = 420),
          plotOutput("reason_quarterly", height = 420),
          plotOutput("reason_semester", height = 420)
        ),
        tabPanel(
          "Produtos Top 10",
          h3("Produtos mais reclamados — Top 10"),
          plotOutput("product_top10_monthly", height = 420),
          plotOutput("product_top10_quarterly", height = 420),
          plotOutput("product_top10_semester", height = 420)
        ),
        tabPanel(
          "Produtos Top 5",
          h3("Produtos mais reclamados — Top 5"),
          plotOutput("product_top5_monthly", height = 420),
          plotOutput("product_top5_quarterly", height = 420),
          plotOutput("product_top5_semester", height = 420)
        ),
        tabPanel(
          "Pareto",
          h3("Pareto geral"),
          plotOutput("pareto_general", height = 520),
          h3("Pareto por trimestre"),
          uiOutput("quarterly_paretos")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  raw_data <- reactive({
    req(input$file)
    read_complaint_file(input$file$datapath, input$file$name)
  })

  output$column_mapping <- renderUI({
    req(raw_data())
    cols <- names(raw_data())
    tagList(
      selectInput("product_col", "Coluna com nome do produto", choices = cols, selected = cols[1]),
      selectInput("date_col", "Coluna com data da reclamação", choices = cols, selected = cols[min(2, length(cols))]),
      selectInput("reason_col", "Coluna com motivo reclamado", choices = cols, selected = cols[min(3, length(cols))])
    )
  })

  complaints <- reactive({
    req(raw_data(), input$product_col, input$date_col, input$reason_col)
    normalized <- normalize_complaints(raw_data(), input$product_col, input$date_col, input$reason_col)
    validate(need(nrow(normalized) > 0, "Não há linhas válidas após converter datas e remover campos vazios."))
    normalized
  })

  output$total_complaints <- renderText(format(nrow(complaints()), big.mark = ".", decimal.mark = ","))
  output$total_products <- renderText(n_distinct(complaints()$produto))
  output$total_reasons <- renderText(n_distinct(complaints()$motivo))
  output$date_range <- renderText({
    paste(format(min(complaints()$data_reclamacao), "%d/%m/%Y"), "a", format(max(complaints()$data_reclamacao), "%d/%m/%Y"))
  })
  output$preview <- renderTable(head(complaints(), 20))

  output$reason_monthly <- renderPlot(variation_plot(complaints(), "motivo", "mensal", "Variação mensal das reclamações por motivo"))
  output$reason_quarterly <- renderPlot(variation_plot(complaints(), "motivo", "trimestral", "Variação trimestral das reclamações por motivo"))
  output$reason_semester <- renderPlot(variation_plot(complaints(), "motivo", "semestral", "Variação semestral das reclamações por motivo"))

  output$product_top10_monthly <- renderPlot(variation_plot(complaints(), "produto", "mensal", "Variação mensal — Top 10 produtos", 10))
  output$product_top10_quarterly <- renderPlot(variation_plot(complaints(), "produto", "trimestral", "Variação trimestral — Top 10 produtos", 10))
  output$product_top10_semester <- renderPlot(variation_plot(complaints(), "produto", "semestral", "Variação semestral — Top 10 produtos", 10))

  output$product_top5_monthly <- renderPlot(variation_plot(complaints(), "produto", "mensal", "Variação mensal — Top 5 produtos", 5))
  output$product_top5_quarterly <- renderPlot(variation_plot(complaints(), "produto", "trimestral", "Variação trimestral — Top 5 produtos", 5))
  output$product_top5_semester <- renderPlot(variation_plot(complaints(), "produto", "semestral", "Variação semestral — Top 5 produtos", 5))

  output$pareto_general <- renderPlot(pareto_plot(complaints(), input$pareto_category, "Pareto geral das reclamações"))

  quarter_labels <- reactive({
    add_period(complaints(), "trimestral") %>%
      distinct(periodo, periodo_rotulo) %>%
      arrange(periodo) %>%
      pull(periodo_rotulo)
  })

  output$quarterly_paretos <- renderUI({
    req(quarter_labels())
    tagList(lapply(quarter_labels(), function(label) {
      plotOutput(outputId = paste0("pareto_", make.names(label)), height = 480)
    }))
  })

  observe({
    req(quarter_labels())
    for (label in quarter_labels()) {
      local({
        current_label <- label
        output[[paste0("pareto_", make.names(current_label))]] <- renderPlot({
          quarter_data <- add_period(complaints(), "trimestral") %>% filter(periodo_rotulo == current_label)
          pareto_plot(quarter_data, input$pareto_category, paste("Pareto das reclamações —", current_label))
        })
      })
    }
  })
}

shinyApp(ui, server)

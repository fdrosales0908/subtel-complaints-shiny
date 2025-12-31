# app.R ----------------------------------------------------
# Reclamos Subtel recibidos desde enero 2023 hasta diciembre 2025

library(shiny)
library(readxl)
library(dplyr)
library(stringr)
library(lubridate)
library(janitor)
library(tidyr)
library(ggplot2)
library(scales)

# -----------------------
# Helpers
# -----------------------
col_empresas <- c(
  "MOVISTAR" = "#5BC0EB",  # celeste
  "ENTEL"    = "#1F4ED8",  # azul
  "CLARO"    = "#E63946",  # rojo
  "WOM"      = "#7B2CBF"   # morado
)

# Detecta columnas clave aunque vengan con nombres algo distintos
detect_cols <- function(df_names) {
  col_fecha   <- intersect(df_names, c("fecha_op", "fecha", "fecha_reclamo", "fecha_ingreso"))[1]
  col_empresa <- intersect(df_names, c("empresa", "compania", "compañia"))[1]
  col_motivo  <- intersect(df_names, c("tipo_de_motivo", "motivo", "categoria", "tipo_motivo"))[1]
  list(col_fecha = col_fecha, col_empresa = col_empresa, col_motivo = col_motivo)
}

clean_data <- function(df_raw) {
  df_raw <- janitor::clean_names(df_raw)
  cols <- detect_cols(names(df_raw))
  
  if (any(is.na(unlist(cols)))) {
    stop("No encontré alguna columna clave (fecha/empresa/motivo). Revisa names(df_raw) y ajusta los nombres.")
  }
  
  col_fecha   <- cols$col_fecha
  col_empresa <- cols$col_empresa
  col_motivo  <- cols$col_motivo
  
  df <- df_raw %>%
    mutate(
      # Fecha (intenta dmy y luego ymd)
      fecha = suppressWarnings(dmy(.data[[col_fecha]])),
      fecha = if_else(is.na(fecha), suppressWarnings(ymd(.data[[col_fecha]])), fecha),
      
      anio = year(fecha),
      mes  = month(fecha),
      
      # Empresa a 4 marcas
      empresa_clean = .data[[col_empresa]] %>% str_to_upper() %>% str_squish(),
      empresa = case_when(
        str_detect(empresa_clean, "WOM") ~ "WOM",
        str_detect(empresa_clean, "CLARO") ~ "CLARO",
        str_detect(empresa_clean, "ENTEL") ~ "ENTEL",
        str_detect(empresa_clean, "MOVISTAR") ~ "MOVISTAR",
        TRUE ~ NA_character_
      ),
      
      # Motivo -> categoría
      motivo_clean = .data[[col_motivo]] %>% str_to_lower() %>% str_squish(),
      categoria = if_else(
        str_detect(motivo_clean, "suscripci[oó]n\\s+no\\s+reconocida|suscripcion\\s+no\\s+reconocida"),
        "Suscripción no reconocida",
        "Otros"
      ),
      
      # Periodo mensual (primer día del mes)
      periodo = as.Date(sprintf("%d-%02d-01", anio, mes))
    ) %>%
    filter(
      !is.na(fecha),
      !is.na(empresa),
      empresa %in% c("WOM", "CLARO", "ENTEL", "MOVISTAR"),
      !is.na(periodo)
    )
  
  df
}

make_base100 <- function(df_snr) {
  # Base 100 por empresa: base = primer mes con reclamos > 0
  df_snr %>%
    arrange(empresa, periodo) %>%
    group_by(empresa) %>%
    mutate(
      base = first(reclamos),
      indice_100 = if_else(base > 0, (reclamos / base) * 100, NA_real_)
    ) %>%
    ungroup()
}

# -----------------------
# UI
# -----------------------
ui <- fluidPage(
  titlePanel("Reclamos Subtel recibidos desde enero 2023 hasta diciembre 2025"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Sube el Excel (BD_Transparencia_...xlsx)", accept = c(".xlsx")),
      helpText("Tip: para ShinyApps, sube el archivo acá. En local igual sirve."),
      checkboxGroupInput(
        "empresas", "Empresas",
        choices = c("WOM", "CLARO", "ENTEL", "MOVISTAR"),
        selected = c("WOM", "CLARO", "ENTEL", "MOVISTAR")
      ),
      dateRangeInput(
        "rango", "Rango de fechas",
        start = as.Date("2023-01-01"),
        end   = as.Date("2025-12-31"),
        min = as.Date("2023-01-01"),
        max = as.Date("2025-12-31"),
        format = "yyyy-mm-dd"
      ),
      hr(),
      tags$div(
        style = "background:#f7f7f7; padding:10px; border-radius:8px;",
        tags$b("Nota Base 100: "),
        tags$span(
          "Cada empresa parte en 100 en su primer mes con reclamos por “Suscripción no reconocida”. ",
          "Si en un mes el índice es 150, significa que ese mes tuvo 50% más reclamos que su mes base. ",
          "Sirve para comparar tendencia entre empresas aunque tengan volúmenes distintos."
        )
      )
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Evolución (SNR)",
          plotOutput("p_snr_line", height = 420),
          plotOutput("p_snr_base100", height = 420)
        ),
        tabPanel(
          "Proporciones",
          plotOutput("p_prop_total", height = 420),
          plotOutput("p_prop_mensual", height = 420)
        ),
        tabPanel(
          "Datos",
          h4("Vista previa (filtrado)"),
          tableOutput("tbl_preview"),
          h4("Resumen mensual (SNR)"),
          tableOutput("tbl_snr"),
          h4("Proporción mensual (SNR / Total)"),
          tableOutput("tbl_prop_mes")
        )
      )
    )
  )
)

# -----------------------
# Server
# -----------------------
server <- function(input, output, session) {
  
  df <- reactive({
    req(input$file)
    df_raw <- readxl::read_excel(input$file$datapath)
    clean_data(df_raw)
  })
  
  df_f <- reactive({
    req(df())
    df() %>%
      filter(
        empresa %in% input$empresas,
        fecha >= input$rango[1],
        fecha <= input$rango[2]
      )
  })
  
  resumen_snr <- reactive({
    req(df_f())
    df_f() %>%
      filter(categoria == "Suscripción no reconocida") %>%
      count(empresa, anio, mes, periodo, name = "reclamos") %>%
      arrange(empresa, periodo)
  })
  
  indice_base_100 <- reactive({
    req(resumen_snr())
    make_base100(resumen_snr())
  })
  
  prop_total_empresa <- reactive({
    req(df_f())
    df_f() %>%
      count(empresa, categoria, name = "reclamos") %>%
      group_by(empresa) %>%
      mutate(
        total_empresa = sum(reclamos),
        proporcion = reclamos / total_empresa
      ) %>%
      ungroup()
  })
  
  prop_mes <- reactive({
    req(df_f())
    # % mensual de SNR dentro del total mensual por empresa
    tot_mes <- df_f() %>%
      count(empresa, periodo, name = "total_mes")
    
    snr_mes <- df_f() %>%
      filter(categoria == "Suscripción no reconocida") %>%
      count(empresa, periodo, name = "snr_mes")
    
    tot_mes %>%
      left_join(snr_mes, by = c("empresa", "periodo")) %>%
      mutate(
        snr_mes = replace_na(snr_mes, 0L),
        prop_snr = if_else(total_mes > 0, snr_mes / total_mes, NA_real_)
      ) %>%
      arrange(empresa, periodo)
  })
  
  # ---- Plots ----
  
  output$p_snr_line <- renderPlot({
    req(resumen_snr())
    ggplot(resumen_snr(), aes(x = periodo, y = reclamos, color = empresa, group = empresa)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_color_manual(values = col_empresas) +
      scale_x_date(date_breaks = "2 months", date_labels = "%Y-%m") +
      labs(
        title = "Evolución de reclamos – Suscripción no reconocida",
        x = "Mes",
        y = "N° reclamos",
        color = "Empresa"
      ) +
      theme_minimal()
  })
  
  output$p_snr_base100 <- renderPlot({
    req(indice_base_100())
    ggplot(indice_base_100(), aes(x = periodo, y = indice_100, color = empresa, group = empresa)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
      scale_color_manual(values = col_empresas) +
      scale_x_date(date_breaks = "2 months", date_labels = "%Y-%m") +
      labs(
        title = "Índice Base 100 – Suscripción no reconocida",
        subtitle = "Base = primer mes con reclamos por empresa",
        x = "Mes",
        y = "Índice (Base 100)",
        color = "Empresa"
      ) +
      theme_minimal()
  })
  
  output$p_prop_total <- renderPlot({
    req(prop_total_empresa())
    ggplot(prop_total_empresa(), aes(x = empresa, y = proporcion, fill = categoria)) +
      geom_col() +
      scale_y_continuous(labels = percent_format(accuracy = 1)) +
      labs(
        title = "Proporción total de reclamos por empresa",
        subtitle = "Suscripción no reconocida vs Otros (en el período seleccionado)",
        x = "Empresa",
        y = "% del total de reclamos",
        fill = "Categoría"
      ) +
      theme_minimal()
  })
  
  output$p_prop_mensual <- renderPlot({
    req(prop_mes())
    ggplot(prop_mes(), aes(x = periodo, y = prop_snr, color = empresa, group = empresa)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_y_continuous(labels = percent_format(accuracy = 1)) +
      scale_color_manual(values = col_empresas) +
      scale_x_date(date_breaks = "2 months", date_labels = "%Y-%m") +
      labs(
        title = "% mensual de reclamos por “Suscripción no reconocida”",
        subtitle = "Proporción dentro del total mensual por empresa",
        x = "Mes",
        y = "% del total mensual",
        color = "Empresa"
      ) +
      theme_minimal()
  })
  
  # ---- Tables ----
  output$tbl_preview <- renderTable({
    req(df_f())
    df_f() %>% select(no_solicitud, no_op, fecha, empresa, categoria) %>% head(30)
  })
  
  output$tbl_snr <- renderTable({
    req(resumen_snr())
    resumen_snr()
  })
  
  output$tbl_prop_mes <- renderTable({
    req(prop_mes())
    prop_mes()
  })
}

shinyApp(ui, server)


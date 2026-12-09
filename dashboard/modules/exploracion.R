###########################################################
# STROKE ANALYTICS - Módulo de análisis exploratorio
# Versión 0.4
###########################################################

mod_exploracion_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    "Exploración",
    h3("Análisis exploratorio de los datos"),
    p("Muestra original: análisis descriptivo sin los filtros de Población."),

    card(
      card_header("Variables cuantitativas"),
      layout_columns(
        selectInput(ns("variable"), "Variable",
                    choices = c("Edad" = "age",
                                "Glucosa" = "avg_glucose_level",
                                "BMI" = "bmi")),
        radioButtons(ns("escala"), "Escala del histograma",
                     choices = c("Porcentaje dentro de cada grupo" = "porcentaje",
                                 "Número de registros" = "frecuencia"),
                     selected = "porcentaje"),
        sliderInput(ns("intervalos"), "Número de intervalos",
                    min = 5, max = 40, value = 20, step = 5),
        col_widths = c(4, 5, 3)
      ),
      layout_columns(
        card(
          card_header("Distribución por presencia de ictus"),
          plotly::plotlyOutput(ns("histograma"), height = "360px")
        ),
        card(
          card_header("Comparación mediante boxplots"),
          plotly::plotlyOutput(ns("boxplot"), height = "360px")
        ),
        col_widths = c(7, 5)
      ),
      DT::DTOutput(ns("descriptiva")),
      p(class = "text-muted",
        "Los porcentajes del histograma se calculan sobre los valores disponibles de cada grupo. Los boxplots ocultan los puntos individuales, sin excluirlos del cálculo.")
    ),

    card(
      card_header("Correlaciones y asociaciones"),
      selectInput(ns("metodo"), "Medida de asociación",
                  choices = c("Pearson (cuantitativas)" = "pearson",
                              "Spearman (cuantitativas)" = "spearman",
                              "V de Cramér (categóricas)" = "cramer")),
      plotly::plotlyOutput(ns("matriz"), height = "480px"),
      textOutput(ns("nota_matriz")),
      tags$details(
        tags$summary("Consultar los valores numéricos de la matriz"),
        DT::DTOutput(ns("tabla_matriz"))
      ),
      div(class = "nota-metodologica",
          strong("Interpretación"),
          p("Pearson mide asociación lineal; Spearman, asociación monótona. Ambos oscilan entre -1 y 1. V de Cramér mide intensidad de asociación entre categorías, de 0 a 1, sin dirección. Las asociaciones son descriptivas y no demuestran causalidad."))
    )
  )
}

mod_exploracion_server <- function(id, datos, colores_ictus) {
  moduleServer(id, function(input, output, session) {
    etiquetas_num <- c(age = "Edad (años)",
                       avg_glucose_level = "Glucosa (unidades)",
                       bmi = "BMI (kg/m²)")
    etiquetas_cat <- c(gender = "Sexo", hypertension = "Hipertensión",
                       heart_disease = "Enf. cardíaca", ever_married = "Estado civil",
                       work_type = "Trabajo", Residence_type = "Residencia",
                       smoking_status = "Tabaquismo", stroke = "Ictus")
    grupos <- c("Sin ictus", "Con ictus")

    fmt <- function(x, digits = 2) {
      formatC(x, format = "f", digits = digits, decimal.mark = ",")
    }

    estilo <- function(p, xaxis = list(), yaxis = list(), margen = NULL) {
      if (is.null(margen)) margen <- list(l = 65, r = 20, t = 20, b = 65)
      p <- plotly::layout(
        p,
        paper_bgcolor = "#1C2331", plot_bgcolor = "#1C2331",
        font = list(color = "#CBD5E1"),
        xaxis = modifyList(list(gridcolor = "#374151", zerolinecolor = "#475569"), xaxis),
        yaxis = modifyList(list(gridcolor = "#374151", zerolinecolor = "#475569"), yaxis),
        legend = list(orientation = "h", x = 0, y = -0.22),
        margin = margen
      )
      plotly::config(p, displaylogo = FALSE, responsive = TRUE)
    }

    seleccion <- reactive({
      req(input$variable)
      tibble::tibble(Grupo = datos$stroke, Valor = datos[[input$variable]])
    })

    # Intervalos comunes para que las dos distribuciones sean comparables.
    output$histograma <- plotly::renderPlotly({
      req(input$intervalos, input$escala)
      d <- seleccion()
      x <- d$Valor[is.finite(d$Valor)]
      validate(need(length(x) > 1 && diff(range(x)) > 0,
                    "No hay variación suficiente para el histograma."))
      limites <- seq(min(x), max(x), length.out = input$intervalos + 1L)
      relativo <- input$escala == "porcentaje"
      p <- plotly::plot_ly()
      for (grupo in grupos) {
        v <- d$Valor[d$Grupo == grupo & is.finite(d$Valor)]
        if (!length(v)) next
        h <- hist(v, breaks = limites, plot = FALSE, include.lowest = TRUE)
        proporcion <- h$counts / length(v)
        y <- if (relativo) proporcion else h$counts
        info <- paste0(grupo, "<br>Intervalo: ", fmt(head(h$breaks, -1)),
                       " – ", fmt(tail(h$breaks, -1)),
                       "<br>Registros: ", h$counts,
                       "<br>Porcentaje del grupo: ", fmt(100 * proporcion), "%",
                       "<br>Valores disponibles del grupo: ", length(v))
        p <- plotly::add_bars(p, x = h$mids, y = y, name = grupo,
                              marker = list(color = unname(colores_ictus[grupo])),
                              hovertext = info, hoverinfo = "text", textposition = "none")
      }
      p <- plotly::layout(p, barmode = "group", bargap = 0.08)
      eje_y <- list(title = if (relativo) "Porcentaje dentro del grupo" else "Número de registros",
                    rangemode = "tozero")
      if (relativo) eje_y$tickformat <- ".0%"
      estilo(p, xaxis = list(title = unname(etiquetas_num[input$variable])), yaxis = eje_y)
    })

    output$boxplot <- plotly::renderPlotly({
      d <- seleccion()
      p <- plotly::plot_ly()
      for (grupo in grupos) {
        v <- d$Valor[d$Grupo == grupo & is.finite(d$Valor)]
        if (!length(v)) next
        p <- plotly::add_trace(p, y = v, type = "box", name = grupo,
                               boxpoints = FALSE, quartilemethod = "linear",
                               marker = list(color = unname(colores_ictus[grupo])),
                               fillcolor = if (grupo == "Sin ictus") "rgba(96,165,250,0.28)" else "rgba(236,72,153,0.28)",
                               line = list(color = unname(colores_ictus[grupo])))
      }
      p <- plotly::layout(p, showlegend = FALSE)
      estilo(p, xaxis = list(title = "", type = "category"),
             yaxis = list(title = unname(etiquetas_num[input$variable])))
    })

    output$descriptiva <- DT::renderDT({
      d <- seleccion() %>%
        group_by(Grupo) %>%
        summarise(Registros = n(), Disponibles = sum(is.finite(Valor)),
                  Ausentes = sum(!is.finite(Valor)),
                  Media = mean(Valor, na.rm = TRUE),
                  DE = sd(Valor, na.rm = TRUE),
                  Mediana = median(Valor, na.rm = TRUE),
                  Q1 = unname(quantile(Valor, 0.25, na.rm = TRUE)),
                  Q3 = unname(quantile(Valor, 0.75, na.rm = TRUE)),
                  .groups = "drop")
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>%
        DT::formatRound(c("Media", "DE", "Mediana", "Q1", "Q3"), digits = 2)
    })

    # V de Cramér convencional (sin corrección de sesgo).
    cramer <- function(x, y) {
      ok <- complete.cases(x, y)
      t <- table(x[ok], y[ok])
      t <- t[rowSums(t) > 0, colSums(t) > 0, drop = FALSE]
      if (min(dim(t)) < 2L || sum(t) == 0) return(NA_real_)
      esperados <- outer(rowSums(t), colSums(t)) / sum(t)
      chi2 <- sum((t - esperados)^2 / esperados)
      sqrt(chi2 / (sum(t) * min(nrow(t) - 1, ncol(t) - 1)))
    }

    matriz_asociacion <- reactive({
      req(input$metodo)
      etiquetas <- if (input$metodo == "cramer") etiquetas_cat else etiquetas_num
      variables <- names(etiquetas)
      d <- datos[, variables, drop = FALSE]
      k <- length(variables)
      nombres <- unname(etiquetas)
      N <- matrix(0L, k, k, dimnames = list(nombres, nombres))
      M <- matrix(NA_real_, k, k, dimnames = list(nombres, nombres))
      for (i in seq_len(k)) {
        for (j in seq_len(k)) {
          x <- d[[i]]
          y <- d[[j]]
          ok <- complete.cases(x, y)
          N[i, j] <- sum(ok)
          if (input$metodo == "cramer") {
            M[i, j] <- cramer(x, y)
          } else if (sum(ok) > 1 && sd(x[ok]) > 0 && sd(y[ok]) > 0) {
            M[i, j] <- cor(x[ok], y[ok], method = input$metodo)
          }
        }
      }
      list(M = M, N = N, metodo = input$metodo)
    })

    output$matriz <- plotly::renderPlotly({
      r <- matriz_asociacion()
      M <- r$M
      v_cramer <- r$metodo == "cramer"
      texto <- matrix("", nrow(M), ncol(M))
      for (i in seq_len(nrow(M))) {
        for (j in seq_len(ncol(M))) {
          texto[i, j] <- paste0(rownames(M)[i], " / ", colnames(M)[j],
                                "<br>Coeficiente: ", fmt(M[i, j], 3),
                                "<br>Registros disponibles: ", r$N[i, j])
        }
      }
      paleta <- if (v_cramer) {
        list(list(0, "#202A39"), list(0.5, "#A23F78"), list(1, "#F9A8D4"))
      } else {
        list(list(0, "#60A5FA"), list(0.5, "#202A39"), list(1, "#F472B6"))
      }
      p <- plotly::plot_ly(x = colnames(M), y = rownames(M), z = unname(M),
                           type = "heatmap", text = texto, hoverinfo = "text",
                           zmin = if (v_cramer) 0 else -1, zmax = 1,
                           colorscale = paleta, xgap = 2, ygap = 2,
                           colorbar = list(title = if (v_cramer) "V" else "r"))
      estilo(p,
             xaxis = list(title = "", type = "category", tickangle = -35,
                          categoryorder = "array", categoryarray = colnames(M),
                          showgrid = FALSE),
             yaxis = list(title = "", type = "category", autorange = "reversed",
                          categoryorder = "array", categoryarray = rownames(M),
                          showgrid = FALSE),
             margen = list(l = 115, r = 45, t = 20, b = 115))
    })

    output$tabla_matriz <- DT::renderDT({
      M <- matriz_asociacion()$M
      DT::datatable(as.data.frame(M), rownames = TRUE,
                    options = list(dom = "t", scrollX = TRUE, ordering = FALSE)) %>%
        DT::formatRound(colnames(M), digits = 3)
    })

    output$nota_matriz <- renderText({
      r <- matriz_asociacion()
      if (r$metodo == "cramer") {
        "V de Cramér sin corrección de sesgo. Puede diferir de las estimaciones corregidas del informe en R. Las categorías muy pequeñas limitan su interpretación; Desconocido se conserva como categoría de tabaquismo."
      } else {
        paste0("Casos disponibles por pareja (n entre ", min(r$N), " y ", max(r$N),
               "). No se imputan los BMI ausentes para este análisis descriptivo.")
      }
    })
  })
}

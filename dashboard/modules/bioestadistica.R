###########################################################
# STROKE ANALYTICS - Módulo de bioestadística
# Versión 0.6 - límite visual explícito de p-valores
# Resultados originales de R: no se vuelven a ajustar modelos.
###########################################################

mod_bioestadistica_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    "Bioestadística",
    h3("Asociaciones estadísticas con el ictus"),
    p("Resultados del análisis inferencial original. Los filtros de Población no modifican estas estimaciones."),
    card(
      card_header("Contrastes y tamaños del efecto"),
      radioButtons(ns("tipo"), "Tipo de variables",
                   choices = c("Cuantitativas" = "num", "Categóricas" = "cat"),
                   inline = TRUE),
      layout_columns(
        card(
          card_header(textOutput(ns("titulo_efecto"))),
          plotOutput(ns("efecto"), height = "360px")
        ),
        card(
          card_header("Evidencia estadística tras corrección de Holm"),
          plotOutput(ns("contrastes"), height = "360px")
        ),
        col_widths = c(6, 6)
      ),
      textOutput(ns("interpretacion")),
      tags$details(
        tags$summary("Consultar tamaños del efecto y resultados numéricos"),
        DT::DTOutput(ns("tabla_efecto"))
      ),
      tags$details(
        tags$summary("Consultar detalles de los contrastes originales"),
        DT::DTOutput(ns("tabla_contrastes"))
      ),
      div(class = "nota-metodologica",
          strong("Significación estadística y magnitud"),
          p("Un p-valor pequeño no implica una asociación intensa ni relevancia clínica. Los intervalos de confianza son nominales del 95 %; los p-valores se ajustaron por Holm dentro de cada familia de contrastes."))
    ),
    card(
      card_header("Asociaciones globales tras el ajuste multivariable"),
      radioButtons(ns("metodo"), "Método de contraste",
                   choices = c("Verosimilitud penalizada" = "plr", "Wald" = "wald", "Comparar ambos" = "ambos"),
                   selected = "ambos", inline = TRUE),
      layout_columns(
        value_box(title = "Variables con evidencia (PLR)",
                  value = textOutput(ns("kpi_plr")), showcase = bs_icon("check-circle")),
        value_box(title = "Variables con evidencia (Wald)",
                  value = textOutput(ns("kpi_wald")), showcase = bs_icon("check-circle")),
        value_box(title = "Concordancia de significación",
                  value = textOutput(ns("kpi_concordancia")), showcase = bs_icon("diagram-3")),
        col_widths = c(4, 4, 4)
      ),
      plotOutput(ns("globales"), height = "500px"),
      tags$details(
        tags$summary("Consultar p-valores y grados de libertad"),
        DT::DTOutput(ns("tabla_globales"))
      ),
      div(class = "nota-metodologica",
          strong("Modelo multivariable de Firth"),
          p("4.909 casos completos y 209 eventos en el análisis original. La edad se representa mediante un spline cúbico natural. La concordancia entre contrastes no constituye una validación independiente. No se pueden establecer relaciones causales ni estimar directamente el riesgo futuro de ictus."))
    )
  )
}

mod_bioestadistica_server <- function(id, tablas, tema_graficos) {
  moduleServer(id, function(input, output, session) {
    # Comprobar la estructura de las tablas exportadas.
    requisitos <- list(
      mann_whitney = c("Variable", "N_sin_ictus", "N_con_ictus", "Mediana_sin_ictus", "Mediana_con_ictus", "U", "p_valor", "p_ajustado", "Significativo"),
      tamanos_efecto = c("Variable", "Efecto", "IC_inferior", "IC_superior", "Magnitud"),
      contrastes_categoricos = c("Variable", "Registros", "Frecuencia_minima", "Porcentaje_menor_5", "Metodo", "p_valor", "p_ajustado", "Significativo"),
      v_cramer = c("Variable", "V_Cramer", "IC_inferior", "IC_superior"),
      comparacion_contrastes = c("Etiqueta", "GL_Wald", "GL_PLR", "p_Wald_Holm", "p_PLR_Holm", "Significativo_Wald", "Significativo_PLR", "Concordancia")
    )
    for (nombre in names(requisitos)) {
      if (!nombre %in% names(tablas) || !all(requisitos[[nombre]] %in% names(tablas[[nombre]]))) {
        stop("Faltan datos o columnas en la tabla exportada: ", nombre)
      }
    }

    etiquetas <- c(age = "Edad", avg_glucose_level = "Glucosa", bmi = "BMI",
                   gender = "Sexo", hypertension = "Hipertensión", heart_disease = "Enf. cardíaca",
                   ever_married = "Estado civil", work_type = "Tipo de trabajo",
                   Residence_type = "Residencia", smoking_status = "Tabaquismo")
    etiqueta <- function(x) dplyr::recode(as.character(x), !!!etiquetas)
    formato_p <- function(p) {
      ifelse(is.na(p), "—", ifelse(p < 0.0001, "< 0,0001",
                                  formatC(p, digits = 5, format = "f", decimal.mark = ",")))
    }
    # Solo se transforma el p-valor para visualizarlo; nunca se ajusta de nuevo.
    log_p <- function(p) -log10(pmax(p, 0.0001))
    escala_p <- function() scale_x_continuous(breaks = 0:4, labels = c("0", "1", "2", "3", "4+"), limits = c(0, 4), expand = expansion(mult = c(0, .04)))
    formato_tabla <- function(d, columnas = NULL) {
      t <- DT::datatable(d, rownames = FALSE, escape = TRUE,
                        options = list(dom = "t", paging = FALSE, scrollX = TRUE))
      if (length(columnas)) t <- DT::formatRound(t, columnas, digits = 4)
      t
    }
    tema <- tema_graficos + theme(legend.position = "bottom", panel.grid.minor = element_blank())

    efectos <- reactive({
      req(input$tipo)
      if (input$tipo == "num") {
        tablas$tamanos_efecto %>%
          transmute(Variable, Etiqueta = etiqueta(Variable), Valor = Efecto,
                    IC_inferior, IC_superior, Magnitud)
      } else {
        tablas$v_cramer %>%
          transmute(Variable, Etiqueta = etiqueta(Variable), Valor = V_Cramer,
                    IC_inferior, IC_superior)
      }
    })
    contrastes <- reactive({
      req(input$tipo)
      d <- if (input$tipo == "num") tablas$mann_whitney else tablas$contrastes_categoricos
      d %>% mutate(Etiqueta = etiqueta(Variable))
    })

    output$titulo_efecto <- renderText({
      if (input$tipo == "num") "Correlación biserial por rangos" else "V de Cramér corregida por sesgo"
    })
    output$interpretacion <- renderText({
      if (input$tipo == "num") {
        "Mann–Whitney: se comparan las distribuciones de ambos grupos. Un efecto positivo indica tendencia a valores mayores en el grupo con ictus; no es una medida de riesgo. La edad presenta el mayor efecto observado."
      } else {
        "Chi-cuadrado o Fisher según las frecuencias esperadas. V de Cramér mide intensidad, no dirección. Las estimaciones de este apartado están corregidas por sesgo, a diferencia de la matriz descriptiva convencional de Exploración."
      }
    })
    output$efecto <- renderPlot({
      d <- efectos() %>% mutate(Etiqueta = reorder(Etiqueta, Valor))
      cuant <- input$tipo == "num"
      ggplot(d, aes(x = Valor, y = Etiqueta)) +
        geom_vline(xintercept = 0, linetype = "dashed", color = "#94A3B8") +
        geom_errorbar(aes(xmin = IC_inferior, xmax = IC_superior),
                      orientation = "y", width = 0.18, linewidth = 0.9, color = "#60A5FA") +
        geom_point(size = 3.5, color = "#EC4899") +
        coord_cartesian(xlim = if (cuant) c(-1, 1) else c(0, 1)) +
        labs(x = if (cuant) "Correlación biserial por rangos" else "V de Cramér",
             y = NULL, caption = "Intervalos nominales del 95 %") + tema
    })
    output$contrastes <- renderPlot({
      d <- contrastes() %>% mutate(Log_p = log_p(p_ajustado),
                                    Etiqueta = reorder(Etiqueta, Log_p))
      ggplot(d, aes(x = Log_p, y = Etiqueta, fill = Significativo)) +
        geom_col(width = 0.65) +
        geom_vline(xintercept = -log10(0.05), linetype = "dashed", color = "#F1F5F9") +
        scale_fill_manual(values = c("Sí" = "#EC4899", "No" = "#64748B")) +
        escala_p() +
        labs(x = "−log10(p Holm), limitado a 4", y = NULL, fill = "p Holm < 0,05",
             caption = "4+: p ≤ 0,0001. Línea discontinua: p ajustado = 0,05.") + tema
    })
    output$tabla_efecto <- DT::renderDT({
      d <- efectos() %>% select(-Variable)
      names(d)[names(d) == "Etiqueta"] <- "Variable"
      names(d)[names(d) == "Valor"] <- if (input$tipo == "num") "Biserial por rangos" else "V de Cramér"
      formato_tabla(d, names(d)[vapply(d, is.numeric, logical(1))])
    })
    output$tabla_contrastes <- DT::renderDT({
      d <- contrastes() %>% select(-Variable) %>% relocate(Etiqueta) %>%
        mutate(across(c(p_valor, p_ajustado), formato_p))
      names(d)[names(d) == "Etiqueta"] <- "Variable"
      formato_tabla(d)
    })

    # Contrastes globales ajustados, calculados previamente sobre casos completos.
    globales <- tablas$comparacion_contrastes
    output$kpi_plr <- renderText({paste0(sum(globales$Significativo_PLR == "Sí"), "/", nrow(globales))})
    output$kpi_wald <- renderText({paste0(sum(globales$Significativo_Wald == "Sí"), "/", nrow(globales))})
    output$kpi_concordancia <- renderText({
      scales::percent(mean(globales$Concordancia == "Sí"), accuracy = 1, decimal.mark = ",")
    })
    output$globales <- renderPlot({
      req(input$metodo)
      orden <- globales$Etiqueta[order(globales$p_PLR_Holm, decreasing = TRUE)]
      d <- globales %>% select(Etiqueta, p_Wald_Holm, p_PLR_Holm) %>%
        tidyr::pivot_longer(-Etiqueta, names_to = "Metodo", values_to = "p_Holm") %>%
        mutate(Metodo = recode(Metodo, p_Wald_Holm = "Wald", p_PLR_Holm = "Verosimilitud penalizada"),
               Etiqueta = factor(Etiqueta, levels = unique(orden)), Log_p = log_p(p_Holm))
      if (input$metodo == "wald") d <- filter(d, Metodo == "Wald")
      if (input$metodo == "plr") d <- filter(d, Metodo == "Verosimilitud penalizada")
      ggplot(d, aes(x = Log_p, y = Etiqueta, fill = Metodo)) +
        geom_col(position = position_dodge(width = 0.8), width = 0.7) +
        geom_vline(xintercept = -log10(0.05), linetype = "dashed", color = "#F1F5F9") +
        scale_fill_manual(values = c("Wald" = "#60A5FA", "Verosimilitud penalizada" = "#EC4899")) +
        escala_p() +
        labs(x = "−log10(p Holm), limitado a 4", y = NULL, fill = "Método",
             caption = "4+: p ≤ 0,0001. Línea discontinua: p ajustado = 0,05.") + tema
    })
    output$tabla_globales <- DT::renderDT({
      d <- globales %>%
        transmute(Variable = Etiqueta, `GL Wald` = GL_Wald,
                  `p Holm Wald` = formato_p(p_Wald_Holm), `Significativo Wald` = Significativo_Wald,
                  `GL PLR` = GL_PLR, `p Holm PLR` = formato_p(p_PLR_Holm),
                  `Significativo PLR` = Significativo_PLR, Concordancia)
      formato_tabla(d)
    })
  })
}

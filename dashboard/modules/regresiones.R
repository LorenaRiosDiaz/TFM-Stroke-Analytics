###########################################################
# STROKE ANALYTICS - Regresiones y curvas de edad
# Version 0.6 - Resultados exportados, sin reajustar modelos
###########################################################

mod_regresiones_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    "Regresiones",
    h3("Asociaciones crudas y ajustadas"),
    p("Resultados del análisis inferencial original mediante regresión logística penalizada de Firth. Los filtros de Población no modifican estas estimaciones."),
    layout_columns(
      value_box(title = "Casos completos", value = textOutput(ns("n")), showcase = bs_icon("database")),
      value_box(title = "Casos de ictus", value = textOutput(ns("eventos")), showcase = bs_icon("heart-pulse")),
      value_box(title = "Predictores", value = textOutput(ns("predictores")), showcase = bs_icon("diagram-3")),
      col_widths = c(4, 4, 4)
    ),
    card(
      card_header("Comparación de las odds ratios"),
      layout_columns(
        radioButtons(ns("grupo"), "Contrastes",
          choices = c("Variables clínicas" = "clinicas", "Otros contrastes" = "otros", "Categorías inestables" = "extremos"), selected = "clinicas"),
        checkboxGroupInput(ns("modelos"), "Modelos",
          choices = c("Cruda", "Ajustada por edad", "Multivariable"),
          selected = c("Cruda", "Ajustada por edad", "Multivariable")),
        col_widths = c(6, 6)
      ),
      plotOutput(ns("forest"), height = "420px"),
      textOutput(ns("nota_grupo")),
      tags$details(tags$summary("Consultar OR, intervalos, tamaños muestrales y p-valores"),
                   DT::DTOutput(ns("tabla_or"))),
      div(class = "nota-metodologica", strong("Interpretación"),
          p("OR = 1 indica ausencia de asociación en el modelo; OR > 1 indica mayores odds y OR < 1 menores odds. No equivale a una razón de riesgos. Los modelos originales pueden utilizar muestras distintas y la edad es lineal en el ajuste por edad y spline en el multivariable. Los cambios de OR no demuestran causalidad ni confusión por sí solos."))
    ),
    card(
      card_header("Comparación sobre una muestra común"),
      p("Los cuatro ajustes de sensibilidad utilizan los mismos 4.909 registros completos (209 eventos). Se muestran estimaciones puntuales, no intervalos de confianza."),
      tags$details(tags$summary("Consultar los cuatro ajustes sobre casos completos"),
                   DT::DTOutput(ns("tabla_comun")))
    ),
    card(
      card_header("Asociación ajustada de la edad con el ictus"),
      layout_columns(
        checkboxGroupInput(ns("curvas"), "Especificación de la edad",
          choices = c("Edad mediante spline", "Edad lineal"), selected = c("Edad mediante spline", "Edad lineal")),
        sliderInput(ns("rango"), "Rango de edades mostrado", min = 0, max = 82, value = c(18, 82), step = 1),
        col_widths = c(6, 6)
      ),
      checkboxInput(ns("intervalos"), "Mostrar intervalos de confianza puntuales del 95 %", TRUE),
      plotly::plotlyOutput(ns("curva"), height = "440px"),
      p(class = "text-muted", "Referencia: 50 años, incluso cuando queda fuera del rango seleccionado. Escala logarítmica. Los intervalos son de Wald y reflejan incertidumbre de los contrastes, no predicciones individuales."),
      tags$details(tags$summary("Consultar estimaciones para edades seleccionadas"),
                   DT::DTOutput(ns("tabla_edades"))),
      div(class = "nota-metodologica", strong("Limitaciones de la curva"),
          p("La asociación global de la edad es consistente, pero su magnitud en edades jóvenes es sensible a la especificación, al ajuste por situación laboral y a los valores ausentes del BMI. No representa una trayectoria de riesgo futuro."))
    )
  )
}

mod_regresiones_server <- function(id, tablas, metadatos, tema_graficos) {
  moduleServer(id, function(input, output, session) {
    requisitos <- list(
      forest_comparativo = c("Termino", "Etiqueta", "Modelo", "OR", "IC_inferior", "IC_superior"),
      comparacion_regresiones = c("Termino", "N_cruda", "N_edad", "N_multi", "p_cruda_Holm", "p_edad_Holm", "p_multi_Holm"),
      muestra_comun = c("Termino", "Etiqueta", "OR_cruda_comun", "OR_edad_lineal_comun", "OR_edad_spline_comun", "OR_multi_comun"),
      curvas_sensibilidad_edad = c("Edad", "OR", "IC_inferior", "IC_superior", "Modelo")
    )
    for (nombre in names(requisitos)) {
      stopifnot(nombre %in% names(tablas), all(requisitos[[nombre]] %in% names(tablas[[nombre]])))
    }
    orden_modelos <- c("Cruda", "Ajustada por edad", "Multivariable")
    colores_modelos <- c("Cruda" = "#60A5FA", "Ajustada por edad" = "#D6A34A", "Multivariable" = "#EC4899")
    clinicas <- c("glucosa_10", "bmi_5", "hypertensionSí", "heart_diseaseSí")
    extremos <- c("genderOtro", "work_typeNunca ha trabajado", "work_typeInfantil")
    formato_num <- function(x) format(x, big.mark = ".", scientific = FALSE)
    formato_p <- function(p) ifelse(is.na(p), "—", ifelse(p < 0.0001, "< 0,0001", formatC(p, digits = 5, format = "f", decimal.mark = ",")))
    formato_or <- function(x) ifelse(is.na(x), "—", formatC(x, digits = 4, format = "g", decimal.mark = ","))
    output$n <- renderText(formato_num(metadatos$registros_completos))
    output$eventos <- renderText(formato_num(metadatos$eventos_completos))
    output$predictores <- renderText(as.character(nrow(tablas$contrastes_plr)))
    tema <- tema_graficos + theme(legend.position = "bottom", legend.background = element_blank(), legend.key = element_blank())

    seleccion <- reactive({
      req(input$grupo)
      validate(need(length(input$modelos) > 0, "Selecciona al menos un modelo."))
      d <- tablas$forest_comparativo %>% mutate(Modelo = as.character(Modelo), Etiqueta = as.character(Etiqueta))
      d <- switch(input$grupo,
        clinicas = filter(d, Termino %in% clinicas),
        otros = filter(d, !Termino %in% c(clinicas, extremos)),
        extremos = filter(d, Termino %in% extremos))
      d %>% filter(Modelo %in% input$modelos) %>%
        mutate(Modelo = factor(Modelo, levels = orden_modelos),
               Etiqueta = factor(Etiqueta, levels = rev(unique(Etiqueta))))
    })
    output$forest <- renderPlot({
      d <- seleccion()
      validate(need(nrow(d) > 0, "Sin estimaciones disponibles."))
      pos <- position_dodge(width = .65)
      ggplot(d, aes(x = OR, y = Etiqueta, color = Modelo, group = Modelo)) +
        geom_vline(xintercept = 1, linetype = "dashed", color = "#94A3B8") +
        geom_errorbar(aes(xmin = IC_inferior, xmax = IC_superior), orientation = "y", width = .15, linewidth = .8, position = pos) +
        geom_point(size = 3, position = pos) + scale_x_log10() +
        scale_color_manual(values = colores_modelos) +
        labs(x = "Odds ratio (escala logarítmica)", y = NULL, color = "Modelo",
             caption = "Intervalos nominales del 95 % de perfil penalizado. Consultar N y p Holm en la tabla.") + tema
    })
    output$nota_grupo <- renderText({
      if (identical(input$grupo, "extremos")) {
        "Estimaciones inestables: escasez de registros o eventos y solapamiento reducido entre categorías. No deben interpretarse como asociaciones clínicas fiables."
      } else {
        "La edad no se muestra como una única OR en el modelo multivariable porque se representa mediante un spline. Consulta la curva de edad más abajo."
      }
    })
    output$tabla_or <- DT::renderDT({
      d <- seleccion() %>% left_join(tablas$comparacion_regresiones %>%
        select(Termino, N_cruda, N_edad, N_multi, p_cruda_Holm, p_edad_Holm, p_multi_Holm), by = "Termino") %>%
        mutate(N = case_when(Modelo == "Cruda" ~ N_cruda, Modelo == "Ajustada por edad" ~ N_edad, TRUE ~ N_multi),
               p = case_when(Modelo == "Cruda" ~ p_cruda_Holm, Modelo == "Ajustada por edad" ~ p_edad_Holm, TRUE ~ p_multi_Holm)) %>%
        transmute(Variable = as.character(Etiqueta), Modelo = as.character(Modelo), Registros = N,
          OR = formato_or(OR), `IC inferior` = formato_or(IC_inferior), `IC superior` = formato_or(IC_superior), `p Holm` = formato_p(p))
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
    })
    output$tabla_comun <- DT::renderDT({
      d <- tablas$muestra_comun %>% transmute(Variable = Etiqueta, Cruda = OR_cruda_comun,
        `Edad lineal` = OR_edad_lineal_comun, `Edad spline` = OR_edad_spline_comun, Multivariable = OR_multi_comun)
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE)) %>%
        DT::formatRound(c("Cruda", "Edad lineal", "Edad spline", "Multivariable"), digits = 4)
    })

    curvas <- tablas$curvas_sensibilidad_edad %>% mutate(Modelo = as.character(Modelo)) %>% arrange(Modelo, Edad)
    colores_curvas <- c("Edad mediante spline" = "#EC4899", "Edad lineal" = "#60A5FA")
    rellenos_curvas <- c("Edad mediante spline" = "rgba(236,72,153,0.12)", "Edad lineal" = "rgba(96,165,250,0.12)")
    output$curva <- plotly::renderPlotly({
      req(input$rango)
      validate(need(length(input$curvas) > 0, "Selecciona al menos una especificación."))
      d <- curvas %>% filter(Modelo %in% input$curvas, Edad >= input$rango[1], Edad <= input$rango[2])
      validate(need(nrow(d) > 1 && diff(input$rango) > 0, "Amplía el rango para visualizar la curva."))
      g <- plotly::plot_ly()
      for (m in input$curvas) {
        dm <- d %>% filter(Modelo == m) %>% arrange(Edad) %>%
          mutate(Info = paste0(Modelo, "<br>Edad: ", round(Edad, 2), " años<br>OR: ", formato_or(OR),
                        "<br>IC 95 %: ", formato_or(IC_inferior), " – ", formato_or(IC_superior)))
        if (isTRUE(input$intervalos)) {
          g <- plotly::add_ribbons(g, data = dm, x = ~Edad, ymin = ~IC_inferior, ymax = ~IC_superior,
            fillcolor = unname(rellenos_curvas[m]), line = list(color = "transparent"),
            name = paste("IC", m), legendgroup = m, showlegend = FALSE, hoverinfo = "skip", inherit = FALSE)
        }
        g <- plotly::add_lines(g, data = dm, x = ~Edad, y = ~OR, name = m, legendgroup = m,
          line = list(color = unname(colores_curvas[m]), width = 3), hovertext = ~Info, hoverinfo = "text", inherit = FALSE)
      }
      formas <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, yref = "y", y0 = 1, y1 = 1,
                          line = list(color = "#94A3B8", dash = "dash")))
      if (input$rango[1] <= 50 && input$rango[2] >= 50) {
        formas[[2]] <- list(type = "line", xref = "x", x0 = 50, x1 = 50, yref = "paper", y0 = 0, y1 = 1,
                            line = list(color = "#94A3B8", dash = "dot"))
      }
      g <- plotly::layout(g, paper_bgcolor = "#1C2331", plot_bgcolor = "#18202E", font = list(color = "#CBD5E1"),
        xaxis = list(title = "Edad (años)", range = as.numeric(input$rango), gridcolor = "#374151"),
        yaxis = list(title = "OR ajustada (escala logarítmica)", type = "log", gridcolor = "#374151"),
        shapes = formas, legend = list(orientation = "h", x = 0, y = -0.22), margin = list(l = 80, r = 30, t = 20, b = 100))
      plotly::config(g, displaylogo = FALSE, responsive = TRUE)
    })
    output$tabla_edades <- DT::renderDT({
      d <- curvas %>% filter(Edad %in% c(20,30,40,50,60,70,80)) %>%
        select(Edad, Modelo, OR, IC_inferior, IC_superior) %>% arrange(Edad, Modelo) %>%
        mutate(across(c(OR, IC_inferior, IC_superior), formato_or))
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
    })
  })
}

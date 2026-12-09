###########################################################
# STROKE ANALYTICS - Diagnostico y sensibilidad
# Version 0.7. Resultados exportados: sin reajustar modelos.
###########################################################

mod_diagnostico_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    "Diagnóstico",
    h3("Diagnóstico del modelo multivariable"),
    p("Regresión logística penalizada de Firth. Resultados originales de casos completos; no dependen de los filtros de Población."),
    layout_columns(
      value_box(title = "GVIF ajustado máximo", value = textOutput(ns("gvif_max")), showcase = bs_icon("diagram-3")),
      value_box(title = "Coeficientes finitos", value = textOutput(ns("coef_finitos")), showcase = bs_icon("check-circle")),
      value_box(title = "Eventos por parámetro", value = textOutput(ns("epp")), showcase = bs_icon("calculator")),
      col_widths = c(4, 4, 4)
    ),
    card(
      card_header("Multicolinealidad"),
      plotOutput(ns("gvif"), height = "390px"),
      p("GVIF^(1/(2·GL)): medida ajustada al número de grados de libertad. Las referencias √5 y √10 son criterios orientativos, no límites universales."),
      tags$details(tags$summary("Consultar valores de GVIF"), DT::DTOutput(ns("tabla_gvif"))),
      div(class = "nota-metodologica", strong("Interpretación"),
          p("Los GVIF ajustados observados son reducidos según los criterios adoptados. Esto no descarta problemas de escasez de eventos, separación o falta de solapamiento entre categorías."))
    ),
    card(
      card_header("Solapamiento de edades según el tipo de trabajo"),
      plotOutput(ns("solapamiento"), height = "360px"),
      p("Línea fina: mínimo y máximo. Línea gruesa: rango intercuartílico. Punto: mediana. Se muestran los casos completos del modelo principal."),
      tags$details(tags$summary("Consultar tamaños muestrales y eventos por categoría"), DT::DTOutput(ns("tabla_trabajo"))),
      div(class = "nota-metodologica", strong("Interpretación"),
          p("Las categorías Infantil y Nunca ha trabajado tienen rangos de edad muy restringidos y pocos o ningún evento. Compararlas con el sector privado a igual edad puede depender de extrapolaciones del modelo. Las OR extremas no se interpretan como asociaciones clínicas estables."))
    ),
    card(
      card_header("Evaluación de la forma funcional de la edad"),
      DT::DTOutput(ns("tabla_linealidad")),
      p("Los contrastes de los componentes no lineales de la edad utilizan p-valores nominales. Wald y verosimilitud penalizada no coinciden al nivel del 5 %."),
      div(class = "nota-metodologica", strong("Decisión metodológica"),
          p("Se conserva el spline natural de tres grados de libertad como modelo de referencia. El modelo lineal se utiliza como sensibilidad; la evidencia de no linealidad es exploratoria. Consulta la comparación de curvas en Regresiones."))
    ),
    card(
      card_header("Comprobación de las estimaciones"),
      tags$details(tags$summary("Consultar comprobaciones de coeficientes e intervalos"), DT::DTOutput(ns("tabla_convergencia"))),
      p("La finitud de los coeficientes y de los límites de los intervalos es una comprobación numérica, no una prueba suficiente de convergencia ni de validez clínica. Los indicadores de iteración y convergencia se documentan en el informe original."),
      p("Los eventos por parámetro son una descripción de la complejidad; no garantizan la estabilidad de un modelo."))
  )
}

mod_diagnostico_server <- function(id, tablas, metadatos, tema_graficos) {
  moduleServer(id, function(input, output, session) {
    requisitos <- list(
      multicolinealidad = c("Etiqueta", "GL", "GVIF", "GVIF_ajustado", "Interpretacion"),
      solapamiento_trabajo = c("work_type", "N", "Eventos", "Porcentaje_ictus", "Edad_minima", "Edad_Q1", "Edad_mediana", "Edad_Q3", "Edad_maxima"),
      no_linealidad_edad = c("Metodo", "Chi_cuadrado", "GL", "p_valor"),
      convergencia_multivariable = c("Indicador", "Valor")
    )
    for (nombre in names(requisitos)) {
      stopifnot(nombre %in% names(tablas), all(requisitos[[nombre]] %in% names(tablas[[nombre]])))
    }
    gv <- tablas$multicolinealidad
    tr <- tablas$solapamiento_trabajo
    cv <- tablas$convergencia_multivariable
    coef_total <- cv$Valor[match("Coeficientes estimados", cv$Indicador)]
    coef_finitos <- cv$Valor[match("Coeficientes finitos", cv$Indicador)]
    stopifnot(length(coef_total) == 1, is.finite(coef_total), coef_total > 1, is.finite(coef_finitos))
    numero <- function(x, digitos = 2) formatC(x, format = "f", digits = digitos, decimal.mark = ",")
    tema <- tema_graficos + theme(legend.position = "bottom", legend.background = element_blank(), legend.key = element_blank())
    tabla_simple <- function(d) DT::datatable(d, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
    output$gvif_max <- renderText(numero(max(gv$GVIF_ajustado), 3))
    output$coef_finitos <- renderText(paste0(coef_finitos, "/", coef_total))
    output$epp <- renderText(numero(metadatos$eventos_completos / (coef_total - 1)))
    output$gvif <- renderPlot({
      d <- gv %>% mutate(Etiqueta = reorder(Etiqueta, GVIF_ajustado))
      ggplot(d, aes(y = Etiqueta, x = GVIF_ajustado)) +
        geom_vline(xintercept = c(sqrt(5), sqrt(10)), color = c("#D6A34A", "#EC4899"), linetype = "dashed") +
        geom_segment(aes(x = 1, xend = GVIF_ajustado, yend = Etiqueta), color = "#60A5FA", linewidth = 1.1) +
        geom_point(color = "#EC4899", size = 3) +
        geom_text(aes(label = numero(GVIF_ajustado, 3)), hjust = -.25, color = "#F1F5F9", size = 3.5) +
        scale_x_continuous(limits = c(1, max(sqrt(10), max(d$GVIF_ajustado)) + .3), breaks = c(1, 1.5, 2, sqrt(5), 3, sqrt(10)), labels = function(x) numero(x, 2)) +
        labs(x = "GVIF ajustado", y = NULL) + tema + theme(panel.grid.major.y = element_blank())
    })
    output$tabla_gvif <- DT::renderDT({
      tabla_simple(gv %>% transmute(Variable = Etiqueta, GL, GVIF, `GVIF ajustado` = GVIF_ajustado, Interpretación = Interpretacion)) %>%
        DT::formatRound(c("GVIF", "GVIF ajustado"), digits = 3)
    })
    output$solapamiento <- renderPlot({
      d <- tr %>% mutate(Grupo = paste0(work_type, " (", Eventos, "/", N, ")"), Grupo = reorder(Grupo, Edad_mediana))
      ggplot(d, aes(y = Grupo)) +
        geom_segment(aes(x = Edad_minima, xend = Edad_maxima, yend = Grupo), color = "#94A3B8", linewidth = .8) +
        geom_segment(aes(x = Edad_Q1, xend = Edad_Q3, yend = Grupo), color = "#60A5FA", linewidth = 4, lineend = "round") +
        geom_point(aes(x = Edad_mediana), color = "#EC4899", size = 3.5) +
        scale_x_continuous(breaks = seq(0, 80, 10)) +
        labs(x = "Edad (años)", y = NULL, caption = "Entre paréntesis: casos de ictus / registros de la categoría.") + tema
    })
    output$tabla_trabajo <- DT::renderDT({
      tabla_simple(tr %>% transmute(`Tipo de trabajo` = work_type, Registros = N, Ictus = Eventos, `% ictus` = Porcentaje_ictus, Mínimo = Edad_minima, Q1 = Edad_Q1, Mediana = Edad_mediana, Q3 = Edad_Q3, Máximo = Edad_maxima)) %>%
        DT::formatRound(c("% ictus", "Mínimo", "Q1", "Mediana", "Q3", "Máximo"), digits = 2)
    })
    output$tabla_linealidad <- DT::renderDT({
      tabla_simple(tablas$no_linealidad_edad %>% transmute(Método = Metodo, `Chi-cuadrado` = Chi_cuadrado, GL, `p nominal` = numero(p_valor, 5), `p < 0,05` = ifelse(p_valor < .05, "Sí", "No"))) %>%
        DT::formatRound("Chi-cuadrado", digits = 3)
    })
    output$tabla_convergencia <- DT::renderDT(tabla_simple(cv))
  })
}

# Tarjeta adicional dentro de Robustez: no duplica el forest global.
mod_sensibilidad_ui <- function(id) {
  ns <- NS(id)
  card(
    card_header("Sensibilidad de la asociación con la edad"),
    radioButtons(ns("escenario"), "Comparación", choices = c("Todas las edades frente a adultos" = "adultos", "Tratamiento del BMI ausente" = "bmi"), selected = "bmi", inline = TRUE),
    sliderInput(ns("rango"), "Rango de edades mostrado", min = 18, max = 82, value = c(18, 82), step = 1),
    checkboxInput(ns("intervalos"), "Mostrar intervalos de confianza puntuales del 95 %", TRUE),
    plotOutput(ns("curvas"), height = "440px"),
    textOutput(ns("interpretacion")),
    p(class = "text-muted", "OR ajustadas respecto a 50 años. Escala logarítmica. Los IC son nominales (Wald; Rubin para la imputación múltiple). Cambiar el rango mostrado no reajusta los modelos."),
    tags$details(tags$summary("Consultar OR para edades seleccionadas"), DT::DTOutput(ns("tabla_edades")))
  )
}

mod_sensibilidad_server <- function(id, tablas, tema_graficos) {
  moduleServer(id, function(input, output, session) {
    requeridas <- c("Edad", "OR", "IC_inferior", "IC_superior", "Modelo")
    for (nombre in c("curvas_adultos", "curvas_sensibilidad_bmi")) {
      stopifnot(nombre %in% names(tablas), all(requeridas %in% names(tablas[[nombre]])))
    }
    curvas <- reactive({
      req(input$escenario)
      d <- if (input$escenario == "adultos") tablas$curvas_adultos else tablas$curvas_sensibilidad_bmi
      d %>% mutate(Modelo = as.character(Modelo)) %>% arrange(Modelo, Edad)
    })
    colores <- c("Todas las edades" = "#60A5FA", "Solo adultos" = "#EC4899", "Casos completos con BMI" = "#60A5FA", "Casos completos sin BMI" = "#D6A34A", "Muestra total sin BMI" = "#A78BFA", "Imputación múltiple" = "#EC4899")
    output$curvas <- renderPlot({
      req(input$rango)
      d <- curvas() %>% filter(Edad >= input$rango[1], Edad <= input$rango[2])
      validate(need(nrow(d) > 1 && diff(input$rango) > 0, "Selecciona un intervalo de edades más amplio."))
      g <- ggplot(d, aes(x = Edad, y = OR, color = Modelo, group = Modelo))
      if (isTRUE(input$intervalos)) {
        g <- g + geom_ribbon(aes(ymin = IC_inferior, ymax = IC_superior, fill = Modelo), alpha = .10, color = NA, show.legend = FALSE)
      }
      g + geom_hline(yintercept = 1, color = "#94A3B8", linetype = "dashed") +
        geom_line(linewidth = 1.15) + scale_x_continuous(limits = input$rango) + scale_y_log10() +
        scale_color_manual(values = colores) + scale_fill_manual(values = colores) +
        labs(x = "Edad (años)", y = "OR ajustada (escala logarítmica)", color = NULL) +
        tema_graficos + theme(legend.background = element_blank(), legend.key = element_blank()) + guides(color = guide_legend(nrow = 2))
    })
    output$interpretacion <- renderText({
      if (identical(input$escenario, "adultos")) {
        "Las curvas son muy similares en el rango adulto. Excluir menores apenas modifica las estimaciones, pero persiste incertidumbre en edades jóvenes."
      } else {
        "Recuperar los registros con BMI ausente modifica la magnitud de la curva, especialmente en edades jóvenes. Incluir o excluir el BMI sobre la misma muestra produce diferencias menores. La imputación múltiple depende del supuesto MAR."
      }
    })
    output$tabla_edades <- DT::renderDT({
      d <- curvas() %>% filter(Edad %in% c(20, 30, 40, 50, 60, 70, 80)) %>% select(Edad, Modelo, OR) %>% tidyr::pivot_wider(names_from = Modelo, values_from = OR)
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE)) %>% DT::formatRound(setdiff(names(d), "Edad"), digits = 4)
    })
  })
}

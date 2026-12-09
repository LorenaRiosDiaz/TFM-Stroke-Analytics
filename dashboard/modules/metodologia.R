###########################################################
# STROKE ANALYTICS - v0.8
# Módulo de metodología, reproducibilidad y descargas
# No ajusta modelos ni exporta registros individuales.
###########################################################

mod_metodologia_ui <- function(id) {
  ns <- NS(id)
  bslib::nav_panel(
    "Metodología",
    h3("Metodología, reproducibilidad y descargas"),
    p("Documentación del análisis bioestadístico original. Los resultados no dependen de los filtros de Población."),
    bslib::layout_columns(
      bslib::card(
        bslib::card_header("Diseño del estudio"),
        p("Análisis observacional de registros con y sin ictus. La variable resultado representa la presencia de ictus registrado, no la incidencia futura."),
        tags$ul(
          tags$li("Auditoría: valores ausentes, categorías escasas, desequilibrio y valores atípicos mediante IQR."),
          tags$li("Exploración: distribuciones, Pearson, Spearman y V de Cramér."),
          tags$li("Contrastes: Mann–Whitney, Welch, chi-cuadrado o Fisher, tamaños del efecto y corrección de Holm."),
          tags$li("Regresión logística penalizada de Firth: asociaciones crudas, ajustadas por edad y multivariables."),
          tags$li("Edad mediante spline cúbico natural de tres grados de libertad; referencia de 50 años para los contrastes de edad."),
          tags$li("Diagnóstico: convergencia, GVIF ajustado, solapamiento y contrastes de no linealidad."),
          tags$li("Sensibilidad: nueve escenarios multivariables, incluyendo imputación múltiple mediante PMM y combinación por las reglas de Rubin.")
        )
      ),
      bslib::card(
        bslib::card_header("Limitaciones e interpretación"),
        tags$ul(
          tags$li("No se conoce la secuencia temporal de las covariables y el episodio de ictus. No se pueden establecer relaciones causales ni estimar directamente el riesgo futuro."),
          tags$li("Los valores ausentes del BMI se asocian con características observadas. La imputación múltiple depende de supuestos que no pueden verificarse completamente; no se descarta MNAR."),
          tags$li("Las categorías con escasa información y el escaso solapamiento de edades limitan algunas estimaciones."),
          tags$li("Los escenarios de sensibilidad no son estudios independientes. Los intervalos nominales no equivalen a contrastes corregidos por multiplicidad."),
          tags$li("No existe validación externa. Los resultados inferenciales no son una herramienta de diagnóstico clínico."),
          tags$li("El conjunto completo ya se exploró antes de la futura partición predictiva; esta circunstancia limita la independencia de la evaluación posterior.")
        ),
        div(class = "nota-metodologica", strong("Siguiente fase: Machine Learning"),
            p("La partición estratificada, la validación cruzada y el preprocesamiento dentro del entrenamiento se desarrollarán en Python. La significación individual no será un criterio automático de exclusión de predictores."))
      ),
      col_widths = c(6, 6)
    ),
    bslib::card(
      bslib::card_header("Descarga de resultados"),
      p("Selecciona un resultado del análisis original. Se conservan las cifras numéricas sin el redondeo de presentación. No se ofrecen datos individuales ni objetos de modelos."),
      bslib::layout_columns(
        div(
          h5("Tablas estadísticas · CSV"),
          selectInput(ns("tabla"), "Tabla", choices = NULL, width = "100%"),
          textOutput(ns("info_tabla")),
          downloadButton(ns("descargar_tabla"), "Descargar CSV", class = "btn-primary")
        ),
        div(
          h5("Figuras originales · PNG"),
          selectInput(ns("figura"), "Figura", choices = NULL, width = "100%"),
          textOutput(ns("info_figura")),
          uiOutput(ns("boton_figura"))
        ),
        col_widths = c(6, 6)
      )
    ),
    bslib::card(
      bslib::card_header("Reproducibilidad del análisis"),
      textOutput(ns("fecha_exportacion")),
      p("Las versiones y la huella MD5 corresponden al entorno y al archivo utilizados durante la ejecución del R Markdown, no necesariamente a la sesión actual de Shiny."),
      h5("Identificación del dataset"),
      uiOutput(ns("info_dataset")),
      tags$details(
        tags$summary("Consultar las versiones de las librerías"),
        uiOutput(ns("versiones"))
      ),
      hr(),
      selectInput(ns("archivo_repro"), "Documento de reproducibilidad", choices = NULL, width = "100%"),
      uiOutput(ns("boton_repro")),
      textOutput(ns("info_repro"))
    )
  )
}

mod_metodologia_server <- function(id, tablas, metadatos,
                                   dir_figuras = "../results/figures/R",
                                   dir_repro = "../results/reproducibility/R") {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Selecciones explícitas de resultados agregados; nunca datos individuales.
    tablas_destacadas <- c(
      "Contrastes cuantitativos (Mann–Whitney)" = "mann_whitney",
      "Tamaños del efecto cuantitativos" = "tamanos_efecto",
      "Contrastes categóricos" = "contrastes_categoricos",
      "V de Cramér corregida" = "v_cramer",
      "OR multivariables" = "or_multivariables",
      "Contrastes globales de verosimilitud penalizada" = "contrastes_plr",
      "Comparación sobre muestra común" = "muestra_comun",
      "Curva ajustada de edad" = "curva_edad",
      "Multicolinealidad" = "multicolinealidad",
      "OR tras imputación múltiple" = "or_imputacion_multiple",
      "Robustez clínica" = "robustez_clinica",
      "Indicadores de robustez" = "indicadores_robustez"
    )
    tablas_destacadas <- tablas_destacadas[tablas_destacadas %in% names(tablas)]
    # El RDS contiene las 52 tablas agregadas del informe original.
    restantes <- setdiff(names(tablas), unname(tablas_destacadas))
    restantes <- restantes[vapply(tablas[restantes], is.data.frame, logical(1))]
    opciones_tablas <- c(unname(tablas_destacadas), restantes)
    updateSelectInput(session, "tabla", choices = list(
      "Resultados principales" = tablas_destacadas,
      "Otras tablas del análisis" = setNames(restantes, restantes)
    ), selected = if ("robustez_clinica" %in% opciones_tablas) "robustez_clinica" else head(opciones_tablas, 1))

    figuras <- c(
      "Robustez global" = "robustez_global.png",
      "Regresión multivariable" = "forest_multivariable.png",
      "Curva ajustada de edad" = "curva_edad.png",
      "Categorías extremas" = "forest_categorias_extremas.png",
      "Multicolinealidad" = "multicolinealidad.png",
      "Solapamiento de edades y trabajo" = "solapamiento_trabajo.png",
      "Comparación de regresiones" = "forest_comparativo.png",
      "Comparación de categorías extremas" = "forest_comparativo_extremos.png",
      "Comparación de contrastes" = "comparacion_contrastes.png",
      "Sensibilidad a la forma de la edad" = "sensibilidad_edad.png",
      "Regresiones sobre muestra común" = "forest_muestra_comun.png",
      "Sensibilidad en adultos" = "forest_adultos.png",
      "Curvas de edad en adultos" = "curvas_adultos.png",
      "Sensibilidad a categorías raras" = "sensibilidad_categorias.png",
      "Diagnóstico de imputaciones" = "diagnostico_imputaciones.png",
      "Sensibilidad al BMI ausente" = "sensibilidad_bmi.png",
      "Curvas de edad y BMI ausente" = "edad_sensibilidad_bmi.png"
    )
    figuras <- figuras[file.exists(file.path(dir_figuras, figuras))]
    updateSelectInput(session, "figura", choices = figuras)

    repro <- c("Identificación del dataset" = "informacion_dataset.csv",
               "Versiones de las librerías" = "versiones_paquetes.csv",
               "Información de la sesión de R" = "sessionInfo.txt")
    repro <- repro[file.exists(file.path(dir_repro, repro))]
    updateSelectInput(session, "archivo_repro", choices = repro)

    tabla_seleccionada <- reactive({
      req(input$tabla, input$tabla %in% opciones_tablas)
      tablas[[input$tabla]]
    })
    output$info_tabla <- renderText({
      d <- tabla_seleccionada()
      paste(nrow(d), "filas ·", ncol(d), "columnas")
    })
    output$descargar_tabla <- downloadHandler(
      filename = function() { req(input$tabla %in% opciones_tablas); paste0(input$tabla, ".csv") },
      content = function(file) readr::write_csv(tabla_seleccionada(), file, na = ""),
      contentType = "text/csv"
    )
    output$info_figura <- renderText({
      if (!length(figuras)) return("No se encontraron las figuras exportadas. Comprueba results/figures/R.")
      paste(length(figuras), "figuras originales disponibles. Resolución de exportación: 300 dpi.")
    })
    output$boton_figura <- renderUI({
      if (length(figuras)) downloadButton(ns("descargar_figura"), "Descargar PNG", class = "btn-primary")
    })
    output$descargar_figura <- downloadHandler(
      filename = function() { req(input$figura %in% unname(figuras)); input$figura },
      content = function(file) {
        req(input$figura %in% unname(figuras))
        origen <- file.path(dir_figuras, input$figura)
        if (!file.exists(origen) || !file.copy(origen, file, overwrite = TRUE)) stop("No se pudo recuperar la figura original.")
      },
      contentType = "image/png"
    )
    output$fecha_exportacion <- renderText({
      fecha <- metadatos$fecha_exportacion
      if (is.null(fecha)) return("Fecha de exportación no disponible.")
      paste("Fecha de exportación de los resultados:", format(fecha, "%d/%m/%Y %H:%M"))
    })
    leer_repro_csv <- function(nombre) {
      ruta <- file.path(dir_repro, nombre)
      if (!file.exists(ruta)) return(NULL)
      tryCatch(readr::read_csv(ruta, show_col_types = FALSE), error = function(e) NULL)
    }
    output$info_dataset <- renderUI({
      d <- leer_repro_csv("informacion_dataset.csv")
      if (is.null(d) || nrow(d) != 1L || !all(c("Archivo", "Registros", "Columnas", "MD5") %in% names(d)))
        return(p("No se ha podido leer informacion_dataset.csv."))
      tagList(p(strong(d$Archivo[1]), paste("·", d$Registros[1], "registros ·", d$Columnas[1], "columnas originales")),
              p("MD5: ", tags$code(style = "overflow-wrap:anywhere;", as.character(d$MD5[1]))))
    })
    output$versiones <- renderUI({
      d <- leer_repro_csv("versiones_paquetes.csv")
      if (is.null(d) || !all(c("Paquete", "Version") %in% names(d))) return(p("Versiones no disponibles."))
      tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Paquete"), tags$th("Versión"))),
                 tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(tags$td(as.character(d$Paquete[i])), tags$td(as.character(d$Version[i]))))))
    })
    output$info_repro <- renderText({
      if (!length(repro)) return("No se encontraron los documentos. Comprueba results/reproducibility/R.")
      paste(length(repro), "de 3 documentos de reproducibilidad disponibles.")
    })
    output$boton_repro <- renderUI({
      if (length(repro)) downloadButton(ns("descargar_repro"), "Descargar documento", class = "btn-primary")
    })
    output$descargar_repro <- downloadHandler(
      filename = function() { req(input$archivo_repro %in% unname(repro)); input$archivo_repro },
      content = function(file) {
        req(input$archivo_repro %in% unname(repro))
        origen <- file.path(dir_repro, input$archivo_repro)
        if (!file.exists(origen) || !file.copy(origen, file, overwrite = TRUE)) stop("No se pudo recuperar el documento original.")
      }
    )
  })
}

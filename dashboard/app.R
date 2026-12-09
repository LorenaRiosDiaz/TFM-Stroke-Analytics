
###########################################################
# STROKE ANALYTICS
# Trabajo de Fin de Máster
# Lorena Ríos Díaz
#
# Dashboard bioestadístico, Machine Learning y SHAP
# Versión 0.9
###########################################################

# 1. LIBRERÍAS --------------------------------------------

library(shiny)
library(bslib)
library(bsicons)
library(DT)
library(ggplot2)
library(dplyr)
library(scales)


# 2. CARGA DE DATOS ---------------------------------------

ruta_objetos <- "../results/objects/R"

ruta_datos <- file.path(
  ruta_objetos,
  "datos_dashboard.rds"
)

ruta_resultados <- file.path(
  ruta_objetos,
  "resultados_dashboard.rds"
)

stopifnot(
  file.exists(ruta_datos),
  file.exists(ruta_resultados)
)

datos <- readRDS(ruta_datos)

resultados <- readRDS(ruta_resultados)

tablas <- resultados$tablas

metadatos <- resultados$metadatos

stopifnot(
  nrow(datos) == 5110,
  length(tablas) == 52,
  sum(datos$stroke == "Con ictus") == 249,
  "robustez_clinica" %in% names(tablas)
)


# 3. CONFIGURACIÓN VISUAL --------------------------------

tema_stroke <- bs_theme(
  version = 5,
  bootswatch = "darkly",
  bg = "#10141E",
  fg = "#F1F5F9",
  primary = "#EC4899",
  secondary = "#64748B"
)

colores_ictus <- c(
  "Sin ictus" = "#60A5FA",
  "Con ictus" = "#EC4899"
)

tema_graficos <- theme_minimal(
  base_size = 13
) +
  theme(
    plot.background = element_rect(
      fill = "#18202E",
      color = NA
    ),
    panel.background = element_rect(
      fill = "#18202E",
      color = NA
    ),
    panel.grid.major = element_line(
      color = "#374151"
    ),
    panel.grid.minor = element_blank(),
    text = element_text(
      color = "#F1F5F9"
    ),
    axis.text = element_text(
      color = "#CBD5E1"
    ),
    legend.position = "bottom"
  )

# Carga de módulos

source("modules/inicio.R", local = TRUE)
source("modules/calidad.R", local = TRUE)
source("modules/exploracion.R", local = TRUE)
source("modules/bioestadistica.R", local = TRUE)
source("modules/regresiones.R", local = TRUE)
source("modules/diagnostico.R", local = TRUE)
source("modules/metodologia.R", local = TRUE)
source("modules/machine_learning.R", local = TRUE)

# 4. INTERFAZ DE USUARIO ---------------------------------

ui <- page_navbar(
  
  title = tagList(
    bs_icon("activity"),
    span("STROKE"),
    span("ANALYTICS", class = "brand-accent")
  ),
  
  theme = tema_stroke,
  
  navbar_options = bslib::navbar_options(
    bg = "#151B27",
    theme = "dark",
    underline = FALSE
  ),
  
  header = tags$head(
    shiny::includeCSS("www/stroke.css")
  ),
  
  fillable = FALSE,
  
  # PESTAÑA 1: INICIO
  
  mod_inicio_ui("inicio"),
  
  # PESTAÑA 2: POBLACIÓN
  
  nav_panel(
    
    "Población",
    
    layout_sidebar(
      
      sidebar = sidebar(
        
        title = "Filtros de población",
        
        sliderInput(
          "filtro_edad",
          "Rango de edad",
          min = 0,
          max = ceiling(max(datos$age)),
          value = c(
            0,
            ceiling(max(datos$age))
          ),
          step = 1
        ),
        
        selectInput(
          "filtro_sexo",
          "Sexo",
          choices = c(
            "Todos",
            levels(datos$gender)
          ),
          selected = "Todos"
        ),
        
        selectInput(
          "filtro_hipertension",
          "Hipertensión",
          choices = c("Todos", levels(datos$hypertension)),
          selected = "Todos"
        ),

        selectInput(
          "filtro_cardiaca",
          "Enfermedad cardíaca",
          choices = c("Todos", levels(datos$heart_disease)),
          selected = "Todos"
        ),

        selectInput(
          "filtro_tabaquismo",
          "Tabaquismo",
          choices = c("Todos", levels(datos$smoking_status)),
          selected = "Todos"
        ),

        selectInput(
          "filtro_residencia",
          "Tipo de residencia",
          choices = c("Todos", levels(datos$Residence_type)),
          selected = "Todos"
        ),

        selectInput(
          "filtro_ictus",
          "Presencia de ictus",
          choices = c("Todos", levels(datos$stroke)),
          selected = "Todos"
        ),

        actionButton(
          "restablecer",
          "Restablecer filtros",
          icon = icon("refresh")
        ),
        
        hr(),
        
        p(
          "Los filtros afectan únicamente",
          "al análisis descriptivo."
        )
      ),
      
      layout_columns(
        
        value_box(
          title = "Registros seleccionados",
          value = textOutput("kpi_registros"),
          showcase = bs_icon("people")
        ),
        
        value_box(
          title = "Casos de ictus",
          value = textOutput("kpi_ictus"),
          showcase = bs_icon("heart-pulse")
        ),
        
        value_box(
          title = "Proporción de ictus",
          value = textOutput("kpi_porcentaje"),
          showcase = bs_icon("pie-chart")
        ),
        
        col_widths = c(4, 4, 4)
      ),
      
      card(
        
        card_header("Distribución de edad"),
        
        plotOutput(
          "grafico_edad",
          height = "380px"
        )
      ),
      
      card(
        
        card_header("Distribución de la población"),
        
        DTOutput("tabla_poblacion")
      )
    )
  ),
  
  # PESTAÑA: CALIDAD DE DATOS
  
  mod_calidad_ui("calidad"),

  # PESTAÑA: ANÁLISIS EXPLORATORIO
  mod_exploracion_ui("exploracion"),

  # PESTAÑA: BIOESTADÍSTICA
  mod_bioestadistica_ui("bioestadistica"),

  # PESTAÑA: REGRESIONES
  mod_regresiones_ui("regresiones"),

  # PESTAÑA: DIAGNÓSTICO
  mod_diagnostico_ui("diagnostico"),
  
  # PESTAÑA 3: ROBUSTEZ
  
  nav_panel(
    
    "Robustez",
    
    card(
      
      card_header(
        "Análisis global de sensibilidad"
      ),
      
      p(
        "Comparación de los nueve escenarios",
        "multivariables del análisis original."
      ),
      
      p(
        "Los resultados corresponden a los",
        "modelos previamente estimados y",
        "no se modifican con los filtros",
        "de población."
      ),
      
      plotOutput(
        "grafico_robustez",
        height = "700px"
      )
    ),
    
    card(
      
      card_header("Indicadores de robustez"),
      
      DTOutput("tabla_robustez")
    ),

    mod_sensibilidad_ui("sensibilidad")
  ),

  # PESTAÑA: MACHINE LEARNING Y SHAP
  mod_ml_ui("ml"),

  # PESTAÑA: METODOLOGÍA Y DESCARGAS
  mod_metodologia_ui("metodologia")
)


# 5. SERVIDOR --------------------------------------------

server <- function(input, output, session) {

  # Activar módulo de inicio dentro de la sesión Shiny
  mod_inicio_server(
    id = "inicio",
    datos = datos,
    tablas = tablas
  )
  # Activar módulo de calidad de datos
  
  mod_calidad_server(
    id = "calidad",
    datos = datos,
    tablas = tablas,
    tema_graficos = tema_graficos,
    colores_ictus = colores_ictus
  )
    
  # Activar módulo de análisis exploratorio
  mod_exploracion_server(
    id = "exploracion",
    datos = datos,
    colores_ictus = colores_ictus
  )

  # Activar módulo de bioestadística dentro de la sesión Shiny
  mod_bioestadistica_server(
    id = "bioestadistica",
    tablas = tablas,
    tema_graficos = tema_graficos
  )

  # Activar módulo de regresiones dentro de la sesión Shiny
  mod_regresiones_server(
    id = "regresiones",
    tablas = tablas,
    metadatos = metadatos,
    tema_graficos = tema_graficos
  )

  # Activar diagnóstico y sensibilidad dentro de la sesión Shiny
  mod_diagnostico_server(
    id = "diagnostico",
    tablas = tablas,
    metadatos = metadatos,
    tema_graficos = tema_graficos
  )
  mod_sensibilidad_server(
    id = "sensibilidad",
    tablas = tablas,
    tema_graficos = tema_graficos
  )

  # Activar metodología dentro de la sesión Shiny
  mod_metodologia_server(
    id = "metodologia",
    tablas = tablas,
    metadatos = metadatos
  )

  mod_ml_server(id = "ml", tema_graficos = tema_graficos)

  # Filtrado reactivo de la población
  
  datos_filtrados <- reactive({

    req(input$filtro_edad)

    d <- datos %>%
      filter(
        age >= input$filtro_edad[1],
        age <= input$filtro_edad[2]
      )

    filtros <- c(
      filtro_sexo = "gender",
      filtro_hipertension = "hypertension",
      filtro_cardiaca = "heart_disease",
      filtro_tabaquismo = "smoking_status",
      filtro_residencia = "Residence_type",
      filtro_ictus = "stroke"
    )

    for (nombre in names(filtros)) {
      seleccion <- input[[nombre]]
      variable <- filtros[[nombre]]

      if (!is.null(seleccion) && seleccion != "Todos") {
        d <- d %>% filter(.data[[variable]] == seleccion)
      }
    }

    d
  })

  # Restablecer todos los filtros

  observeEvent(input$restablecer, {

    updateSliderInput(
      session,
      "filtro_edad",
      value = c(0, ceiling(max(datos$age)))
    )

    selectores <- c(
      "filtro_sexo",
      "filtro_hipertension",
      "filtro_cardiaca",
      "filtro_tabaquismo",
      "filtro_residencia",
      "filtro_ictus"
    )

    for (selector in selectores) {
      updateSelectInput(session, selector, selected = "Todos")
    }
  })


  # Indicadores dinámicos
  
  output$kpi_registros <- renderText({
    
    format(
      nrow(datos_filtrados()),
      big.mark = "."
    )
  })
  
  
  output$kpi_ictus <- renderText({
    
    sum(
      datos_filtrados()$stroke == "Con ictus"
    )
  })
  
  
  output$kpi_porcentaje <- renderText({
    
    d <- datos_filtrados()
    
    if (nrow(d) == 0) {
      return("Sin datos")
    }
    
    percent(
      mean(d$stroke == "Con ictus"),
      accuracy = 0.01,
      decimal.mark = ","
    )
  })
  
  
  # Histograma de edad
  
  output$grafico_edad <- renderPlot({
    
    d <- datos_filtrados()
    
    validate(
      need(
        nrow(d) > 0,
        "No hay registros para estos filtros."
      )
    )
    
    ggplot(
      d,
      aes(
        x = age,
        fill = stroke
      )
    ) +
      geom_histogram(
        binwidth = 5,
        boundary = 0,
        alpha = 0.8,
        position = "stack"
      ) +
      scale_fill_manual(
        values = colores_ictus,
        drop = FALSE
      ) +
      labs(
        x = "Edad (años)",
        y = "Número de registros",
        fill = "Ictus"
      ) +
      tema_graficos
  })
  
  
  # Tabla descriptiva de la selección
  
  output$tabla_poblacion <- renderDT({
    
    resumen <- datos_filtrados() %>%
      group_by(stroke) %>%
      summarise(
        Registros = n(),
        Edad_media = mean(age),
        Glucosa_media = mean(
          avg_glucose_level
        ),
        BMI_ausente = sum(is.na(bmi)),
        .groups = "drop"
      )
    
    datatable(
      resumen,
      rownames = FALSE,
      options = list(
        dom = "t",
        scrollX = TRUE
      )
    ) %>%
      formatRound(
        c("Edad_media", "Glucosa_media"),
        digits = 2
      )
  })
  
  
  # Forest plot de robustez
  
  output$grafico_robustez <- renderPlot({
    
    d <- tablas$robustez_clinica %>%
      mutate(
        Modelo = factor(
          Modelo,
          levels = rev(
            levels(Modelo)
          )
        )
      )
    
    ggplot(
      d,
      aes(
        x = OR,
        y = Modelo,
        color = Metodo_IC
      )
    ) +
      geom_vline(
        xintercept = 1,
        linetype = "dashed",
        color = "#94A3B8"
      ) +
      geom_errorbar(
        aes(
          xmin = IC_inferior,
          xmax = IC_superior
        ),
        orientation = "y",
        width = 0.15
      ) +
      geom_point(size = 2.8) +
      facet_wrap(
        ~ Etiqueta,
        scales = "free_x",
        ncol = 2
      ) +
      scale_x_log10() +
      scale_color_manual(
        values = c(
          "Wald" = "#60A5FA",
          "Rubin" = "#EC4899"
        )
      ) +
      labs(
        x = "Odds ratio ajustada",
        y = NULL,
        color = "Método del IC",
        caption = "IC nominales del 95 %."
      ) +
      tema_graficos +
      theme(
        strip.text = element_text(
          color = "#F9A8D4",
          face = "bold"
        )
      )
  })
  
  
  # Tabla de robustez global
  
  output$tabla_robustez <- renderDT({
    
    datatable(
      tablas$indicadores_robustez %>%
        select(-Termino),
      rownames = FALSE,
      options = list(
        scrollX = TRUE,
        pageLength = 10
      )
    ) %>%
      formatRound(
        c(
          "OR_principal",
          "OR_minima",
          "OR_maxima",
          "Max_cambio_beta"
        ),
        digits = 4
      )
  })
}


# 6. EJECUCIÓN DE LA APLICACIÓN ---------------------------

shinyApp(
  ui = ui,
  server = server
)

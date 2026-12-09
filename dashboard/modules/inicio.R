
###########################################################
# STROKE ANALYTICS
# Módulo de inicio
# Versión 0.3
###########################################################

# 1. INTERFAZ --------------------------------------------

mod_inicio_ui <- function(id) {
  
  ns <- NS(id)
  
  nav_panel(
    
    "Inicio",
    
    # Cabecera de presentación
    
    div(
      class = "hero-stroke",
      
      div(
        class = "hero-eyebrow",
        "TRABAJO DE FIN DE MÁSTER"
      ),
      
      h1(
        "Comprendiendo el ictus a través de los datos"
      ),
      
      p(
        class = "hero-subtitle",
        "Análisis bioestadístico de los factores asociados",
        "con la presencia de ictus registrado."
      ),
      
      p(
        class = "hero-author",
        "Lorena Ríos Díaz · Máster en Bioestadística",
        "y Bioinformática"
      )
    ),
    
    # Indicadores generales
    
    layout_columns(
      
      value_box(
        title = "Población estudiada",
        value = textOutput(ns("total")),
        showcase = bs_icon("people")
      ),
      
      value_box(
        title = "Casos de ictus",
        value = textOutput(ns("ictus")),
        showcase = bs_icon("heart-pulse")
      ),
      
      value_box(
        title = "Proporción de ictus",
        value = textOutput(ns("proporcion")),
        showcase = bs_icon("pie-chart")
      ),
      
      value_box(
        title = "Registros completos",
        value = textOutput(ns("completos")),
        showcase = bs_icon("database")
      ),
      
      col_widths = c(3, 3, 3, 3)
    ),
    
    layout_columns(
      
      # Gráfico interactivo
      
      card(
        
        card_header(
          "Proporción de ictus por grupo de edad"
        ),
        
        plotly::plotlyOutput(
          ns("grafico_grupos_edad"),
          height = "360px"
        ),
        
        p(
          class = "text-muted",
          "Sitúa el cursor sobre las barras para",
          "consultar los registros y casos de ictus."
        )
      ),
      
      # Hallazgos principales
      
      card(
        
        card_header(
          "Principales hallazgos bioestadísticos"
        ),
        
        div(
          class = "hallazgo-stroke",
          
          h5(
            bs_icon("calendar"),
            "Edad"
          ),
          
          div(
            class = "hallazgo-valor",
            textOutput(ns("p_edad"))
          ),
          
          p(
            "Asociación global ajustada."
          )
        ),
        
        div(
          class = "hallazgo-stroke",
          
          h5(
            bs_icon("heart-pulse"),
            "Hipertensión"
          ),
          
          div(
            class = "hallazgo-valor",
            textOutput(ns("or_hipertension"))
          ),
          
          p("Presencia frente a ausencia.")
        ),
        
        div(
          class = "hallazgo-stroke",
          
          h5(
            bs_icon("droplet"),
            "Nivel medio de glucosa"
          ),
          
          div(
            class = "hallazgo-valor",
            textOutput(ns("or_glucosa"))
          ),
          
          p("Por cada incremento de diez unidades.")
        ),
        
        p(
          class = "text-muted",
          "Regresión multivariable de Firth.",
          "Contrastes globales con corrección de Holm."
        )
      ),
      
      col_widths = c(7, 5)
    ),
    
    div(
      class = "nota-metodologica",
      
      strong("Alcance de la investigación"),
      
      p(
        "Las asociaciones corresponden al ictus",
        "registrado en el conjunto de datos.",
        "No constituyen estimaciones validadas",
        "del riesgo futuro de ictus ni permiten",
        "establecer relaciones causales."
      )
    )
  )
}


# 2. SERVIDOR --------------------------------------------

mod_inicio_server <- function(id, datos, tablas) {
  
  moduleServer(id, function(input, output, session) {
    
    # Función para presentar números
    
    numero <- function(x) {
      
      format(
        x,
        big.mark = ".",
        scientific = FALSE
      )
    }
    
    # Indicadores generales
    
    output$total <- renderText({
      numero(nrow(datos))
    })
    
    output$ictus <- renderText({
      numero(sum(datos$stroke == "Con ictus"))
    })
    
    output$proporcion <- renderText({
      
      scales::percent(
        mean(datos$stroke == "Con ictus"),
        accuracy = 0.01,
        decimal.mark = ","
      )
    })
    
    output$completos <- renderText({
      numero(sum(complete.cases(datos)))
    })
    
    
    # Distribución del ictus por grupo de edad
    
    resumen_edad <- datos %>%
      
      mutate(
        Grupo = cut(
          age,
          breaks = c(
            0, 18, 30, 40, 50,
            60, 70, 80, Inf
          ),
          labels = c(
            "0-17", "18-29", "30-39",
            "40-49", "50-59", "60-69",
            "70-79", "80+"
          ),
          right = FALSE,
          include.lowest = TRUE
        )
      ) %>%
      
      group_by(Grupo) %>%
      
      summarise(
        Registros = n(),
        Eventos = sum(stroke == "Con ictus"),
        Proporcion = Eventos / Registros,
        .groups = "drop"
      ) %>%
      
      mutate(
        Informacion = paste0(
          "Edad: ", Grupo, " años",
          "<br>Registros: ", Registros,
          "<br>Ictus: ", Eventos,
          "<br>Proporción: ",
          scales::percent(
            Proporcion,
            accuracy = 0.01,
            decimal.mark = ","
          )
        )
      )
    
    
    # Gráfico interactivo mediante Plotly
    
    output$grafico_grupos_edad <-
      plotly::renderPlotly({
        
        grafico <- plotly::plot_ly(
          data = resumen_edad,
          x = ~Grupo,
          y = ~Proporcion,
          type = "bar",
          hovertext = ~Informacion,
          hoverinfo = "text",
          textposition = "none",          
          marker = list(
            color = "#EC4899"
          )
        )
        
        grafico <- plotly::layout(
          grafico,
          
          paper_bgcolor = "#1C2331",
          
          plot_bgcolor = "#1C2331",
          
          font = list(
            color = "#CBD5E1"
          ),
          
          xaxis = list(
            title = "Grupo de edad",
            categoryorder = "array",
            categoryarray = levels(
              resumen_edad$Grupo
            ),
            gridcolor = "#374151"
          ),
          
          yaxis = list(
            title = "Proporción de ictus",
            tickformat = ".0%",
            rangemode = "tozero",
            gridcolor = "#374151"
          ),
          
          margin = list(
            l = 65,
            r = 20,
            b = 60,
            t = 20
          )
        )
        
        plotly::config(
          grafico,
          displaylogo = FALSE,
          responsive = TRUE
        )
      })
    
    
    # Recuperar OR del modelo multivariable
    
    recuperar_or <- function(termino) {
      
      valor <- tablas$or_multivariables %>%
        filter(Termino == termino) %>%
        pull(OR)
      
      if (length(valor) != 1) {
        return("No disponible")
      }
      
      paste(
        "OR",
        formatC(
          valor,
          format = "f",
          digits = 3,
          decimal.mark = ","
        )
      )
    }
    
    
    output$or_hipertension <- renderText({
      
      recuperar_or("hypertensionSí")
    })
    
    
    output$or_glucosa <- renderText({
      
      recuperar_or("glucosa_10")
    })
    
    
    # Significación global de la edad
    
    output$p_edad <- renderText({
      
      valor <- tablas$contrastes_plr %>%
        filter(
          grepl("edad_10", Variable, fixed = TRUE)
        ) %>%
        pull(p_ajustado)
      
      if (length(valor) != 1) {
        return("No disponible")
      }
      
      if (valor < 0.0001) {
        return("p Holm < 0,0001")
      }
      
      paste(
        "p Holm =",
        formatC(
          valor,
          digits = 4,
          format = "f",
          decimal.mark = ","
        )
      )
    })
    
  })
}

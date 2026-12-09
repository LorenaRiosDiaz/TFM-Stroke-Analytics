
###########################################################
# STROKE ANALYTICS
# Módulo de calidad de datos
###########################################################


# 1. INTERFAZ --------------------------------------------

mod_calidad_ui <- function(id) {
  
  ns <- NS(id)
  
  nav_panel(
    
    "Calidad de datos",
    
    h3("Auditoría y calidad de los datos"),
    
    p(
      "Resultados correspondientes al conjunto",
      "de datos original, sin filtros de población."
    ),
    
    layout_columns(
      
      value_box(
        title = "Registros originales",
        value = textOutput(ns("total")),
        showcase = bs_icon("database")
      ),
      
      value_box(
        title = "Registros completos",
        value = textOutput(ns("completos")),
        showcase = bs_icon("check-circle")
      ),
      
      value_box(
        title = "BMI ausente",
        value = textOutput(ns("ausentes")),
        showcase = bs_icon("exclamation-triangle")
      ),
      
      value_box(
        title = "Tabaquismo desconocido",
        value = textOutput(ns("desconocido")),
        showcase = bs_icon("question-circle")
      ),
      
      col_widths = c(3, 3, 3, 3)
    ),
    
    layout_columns(
      
      card(
        
        card_header("Desequilibrio de clases"),
        
        plotOutput(
          ns("grafico_clases"),
          height = "320px"
        )
      ),
      
      card(
        
        card_header(
          "BMI ausente según presencia de ictus"
        ),
        
        plotOutput(
          ns("grafico_ausentes"),
          height = "320px"
        )
      ),
      
      col_widths = c(6, 6)
    ),
    card(
      
      card_header(
        "Detección de valores atípicos"
      ),
      
      DTOutput(ns("tabla_outliers")),
      
      p(
        "Los valores atípicos se identifican mediante",
        "el criterio del rango intercuartílico.",
        "No constituyen necesariamente errores",
        "ni valores clínicamente anormales."
      )
    ),
    
    card(
      
      card_header("Consideraciones metodológicas"),
      
      tags$ul(
        
        tags$li(
          "La variable resultado presenta",
          "un importante desequilibrio de clases."
        ),
        
        tags$li(
          "Los valores ausentes del BMI no se",
          "distribuyen homogéneamente entre grupos."
        ),
        
        tags$li(
          "La categoría Desconocido del tabaquismo",
          "se conserva como categoría diferenciada."
        ),
        
        tags$li(
          "Los valores atípicos no se eliminan",
          "automáticamente."
        ),
        
        tags$li(
          "En Machine Learning, el preprocesamiento",
          "deberá ajustarse exclusivamente con",
          "los datos de entrenamiento."
        )
      )
    )
  )
}


# 2. SERVIDOR --------------------------------------------

mod_calidad_server <- function(
    id,
    datos,
    tablas,
    tema_graficos,
    colores_ictus
) {
  
  moduleServer(id, function(input, output, session) {
    
    # Indicadores generales
    
    output$total <- renderText({
      
      format(nrow(datos), big.mark = ".")
    })
    
    output$completos <- renderText({
      
      format(
        sum(complete.cases(datos)),
        big.mark = "."
      )
    })
    
    output$ausentes <- renderText({
      
      format(
        sum(is.na(datos$bmi)),
        big.mark = "."
      )
    })
    
    output$desconocido <- renderText({
      
      format(
        sum(
          datos$smoking_status == "Desconocido",
          na.rm = TRUE
        ),
        big.mark = "."
      )
    })
    
    
    # Distribución de las clases
    
    output$grafico_clases <- renderPlot({
      
      resumen <- datos %>%
        count(stroke, name = "Registros") %>%
        mutate(
          Proporcion = Registros / sum(Registros),
          Etiqueta = paste0(
            format(Registros, big.mark = "."),
            " (",
            scales::percent(
              Proporcion,
              accuracy = 0.01,
              decimal.mark = ","
            ),
            ")"
          )
        )
      
      ggplot(
        resumen,
        aes(
          x = stroke,
          y = Proporcion,
          fill = stroke
        )
      ) +
        
        geom_col(width = 0.55) +
        
        geom_text(
          aes(label = Etiqueta),
          vjust = -0.5,
          color = "#F1F5F9",
          size = 4
        ) +
        
        scale_fill_manual(
          values = colores_ictus
        ) +
        
        scale_y_continuous(
          labels = scales::label_percent(
            decimal.mark = ","
          ),
          limits = c(0, 1.12)
        ) +
        
        labs(
          x = NULL,
          y = "Proporción de registros"
        ) +
        
        tema_graficos +
        
        theme(
          legend.position = "none"
        )
    })
    
    
    # BMI ausente por grupo
    
    output$grafico_ausentes <- renderPlot({
      
      resumen <- datos %>%
        group_by(stroke) %>%
        summarise(
          Registros = n(),
          Ausentes = sum(is.na(bmi)),
          Proporcion = mean(is.na(bmi)),
          .groups = "drop"
        )
      
      ggplot(
        resumen,
        aes(
          x = stroke,
          y = Proporcion,
          fill = stroke
        )
      ) +
        
        geom_col(width = 0.55) +
        
        geom_text(
          aes(
            label = scales::percent(
              Proporcion,
              accuracy = 0.01,
              decimal.mark = ","
            )
          ),
          vjust = -0.5,
          color = "#F1F5F9",
          size = 4.5
        ) +
        
        scale_fill_manual(
          values = colores_ictus
        ) +
        
        scale_y_continuous(
          labels = scales::label_percent(
            decimal.mark = ","
          ),
          expand = expansion(mult = c(0, 0.2))
        ) +
        
        labs(
          x = NULL,
          y = "Proporción de BMI ausentes"
        ) +
        
        tema_graficos +
        
        theme(
          legend.position = "none"
        )
    })

    # Valores atípicos según IQR
    
    output$tabla_outliers <- renderDT({
      
      variables <- c(
        "age",
        "avg_glucose_level",
        "bmi"
      )
      
      etiquetas <- c(
        age = "Edad",
        avg_glucose_level = "Glucosa",
        bmi = "BMI"
      )
      
      resumen <- purrr::map_dfr(
        variables,
        function(variable) {
          
          x <- datos[[variable]]
          
          x <- x[is.finite(x)]
          
          q1 <- unname(
            quantile(x, 0.25)
          )
          
          q3 <- unname(
            quantile(x, 0.75)
          )
          
          iqr <- q3 - q1
          
          inferior <- q1 - 1.5 * iqr
          
          superior <- q3 + 1.5 * iqr
          
          n_outliers <- sum(
            x < inferior |
              x > superior
          )
          
          tibble::tibble(
            Variable = etiquetas[[variable]],
            Disponibles = length(x),
            Limite_inferior = inferior,
            Limite_superior = superior,
            Atipicos = n_outliers,
            Proporcion = n_outliers / length(x)
          )
        }
      )
      
      DT::datatable(
        resumen,
        rownames = FALSE,
        options = list(
          dom = "t",
          scrollX = TRUE
        )
      ) %>%
        DT::formatRound(
          c(
            "Limite_inferior",
            "Limite_superior"
          ),
          digits = 2
        ) %>%
        DT::formatPercentage(
          "Proporcion",
          digits = 2
        )
    })
    
  })
}

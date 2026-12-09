###########################################################
# STROKE ANALYTICS — Machine Learning e interpretabilidad
# Lee exclusivamente resultados agregados ya exportados.
# No ajusta modelos ni realiza predicciones individuales.
###########################################################

mod_ml_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    "Machine Learning",
    card(
      card_header("Clasificación del ictus registrado"),
      p("Evaluación experimental sobre el mismo dataset. No es una herramienta diagnóstica ni una estimación del riesgo futuro."),
      p("Los resultados son fijos y no dependen de los filtros de población."),
      uiOutput(ns("estado"))
    ),
    navset_card_tab(
      nav_panel(
        "Comparación y selección",
        selectInput(ns("comparacion"), "Configuraciones", c(
          "10 modelos iniciales" = "inicial",
          "24 configuraciones optimizadas" = "optimizada"
        )),
        plotOutput(ns("ranking"), height = "520px"),
        p("Average Precision media de cinco folds; barras de error: ±1 desviación estándar descriptiva (no IC). La búsqueda reutilizó los folds; las métricas internas pueden ser optimistas."),
        DTOutput(ns("tabla_ranking"))
      ),
      nav_panel(
        "Evaluación final",
        layout_columns(
          value_box(title = "ROC-AUC · holdout", value = textOutput(ns("auc"))),
          value_box(title = "Average Precision · holdout", value = textOutput(ns("ap"))),
          value_box(title = "Sensibilidad · holdout", value = textOutput(ns("sens"))),
          value_box(title = "Precisión · holdout", value = textOutput(ns("prec"))),
          col_widths = c(3,3,3,3)
        ),
        p(textOutput(ns("detalle_final"), inline = TRUE)),
        layout_columns(
          card(card_header("Matriz de confusión · umbral congelado"),
               plotOutput(ns("confusion"), height = "340px")),
          card(card_header("Validación interna frente a holdout"),
               plotOutput(ns("comparacion_test"), height = "340px")),
          col_widths = c(6,6)
        ),
        card(card_header("Métricas e IC nominales del 95 %"),
             p("Bootstrap estratificado de 2.000 réplicas; incertidumbre condicional al modelo fijo y a los tamaños de las clases."),
             DTOutput(ns("intervalos"))),
        card(card_header("Calibración en el holdout"),
             plotOutput(ns("calibracion"), height = "400px"),
             textOutput(ns("brier")),
             p("Diez grupos por cuantiles. La estrategia de calibración se fijó antes de evaluar el holdout."))
      ),
      nav_panel(
        "Interpretabilidad SHAP",
        p("TreeSHAP exacto sobre el margen original de XGBoost (log-odds), antes de la calibración. Las contribuciones One-Hot se suman por variable original antes de calcular la media absoluta."),
        selectInput(ns("escala_shap"), "Escala del gráfico", c("Importancia relativa (%)"="relativa", "Media de |SHAP agrupado|"="absoluta")),
        plotOutput(ns("shap_global"), height = "440px"),
        DTOutput(ns("tabla_shap")),
        p(textOutput(ns("control_shap"), inline = TRUE)),
        card(card_header("Comparación con bioestadística"),
             p("Edad, glucosa e hipertensión mostraron asociaciones ajustadas significativas en R. SHAP cuantifica contribuciones al modelo, no significación estadística, efectos causales ni riesgo individual."),
             p("El BMI puede aportar información predictiva no lineal o contextual, aunque su asociación ajustada no sea significativa. No se demuestra aquí el mecanismo de esa contribución.")),
        tags$details(tags$summary("Importancia de las 21 columnas transformadas"),
                     DTOutput(ns("shap_columnas")))
      ),
      nav_panel(
        "Descargas ML",
        p("Únicamente tablas agregadas. No se publican identificadores, predicciones por registro, casos individuales ni el modelo entrenado."),
        selectInput(ns("archivo"), "Tabla", choices = NULL),
        downloadButton(ns("descarga"), "Descargar CSV original")
      )
    )
  )
}

mod_ml_server <- function(id, tema_graficos, ruta_tablas = "../results/tables/ML") {
  moduleServer(id, function(input, output, session) {
    archivos <- c(
      inicial = "comparacion_modelos_iniciales_cv.csv",
      optimizada = "optimizacion_resumen_cv.csv",
      final = "final_resumen_test.csv",
      intervalos = "final_intervalos_test.csv",
      oof = "final_comparacion_oof_test.csv",
      calibracion = "final_calibracion_curva.csv",
      shap = "shap_importancia_global.csv",
      columnas = "shap_importancia_columnas.csv",
      control = "shap_comprobaciones.csv"
    )
    rutas <- setNames(file.path(ruta_tablas, unname(archivos)), names(archivos))
    faltantes <- archivos[!file.exists(rutas)]
    tablas_ml <- lapply(rutas, function(ruta) {
      if (!file.exists(ruta)) return(NULL)
      read.csv(ruta, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    })
    obtener <- function(clave) {
      validate(need(!is.null(tablas_ml[[clave]]), paste("Falta el CSV:", archivos[[clave]])))
      tablas_ml[[clave]]
    }
    definitivo <- function() {
      d <- obtener("final")
      d <- d[d$Escenario == "Modelo definitivo", , drop = FALSE]
      validate(need(nrow(d) == 1, "No se encuentra una única fila del modelo definitivo."))
      d
    }
    fmt <- function(x, digits = 4) formatC(x, format = "f", digits = digits, decimal.mark = ",")
    pct <- function(x) paste0(fmt(100*x, 2), " %")
    tabla_dt <- function(d, columnas = names(d), digits = 4) {
      d <- d[, columnas, drop = FALSE]
      t <- DT::datatable(d, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10, dom = "tip"))
      numericas <- names(d)[vapply(d, is.numeric, logical(1))]
      if (length(numericas)) t <- DT::formatRound(t, numericas, digits = digits)
      t
    }
    output$estado <- renderUI({
      if (length(faltantes)) return(tags$p(class = "text-warning", paste("Faltan resultados ML:", paste(faltantes, collapse = ", "))))
      tags$p(class = "text-success", "Resultados agregados ML y SHAP disponibles.")
    })
    disponibles <- archivos[file.exists(rutas)]
    updateSelectInput(session, "archivo", choices = setNames(names(disponibles), unname(disponibles)))
    output$descarga <- downloadHandler(
      filename = function() { req(input$archivo %in% names(disponibles)); unname(archivos[[input$archivo]]) },
      content = function(file) {
        req(input$archivo %in% names(disponibles))
        stopifnot(file.copy(rutas[[input$archivo]], file, overwrite = TRUE))
      }, contentType = "text/csv"
    )
    ranking <- reactive({
      req(input$comparacion)
      d <- obtener(input$comparacion)
      d$Etiqueta <- if (input$comparacion == "optimizada") d$Candidato else d$Modelo
      d[order(-d$AP_media, d$Etiqueta), , drop = FALSE]
    })
    output$ranking <- renderPlot({
      d <- ranking()
      # En la vista optimizada se muestran las 12 primeras; tabla completa debajo.
      d <- head(d, 12)
      d$Etiqueta <- factor(d$Etiqueta, levels = rev(d$Etiqueta))
      d$Seleccion <- ifelse(as.character(d$Etiqueta) %in% c("XGBoost convencional", "XGBoost convencional | A00"), "Seleccionado", "Otros")
      ggplot(d, aes(x = AP_media, y = Etiqueta, fill = Seleccion)) +
        geom_col(width = .68) +
        geom_errorbar(aes(xmin = pmax(0, AP_media-AP_DE), xmax = AP_media+AP_DE), orientation = "y", width = .20, colour = "#E2E8F0") +
        scale_fill_manual(values = c(Seleccionado = "#EC4899", Otros = "#60A5FA")) +
        labs(x = "Average Precision media", y = NULL, fill = NULL,
             subtitle = paste("Configuraciones mostradas:", nrow(d))) + tema_graficos
    })
    output$tabla_ranking <- DT::renderDT({
      tabla_dt(ranking(), c("Etiqueta", "AP_media", "AP_DE", "ROC_AUC_media", "Brier_media", "Sensibilidad_media", "Especificidad_media", "Precision_media", "F1_media"))
    })
    output$auc <- renderText(fmt(definitivo()$ROC_AUC))
    output$ap <- renderText(fmt(definitivo()$AP))
    output$sens <- renderText(pct(definitivo()$Sensibilidad))
    output$prec <- renderText(pct(definitivo()$Precision))
    output$detalle_final <- renderText({
      d <- definitivo()
      paste0("XGBoost convencional A00 · Calibración sigmoide · Umbral ", fmt(d$Umbral, 6),
             " · ", sum(d$TN,d$FP,d$FN,d$TP), " registros · ", sum(d$FN,d$TP), " casos de ictus.")
    })
    output$confusion <- renderPlot({
      d <- definitivo()
      m <- data.frame(Real = factor(c("Sin ictus","Sin ictus","Con ictus","Con ictus"), levels=c("Con ictus","Sin ictus")),
                      Predicho = factor(c("Sin ictus","Con ictus","Sin ictus","Con ictus"), levels=c("Sin ictus","Con ictus")),
                      N = as.numeric(unlist(d[c("TN","FP","FN","TP")])),
                      Tipo = c("VN","FP","FN","VP"))
      ggplot(m, aes(Predicho, Real, fill = Tipo)) +
        geom_tile(colour="#18202E", linewidth=2) +
        geom_text(aes(label = paste0(Tipo,"\n",N)), color="white", size=5) +
        scale_fill_manual(values = c(VN="#315C87", FP="#475569", FN="#A34F5F", VP="#276E57")) +
        labs(x="Predicción", y="Clase observada") + tema_graficos + theme(legend.position="none", panel.grid=element_blank())
    })
    output$comparacion_test <- renderPlot({
      d <- obtener("oof")
      d <- d[d$Metrica %in% c("AP","ROC_AUC","Sensibilidad","Especificidad","Balanced_accuracy","Precision"), , drop=FALSE]
      etiquetas <- c(AP="AP",ROC_AUC="ROC-AUC",Sensibilidad="Sensibilidad",Especificidad="Especificidad",Balanced_accuracy="Balanced acc.",Precision="Precisión")
      m <- rbind(data.frame(Metrica=unname(etiquetas[d$Metrica]), Valor=d$OOF_seleccion, Conjunto="OOF"),
                 data.frame(Metrica=unname(etiquetas[d$Metrica]), Valor=d$Holdout, Conjunto="Holdout"))
      ggplot(m, aes(Valor, Metrica, fill=Conjunto)) + geom_col(position="dodge",width=.7) +
        scale_x_continuous(limits=c(0,1), labels=scales::label_percent()) +
        scale_fill_manual(values=c(OOF="#60A5FA",Holdout="#EC4899")) +
        labs(x="Métrica",y=NULL,fill=NULL) + tema_graficos
    })
    output$intervalos <- DT::renderDT(tabla_dt(obtener("intervalos")))
    output$calibracion <- renderPlot({
      d <- obtener("calibracion")
      ggplot(d, aes(Prob_media, Frecuencia_observada, color=Estrategia)) +
        geom_abline(intercept=0,slope=1,linetype="dashed",color="#94A3B8") +
        geom_line(aes(group=Estrategia),linewidth=.8) + geom_point(size=2.6) +
        scale_x_continuous(labels=scales::label_percent()) + scale_y_continuous(labels=scales::label_percent()) +
        scale_color_manual(values=c(Original="#60A5FA",Sigmoide="#EC4899")) +
        labs(x="Probabilidad media predicha",y="Frecuencia observada",color=NULL) + tema_graficos
    })
    output$brier <- renderText({
      d <- obtener("final")
      o <- d$Brier[d$Escenario=="Original 0,5"]
      f <- definitivo()$Brier
      paste0("Brier holdout: original = ",fmt(o,6),"; calibrado = ",fmt(f,6),". Menor es mejor.")
    })
    output$shap_global <- renderPlot({
      d <- obtener("shap")
      d$Etiqueta <- factor(d$Etiqueta,levels=rev(d$Etiqueta[order(-d$SHAP_abs_media)]))
      relativa <- identical(input$escala_shap,"relativa")
      d$Valor <- if (relativa) d$Porcentaje_importancia else d$SHAP_abs_media
      ggplot(d,aes(Valor,Etiqueta)) + geom_col(fill="#EC4899",width=.7) +
        labs(x=if(relativa) "Importancia relativa (%)" else "Media de |SHAP agrupado| (log-odds)",y=NULL) + tema_graficos
    })
    output$tabla_shap <- DT::renderDT(tabla_dt(obtener("shap"),c("Etiqueta","SHAP_abs_media","SHAP_media","Porcentaje_importancia")))
    output$shap_columnas <- DT::renderDT(tabla_dt(obtener("columnas")))
    output$control_shap <- renderText({
      d <- obtener("control")
      paste0("Control de aditividad: ",d$N," registros, ",d$Columnas_transformadas," columnas, ",d$Variables_originales,
             " variables; error máximo = ",format(d$Error_max_margen, scientific=TRUE,digits=4),
             ". Predicciones verificadas: ", ifelse(tolower(as.character(d$Predicciones_verificadas))=="true","sí","no"),".")
    })
  })
}

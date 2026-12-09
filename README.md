# Stroke Analytics — TFM

**Análisis bioestadístico y clasificación del ictus mediante técnicas de aprendizaje automático e interpretabilidad de modelos**

Lorena Ríos Díaz · Máster en Bioestadística y Bioinformática.

Versión de código para el cierre del estudio principal (sin recuperación funcional). La aplicación es un instrumento académico de visualización, no un sistema clínico validado.

## Objetivo y alcance

Análisis observacional de 5.110 registros, con 249 casos de ictus registrado. Se estudian asociaciones mediante R y clasificación mediante Python, con interpretabilidad TreeSHAP. No se estima el riesgo futuro ni se establece causalidad. Se reserva una partición de prueba estratificada de 1.022 registros (50 positivos). El modelo final XGBoost calibrado obtiene ROC-AUC 0,8339, AP 0,2730, sensibilidad 82 %, especificidad 74,18 % y precisión 14,04 % en esa prueba. No se dispone de validación externa. Los resultados son experimentales.

## Estructura local

```text
TFM_Stroke/
├── data/raw/stroke.csv
├── data/processed/
├── python/                      # notebooks 01–11 y módulos Python
├── R/01_analisis_estadistico.Rmd
├── dashboard/                   # app.R, modules/, www/
├── results/                     # tables/, figures/, objects/, reproducibility/
├── memoria/                     # documento académico local
├── requirements.txt
├── reproducir_python_tfm.py   # ejecutor secuencial de notebooks
├── renv.lock                    # restauración comprobada
├── DATA_SOURCES.md
└── README.md
```

La estructura local completa no equivale al contenido de un repositorio público. Consultar `DATA_SOURCES.md` antes de obtener o compartir datos y derivados. Los archivos excluidos por `.gitignore` se conservan localmente.

## Instalación en otro equipo

Usar una copia independiente, nunca el proyecto científico original, para ensayar la instalación. Entorno original: Windows 11 x64, Python 3.14.5, R 4.6.1. Se recomienda disponer de PyCharm o un entorno Jupyter compatible y RStudio con Pandoc para generar el informe R Markdown. La restauración en otros sistemas no ha sido comprobada.

### Python (PowerShell, desde la raíz)

```powershell
py -3.14 -m venv python\.venv
& .\python\.venv\Scripts\python.exe -m pip install -r requirements.txt
& .\python\.venv\Scripts\python.exe -m pip check
```

Comprobar que la versión de Python es 3.14.5. Seleccionar `python/.venv` como intérprete y kernel. `requirements.txt` fija las dependencias directas conocidas; el inventario `requirements_entorno.txt` conserva las 52 versiones originales para referencia local. La instalación en un entorno virtual independiente y `pip check` se han comprobado en Windows 11. Se incluyen además las versiones de nbclient y nbformat empleadas para la ejecución automatizada. Si se usa Jupyter fuera de PyCharm, instalar el frontend compatible de forma separada y documentar sus versiones. El cálculo TreeSHAP del proyecto utiliza XGBoost nativo; no necesita instalar `shap`.

### R

Usar R 4.6.1. En la copia de prueba, desde la raíz, con el `renv.lock` incluido, generado en el equipo original:

```r
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv", repos = "https://cloud.r-project.org")
}
renv::restore(project = getwd(), prompt = TRUE)
renv::load(project = getwd())
renv::status()
```

Si renv solicita activar el proyecto, seleccionar la opción de biblioteca propia (opción 1). Si RStudio reinicia la sesión, verificar el directorio de trabajo y repetir `renv::restore()` en la copia de prueba. El lockfile actualizado incorpora renv 1.3.1 sin modificar los 181 registros previos.

No ejecutar `restore()` en el proyecto original. Verificar los paquetes cargados y sus versiones antes del análisis. La restauración puede requerir herramientas de compilación y dependencias del sistema según el equipo. Si no existe un lockfile verificado, consultar los inventarios originales y generar uno con `documentar_entorno_R.R`; no sustituir paquetes por versiones más recientes sin documentarlo.

## Reproducción del análisis

1. Obtener la copia autorizada del CSV y colocarla en `data/raw/stroke.csv`. Verificar su huella MD5 según `DATA_SOURCES.md`.
2. En la carpeta `python`, ejecutar `01_auditoria_datos.ipynb`, `02_analisis_exploratorio.ipynb` y `03_particion_datos.ipynb` en ese orden, con el kernel del proyecto. Mantener el directorio de trabajo en `python` para las rutas relativas de los notebooks iniciales. No cambiar el reparto original ni la semilla.
3. En RStudio, abrir `R/01_analisis_estadistico.Rmd` y usar Knit; alternativamente, desde la raíz: `rmarkdown::render("R/01_analisis_estadistico.Rmd", knit_root_dir = normalizePath("R"))`. Se generan las tablas, figuras y objetos del análisis estadístico.
4. Continuar con los notebooks `04_preprocesamiento` a `11_interpretabilidad_shap`, en orden numérico. Conservar los archivos de configuración y particiones. La selección de hiperparámetros, calibración y umbral se limita a entrenamiento; el conjunto de prueba no se usa para seleccionarlos. No reajustar el modelo en función de las métricas de prueba. En una copia regenerada pueden cambiar las huellas de objetos serializados incluso cuando las predicciones coinciden numéricamente.
5. Ejecutar el panel desde la raíz en RStudio: `shiny::runApp("dashboard")`. El panel consume las exportaciones previas; no reentrena modelos. Debe disponer de los RDS de R y las tablas agregadas de ML. Los filtros de población no alteran las métricas del modelo.

### Ejecución automatizada de Python

El ejecutor comprobado está diseñado para una copia local denominada `TFM-Stroke-Prueba`, con un entorno `python/.venv` propio. Desde su raíz, tras obtener los datos autorizados e instalar `requirements.txt`:

```powershell
& .\python\.venv\Scripts\python.exe .\reproducir_python_tfm.py
```

El script verifica el MD5 del CSV y ejecuta los once notebooks en orden con un kernel temporal asociado al intérprete indicado. Conserva los notebooks fuente y escribe copias ejecutadas e informes bajo `results/reproducibility/prueba_python/`. Se detiene ante un error. No subir esas salidas a GitHub: pueden contener registros individuales. Para continuar, ejecutar el R Markdown y el panel según las instrucciones anteriores.

## Verificación

En la copia local completa, o en una copia de prueba tras regenerar los resultados, ejecutar con su propio intérprete:

```powershell
& .\python\.venv\Scripts\python.exe .\auditar_entrega_tfm_v02.py --raiz .
```

La auditoría original, tras limpiar rutas locales y usar el intérprete correcto, superó 104/104 comprobaciones estáticas. No sustituye una ejecución integral desde otra ubicación ni una evaluación de privacidad. Comparar tamaños, particiones, métricas y valores SHAP con los resultados de la memoria. Conservar los resultados originales sin cambios.

### Evidencia de reproducibilidad

En una copia independiente descargada del repositorio y ejecutada en el mismo ordenador Windows 11:

- Python 3.14.5: 11/11 notebooks ejecutados sin errores, 149,10 segundos acumulados. Los CSV `final_resumen_test.csv` y `shap_importancia_global.csv` coincidieron byte a byte con los originales.
- R 4.6.1: restauración de dependencias y regeneración del informe bioestadístico. Las 71 tablas HTML coincidieron en su contenido mostrado con el informe original; el inventario del informe registra 52 tablas exportadas, 17 figuras y 3 objetos RDS. No se compararon todos los objetos a precisión completa.
- Stroke Analytics: arranque y visualización de los resultados de R, evaluación final y TreeSHAP desde la copia de prueba.
- MD5 del conjunto de datos: `3f25a4c2f2963d969e1a156c08968577`.

Estas pruebas acreditan la reproducibilidad de los resultados comprobados en una nueva ubicación y entorno de instalación en el mismo ordenador, no la validación externa clínica ni la portabilidad a todos los sistemas operativos.

## Publicación y acceso

Antes de publicar el repositorio, revisar su contenido y las salidas de los notebooks; estas pueden contener registros individuales, rutas o detalles del entorno. No añadir todo el directorio sin inspección. No publicar datos, objetos, predicciones individuales ni el informe de auditoría local sin autorización. Una copia de código con salidas vacías y documentación puede ser adecuada para el repositorio, mientras que los archivos completos permanecen en la copia académica autorizada. El enlace de entrega y las condiciones de acceso se incorporarán a la memoria tras verificarlos.

Estado: estudio principal reproducido en una copia independiente. Pendientes: verificación definitiva de fuente/licencia y acceso del tribunal al repositorio.

## Contenido de esta copia de código

Esta copia contiene código, documentación y dependencias, sin datos ni objetos serializados ni salidas incrustadas en los notebooks. No sustituye a la copia local completa. Para reproducir los resultados y ejecutar Stroke Analytics, primero debe obtenerse el conjunto de datos autorizado y ejecutar el flujo descrito. La auditoría 104/104 se realizó en la copia completa, no en esta copia inicial de código. La restauración del entorno se ha comprobado en la copia de prueba.

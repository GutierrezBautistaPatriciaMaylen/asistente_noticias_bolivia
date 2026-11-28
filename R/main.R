# Título: ejecución completa del proyecto con bitácora automática
source("R/bitacora.R")

# Si defines actualizar_datos <- FALSE antes de ejecutar, no se descarga nada nuevo
if (!exists("actualizar_datos")) actualizar_datos <- TRUE

# 1. detectar cambios en los scripts (todos los archivos modificados en esta corrida comparten este motivo)
registrar_cambios(
  motivo = "Se agregó la serie de tiempo del ritmo de publicación (noticias por hora) con Holt-Winters, ARIMA, regresión lineal y un modelo base para la pestaña Series de tiempo del dashboard (11); main.R la ejecuta y registra",
  efecto = "El dashboard muestra a qué hora publican los medios y un pronóstico de las próximas 24 horas que se actualiza con cada corrida"
)

if (actualizar_datos) {
  # 2. extraer portadas de los medios
  source("R/03_extraer_enlaces.R")
  registrar_corrida(
    seccion = "Extracción de portadas", archivo = "03_extraer_enlaces.R",
    motivo = "Corrida de extracción de portadas",
    efecto = paste0(bitacora$medio, ": ", bitacora$noticias_encontradas,
                    " (", bitacora$estado, ")", collapse = "; ")
  )
  
  # 3. extraer noticias nuevas y completar las pendientes
  source("R/04_extraer_noticias.R")
  registrar_corrida(
    seccion = "Extracción de noticias", archivo = "04_extraer_noticias.R",
    motivo = paste0("Corrida acumulativa: ", n_nuevas, " noticias nuevas, ", n_completadas,
                    " completadas con fuentes citadas, ", n_errores,
                    " con error; pendientes de completar: ", n_restantes),
    efecto = paste0(resumen$medio, ": ", resumen$total, " en total, ", resumen$con_fecha,
                    " con fecha, ", resumen$con_texto, " con texto, ", resumen$con_citas,
                    " con fuentes citadas", collapse = "; ")
  )
}

# 4. índice TF-IDF y mapa
source("R/05_indice.R")
registrar_corrida(
  seccion = "Índice y mapa", archivo = "05_indice.R",
  motivo = "Construcción de la matriz TF-IDF con raíces de palabras y del mapa PCA",
  efecto = paste0(N, " noticias indexadas, ", length(vocab), " raíces; el mapa 2D explica ", gof, "% de la variabilidad")
)

# 5. historias (grafo de similitud)
source("R/06_historias.R")
registrar_corrida(
  seccion = "Historias", archivo = "06_historias.R",
  motivo = "Grafo de similitud, PageRank y comunidades de Louvain",
  efecto = paste0(nrow(historias), " historias detectadas, ", sum(historias$n_medios >= 3), " cubiertas por 3 o más medios")
)

# 6. redes: fuentes citadas y agenda (PageRank y HITS)
source("R/07_red_fuentes.R")
registrar_corrida(
  seccion = "Redes", archivo = "07_red_fuentes.R",
  motivo = "Red de fuentes citadas y red de agenda entre medios con PageRank y HITS",
  efecto = paste0(pct_con_citas, "% de las noticias citan fuentes externas; ", n_hist_multi,
                  " historias con 2 o más medios; el medio que más marca la agenda es ", lider_agenda)
)

# 7. tendencias de Google Trends Bolivia
source("R/08_tendencias.R")
registrar_corrida(
  seccion = "Tendencias", archivo = "08_tendencias.R",
  motivo = "Google Trends Bolivia frente a la cobertura de los medios",
  efecto = paste0("Temas: ", paste(temas, collapse = ", "), " | Google Trends: ", fuente_trends,
                  " | días comparables: ", dias_validos)
)

# 8. exportar los datos para el dashboard
source("R/09_exportar_json.R", encoding = "UTF-8")
source("R/10_exportar_agenda.R", encoding = "UTF-8")

# 8b. serie de tiempo: noticias por hora, modelos de pronóstico y su JSON para el dashboard
source("R/11_series_tiempo.R", encoding = "UTF-8")
nombre_modelo <- unname(c(hw = "Holt-Winters", arima = "ARIMA", lm = "regresión lineal",
                          base = "modelo base")[mejor_modelo])
if (is.na(nombre_modelo)) nombre_modelo <- "sin datos suficientes"
registrar_corrida(
  seccion = "Series de tiempo", archivo = "11_series_tiempo.R",
  motivo = "Serie de noticias por hora con Holt-Winters, ARIMA, regresión lineal y un modelo base",
  efecto = paste0(n_horas_serie, " horas analizadas; mejor modelo en la prueba: ", nombre_modelo)
)
registrar_corrida(
  seccion = "Exportación", archivo = "09_exportar_json.R",
  motivo = "Generación de los archivos JSON de docs/data",
  efecto = paste0(length(list.files("docs/data")), " archivos generados")
)

# 9. exportar la bitácora (al final, para incluir esta corrida)
exportar_bitacora_json("docs/data/bitacora.json")

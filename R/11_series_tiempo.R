# Titulo: serie de tiempo del ritmo de publicacion (noticias por hora) y exportacion a JSON
library(dplyr)
library(lubridate)
library(jsonlite)
library(forecast)
source("R/config.R")

res_hist <- readRDS("datos/historias.rds")
docs <- res_hist$docs

# Titulo: parametros de la serie
fecha_inicio_completa <- as.Date("2026-11-13")  # desde cuando el radar corre completo
dias_max    <- 28    # (lapso automatico) se usan como maximo los ultimos 28 dias completos
dias_prueba_max <- 4 # los ultimos dias (hasta 4) se reservan para probar los modelos
min_dias    <- 7     # con menos dias no se ajustan modelos
horas_pronostico <- 24

# Titulo: lapso a analizar (fechas incluidas, formato AAAA-MM-DD)
# Si se dejan vacias se usa el lapso automatico. Se puede elegir con las variables de entorno
# SERIE_DESDE y SERIE_HASTA, o definiendo serie_desde y serie_hasta antes de correr este script
fecha_env <- function(x) if (nzchar(x)) tryCatch(as.Date(x), error = function(e) NA) else NA
if (!exists("serie_desde")) serie_desde <- fecha_env(Sys.getenv("SERIE_DESDE", ""))
if (!exists("serie_hasta")) serie_hasta <- fecha_env(Sys.getenv("SERIE_HASTA", ""))
nom_col <- function(x) tolower(gsub("[^A-Za-z0-9]+", "_", chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00d1", "aeiounAEIOUN", x)))
if (!exists("hoy_serie")) hoy_serie <- as.Date(Sys.time(), tz = ZONA)

iso <- function(x) paste0(format(x, "%Y-%m-%dT%H:%M:%S", tz = ZONA), "-04:00")
rmse <- function(actual, predicho) sqrt(mean((actual - predicho)^2))
mae  <- function(actual, predicho) mean(abs(actual - predicho))

# valores por defecto para la bitacora de main.R
n_horas_serie <- 0
mejor_modelo  <- "ninguno"

serie_web <- tryCatch({
  # Titulo: dias completos disponibles (el dia de hoy queda fuera porque esta incompleto)
  # Titulo: base liviana de horas de publicacion (solo medio, hora y titular; sin texto)
  # Se guarda en el repositorio para que la serie no dependa de la cache de GitHub Actions
  archivo_horas <- "docs/data/horas_publicacion.csv"
  horas_nuevas <- tibble::tibble(medio = as.character(docs$medio),
                                 fecha_hora = format(with_tz(docs$fecha_hora, ZONA), "%Y-%m-%d %H:%M:%S"),
                                 titulo = as.character(docs$titulo)) %>%
    filter(!is.na(fecha_hora), !is.na(titulo))
  horas_previas <- if (file.exists(archivo_horas)) {
    readr::read_csv(archivo_horas, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  } else NULL
  horas_todas <- bind_rows(horas_nuevas, horas_previas) %>%
    distinct(medio, titulo, .keep_all = TRUE) %>%
    arrange(fecha_hora)
  dir.create("docs/data", showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(horas_todas, archivo_horas)
  fechas <- ymd_hms(horas_todas$fecha_hora, tz = ZONA)
  ultimo_auto <- min(hoy_serie - 1, as.Date(max(fechas), tz = ZONA) - 1)
  ultimo_dia  <- if (is.na(serie_hasta)) ultimo_auto else min(serie_hasta, ultimo_auto)
  primer_dia  <- if (is.na(serie_desde)) max(fecha_inicio_completa, ultimo_dia - dias_max + 1) else serie_desde
  modo <- if (is.na(serie_desde) && is.na(serie_hasta)) "automatico" else "manual"
  n_dias <- as.integer(ultimo_dia - primer_dia) + 1
  dias_prueba <- max(1, min(dias_prueba_max, floor(n_dias / 3)))
  aviso <- if (primer_dia < fecha_inicio_completa) "El lapso incluye dias anteriores al 13 de noviembre, cuando el radar todavia no corria completo: esos dias tienen muy pocas noticias por el scraping, no por los medios" else ""

  if (n_dias < min_dias) {
    list(ok = FALSE, generado = format(Sys.time(), "%d/%m/%Y %H:%M", tz = ZONA),
         motivo = paste0("Solo hay ", max(n_dias, 0), " dias completos; se necesitan al menos ", min_dias))
  } else {
    inicio <- as.POSIXct(paste(primer_dia, "00:00:00"), tz = ZONA)
    fin    <- as.POSIXct(paste(ultimo_dia, "23:00:00"), tz = ZONA)

    # Titulo: noticias por hora (0 en las horas sin noticias)
    por_hora <- tibble::tibble(hora = floor_date(fechas, "hour")) %>%
      filter(hora >= inicio, hora <= fin) %>%
      count(hora)
    datos <- tibble::tibble(hora = seq(inicio, fin, by = "hour")) %>%
      left_join(por_hora, by = "hora") %>%
      mutate(noticias = ifelse(is.na(n), 0, n))
    n_horas_serie <<- nrow(datos)

    # Titulo: noticias por hora de cada medio (columnas del dataset)
    fh <- floor_date(fechas, "hour")
    medios_serie <- sort(unique(horas_todas$medio[fh >= inicio & fh <= fin]))
    cols_medio <- vapply(medios_serie, nom_col, character(1))
    for (k in seq_along(medios_serie)) {
      cuenta <- table(factor(as.character(fh[horas_todas$medio == medios_serie[k]]), levels = as.character(datos$hora)))
      datos[[cols_medio[k]]] <- as.integer(cuenta)
    }

    # Titulo: la serie por hora en CSV (dataset de la serie de tiempo, para el informe y la entrega)
    readr::write_csv(
      datos %>% select(-any_of("n")) %>% mutate(hora = format(hora, "%Y-%m-%d %H:%M:%S"), noticias = as.integer(noticias)),
      "docs/data/serie_por_hora.csv")

    serie_ts <- ts(datos$noticias, frequency = 24)
    n_prueba <- dias_prueba * 24
    n_train  <- nrow(datos) - n_prueba
    train_ts <- ts(datos$noticias[1:n_train], frequency = 24)
    test     <- datos$noticias[(n_train + 1):nrow(datos)]

    # Titulo: modelos (las noticias no pueden ser negativas, por eso se corta en 0)
    positivo <- function(x) pmax(as.numeric(x), 0)
    hw_pred    <- positivo(forecast(HoltWinters(train_ts), h = n_prueba)$mean)
    arima_pred <- positivo(forecast(auto.arima(train_ts), h = n_prueba)$mean)
    tiempo  <- 1:n_train
    lm_fit  <- lm(as.numeric(train_ts) ~ tiempo)
    lm_pred <- positivo(predict(lm_fit, newdata = data.frame(tiempo = (n_train + 1):(n_train + n_prueba))))
    base_pred  <- rep(tail(as.numeric(train_ts), 24), dias_prueba)

    preds <- list(hw = hw_pred, arima = arima_pred, lm = lm_pred, base = base_pred)
    # los nombres que se muestran los pone el dashboard a partir del id (asi el JSON no lleva tildes)
    metricas <- data.frame(
      id = names(preds),
      rmse = sapply(preds, function(p) round(rmse(test, p), 2)),
      mae  = sapply(preds, function(p) round(mae(test, p), 2)),
      row.names = NULL
    )
    mejor_modelo <<- metricas$id[which.min(metricas$rmse)]

    # Titulo: pronostico de las proximas 24 horas con el mejor entre Holt-Winters y ARIMA
    usa_hw <- metricas$rmse[metricas$id == "hw"] <= metricas$rmse[metricas$id == "arima"]
    ajuste <- if (usa_hw) suppressWarnings(HoltWinters(serie_ts)) else auto.arima(serie_ts)
    fc <- forecast(ajuste, h = horas_pronostico, level = 80)
    horas_fc <- seq(fin + 3600, by = "hour", length.out = horas_pronostico)

    # Titulo: descomposicion STL (la funcion vista en clase) sobre la serie completa
    descomp <- tryCatch({
      comp <- stl(serie_ts, s.window = "periodic")$time.series
      list(tendencia = I(round(as.numeric(comp[, "trend"]), 3)),
           ciclo     = I(round(as.numeric(comp[, "seasonal"]), 3)),
           residuo   = I(round(as.numeric(comp[, "remainder"]), 3)))
    }, error = function(e) {
      message("STL: no se pudo calcular (", conditionMessage(e), ")")
      NULL
    })

    # Titulo: promedio por hora del dia
    perfil <- datos %>%
      mutate(hora_dia = hour(hora)) %>%
      group_by(hora_dia) %>%
      summarise(promedio = round(mean(noticias), 2), .groups = "drop")

    # Titulo: promedio por hora del dia de cada medio (mapa de calor)
    mapa_calor <- list(
      medios = I(medios_serie),
      valores = unname(lapply(cols_medio, function(cl) round(as.numeric(tapply(datos[[cl]], hour(datos$hora), mean)), 2))))

    # Titulo: autocorrelacion (si el patron se repite cada 24 horas)
    ac <- as.numeric(acf(as.numeric(datos$noticias), lag.max = 72, plot = FALSE)$acf)[-1]
    autocorrelacion <- list(valores = I(round(ac, 3)), limite = round(1.96 / sqrt(nrow(datos)), 3))

    # Titulo: dias habiles contra fin de semana
    es_finde <- wday(datos$hora, week_start = 1) >= 6
    fin_semana <- list(habil = round(mean(datos$noticias[!es_finde]), 2),
                       finde = round(mean(datos$noticias[es_finde]), 2))

    # Titulo: horas atipicas (residuo muy alto) con sus titulares
    atipicas <- tryCatch({
      res <- as.numeric(descomp$residuo)
      idx <- head(order(-res), 5)
      idx <- idx[res[idx] > 2.5 * sd(res)]
      lapply(idx, function(i) {
        tit <- horas_todas[fh == datos$hora[i], ]
        tit <- head(tit[!duplicated(tit$medio), ], 3)
        list(h = iso(datos$hora[i]), n = as.integer(datos$noticias[i]),
             esperado = round(datos$noticias[i] - res[i], 1),
             titulares = lapply(seq_len(nrow(tit)), function(k)
               list(m = tit$medio[k], t = substr(tit$titulo[k], 1, 110))))
      })
    }, error = function(e) list())

    # Titulo: noticias reales de las horas del pronostico (si ya ocurrieron)
    real_fc <- vapply(seq_along(horas_fc), function(k) sum(fh == horas_fc[k]), numeric(1))
    real_fc[horas_fc > max(fh)] <- NA

    resultado <- list(
      ok = TRUE,
      generado = format(Sys.time(), "%d/%m/%Y %H:%M", tz = ZONA),
      periodo = list(inicio = iso(inicio), fin = iso(fin), n_horas = nrow(datos),
                     modo = modo, aviso = aviso,
                     n_dias = n_dias, dias_prueba = dias_prueba,
                     n_noticias = sum(datos$noticias),
                     promedio_hora = round(mean(datos$noticias), 2)),
      serie = list(h = I(iso(datos$hora)), n = I(as.integer(datos$noticias))),
      perfil = perfil,
      prueba = list(h = I(iso(datos$hora[(n_train + 1):nrow(datos)])), real = I(as.integer(test)),
                    hw = I(round(hw_pred, 2)), arima = I(round(arima_pred, 2)),
                    lm = I(round(lm_pred, 2)), base = I(round(base_pred, 2))),
      metricas = metricas,
      mejor_modelo = mejor_modelo,
      pronostico = list(modelo = if (usa_hw) "hw" else "arima",
                        h = I(iso(horas_fc)),
                        real = I(as.integer(real_fc)),
                        media = I(round(positivo(fc$mean), 2)),
                        bajo = I(round(positivo(fc$lower[, 1]), 2)),
                        alto = I(round(positivo(fc$upper[, 1]), 2)))
    )
    resultado$mapa_calor <- mapa_calor
    resultado$autocorrelacion <- autocorrelacion
    resultado$fin_semana <- fin_semana
    resultado$atipicas <- atipicas
    if (!is.null(descomp)) resultado$descomposicion <- descomp
    resultado
  }
}, error = function(e) {
  message("Series de tiempo: no se pudo calcular (", conditionMessage(e), ")")
  list(ok = FALSE, generado = format(Sys.time(), "%d/%m/%Y %H:%M", tz = ZONA),
       motivo = "No se pudieron ajustar los modelos en esta actualizacion")
})

dir.create("docs/data", showWarnings = FALSE, recursive = TRUE)
write_json(serie_web, "docs/data/series_tiempo.json", auto_unbox = TRUE, na = "null", digits = 5)
message("Archivo generado: docs/data/series_tiempo.json")

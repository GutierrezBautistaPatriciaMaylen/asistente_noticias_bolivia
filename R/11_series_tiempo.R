# Titulo: serie de tiempo del ritmo de publicacion (noticias por hora) con ts, stl, Holt-Winters, ARIMA y regresion, para varios lapsos
library(dplyr)
library(lubridate)
library(jsonlite)
library(forecast)
source("R/config.R")

res_hist <- readRDS("datos/historias.rds")
docs <- res_hist$docs

# Titulo: parametros de la serie
fecha_inicio_completa <- as.Date("2026-11-13")  # desde cuando el radar corre completo
dias_max         <- 28    # el lapso por defecto usa como maximo los ultimos 28 dias completos
dias_prueba_max  <- 4     # los ultimos 4 dias se reservan para probar los modelos (menos si el lapso es corto)
min_dias         <- 7     # con menos dias no se ajustan modelos
horas_pronostico <- 24
max_rangos       <- 120   # maximo de lapsos (desde, hasta) que se calculan; si hay mas, solo se calculan los que terminan el ultimo dia o empiezan el primero
if (!exists("presupuesto_seg")) presupuesto_seg <- 50 * 60  # tiempo maximo para calcular lapsos nuevos; lo que falte se calcula en la siguiente corrida
if (!exists("hoy_serie")) hoy_serie <- as.Date(Sys.time(), tz = ZONA)
if (!exists("recalcular_series")) recalcular_series <- FALSE  # TRUE vuelve a calcular todos los lapsos

iso <- function(x) paste0(format(x, "%Y-%m-%dT%H:%M:%S", tz = ZONA), "-04:00")
rmse <- function(actual, predicho) sqrt(mean((actual - predicho)^2))
mae  <- function(actual, predicho) mean(abs(actual - predicho))
positivo <- function(x) pmax(as.numeric(x), 0)   # las noticias no pueden ser negativas
ahora <- function() format(Sys.time(), "%d/%m/%Y %H:%M", tz = ZONA)

# valores por defecto para la bitacora de main.R
n_horas_serie <- 0
mejor_modelo  <- "ninguno"

generar_series <- function() {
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
  dir.create("docs/data/series", showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(horas_todas, archivo_horas)
  fechas <- ymd_hms(horas_todas$fecha_hora, tz = ZONA)

  # Titulo: dias completos disponibles (el dia de hoy queda fuera porque esta incompleto)
  ultimo_dia <- min(hoy_serie - 1, as.Date(max(fechas, na.rm = TRUE), tz = ZONA) - 1)
  primer_dia <- max(fecha_inicio_completa, ultimo_dia - dias_max + 1)
  n_dias <- as.integer(ultimo_dia - primer_dia) + 1
  if (n_dias < min_dias) {
    return(list(ok = FALSE, generado = ahora(),
                motivo = paste0("Solo hay ", max(n_dias, 0), " dias completos; se necesitan al menos ", min_dias)))
  }

  # Titulo: base por hora de todo el periodo completo (total y una columna por medio, 0 en las horas sin noticias)
  inicio_csv <- as.POSIXct(paste(fecha_inicio_completa, "00:00:00"), tz = ZONA)
  fin_csv    <- as.POSIXct(paste(ultimo_dia, "23:00:00"), tz = ZONA)
  por_medio <- tibble::tibble(hora = floor_date(fechas, "hour"), medio = horas_todas$medio) %>%
    filter(hora >= inicio_csv, hora <= fin_csv) %>%
    count(hora, medio) %>%
    tidyr::pivot_wider(names_from = medio, values_from = n, values_fill = 0L)
  base_horas <- tibble::tibble(hora = seq(inicio_csv, fin_csv, by = "hour")) %>%
    left_join(por_medio, by = "hora")
  cols_medio <- sort(setdiff(names(base_horas), "hora"))
  base_horas[cols_medio] <- lapply(base_horas[cols_medio], function(x) as.integer(ifelse(is.na(x), 0L, x)))
  base_horas$total <- as.integer(rowSums(base_horas[cols_medio]))
  base_horas <- base_horas[c("hora", "total", cols_medio)]

  # Titulo: dataset de la serie por hora (hora, total y una columna por medio) para el informe y la entrega
  csv_salida <- base_horas
  csv_salida$hora <- format(csv_salida$hora, "%Y-%m-%d %H:%M:%S")
  readr::write_csv(csv_salida, "docs/data/serie_por_hora.csv")

  # Titulo: titulares por hora (para explicar las horas atipicas)
  tit_hora <- tibble::tibble(hora = floor_date(fechas, "hour"), medio = horas_todas$medio, titulo = horas_todas$titulo)
  titulares_de <- function(h) {
    x <- tit_hora %>% filter(hora == h) %>% slice_head(n = 3)
    lapply(seq_len(nrow(x)), function(i) list(m = x$medio[i], t = x$titulo[i]))
  }

  # Titulo: analisis completo de un lapso (ts, stl, Holt-Winters, ARIMA, regresion lineal, RMSE y MAE)
  analizar <- function(desde, hasta, es_defecto) {
    inicio <- as.POSIXct(paste(desde, "00:00:00"), tz = ZONA)
    fin    <- as.POSIXct(paste(hasta, "23:00:00"), tz = ZONA)
    datos  <- base_horas %>% filter(hora >= inicio, hora <= fin)
    n_dias_r <- nrow(datos) / 24
    if (n_dias_r < min_dias) {
      return(list(ok = FALSE, generado = ahora(), motivo = paste0("Solo hay ", floor(n_dias_r), " dias en ese lapso; se necesitan al menos ", min_dias)))
    }
    dias_prueba <- min(dias_prueba_max, floor(n_dias_r / 3))
    n_prueba <- dias_prueba * 24
    n_train  <- nrow(datos) - n_prueba

    # Titulo: serie de tiempo con frecuencia 24 (una observacion por hora)
    serie_ts <- ts(datos$total, frequency = 24)
    train_ts <- ts(datos$total[1:n_train], frequency = 24)
    test     <- datos$total[(n_train + 1):nrow(datos)]

    # Titulo: modelos entrenados con los primeros dias y probados con los ultimos
    hw_pred    <- positivo(forecast(HoltWinters(train_ts), h = n_prueba)$mean)
    arima_pred <- positivo(forecast(auto.arima(train_ts), h = n_prueba)$mean)
    tiempo  <- 1:n_train
    lm_fit  <- lm(as.numeric(train_ts) ~ tiempo)
    lm_pred <- positivo(predict(lm_fit, newdata = data.frame(tiempo = (n_train + 1):(n_train + n_prueba))))
    base_pred <- rep(tail(as.numeric(train_ts), 24), dias_prueba)

    preds <- list(hw = hw_pred, arima = arima_pred, lm = lm_pred, base = base_pred)
    metricas <- data.frame(
      id = names(preds),
      rmse = sapply(preds, function(p) round(rmse(test, p), 2)),
      mae  = sapply(preds, function(p) round(mae(test, p), 2)),
      row.names = NULL
    )
    mejor <- metricas$id[which.min(metricas$rmse)]

    # Titulo: pronostico de las proximas 24 horas con el mejor entre Holt-Winters y ARIMA
    usa_hw <- metricas$rmse[metricas$id == "hw"] <= metricas$rmse[metricas$id == "arima"]
    ajuste <- if (usa_hw) suppressWarnings(HoltWinters(serie_ts)) else auto.arima(serie_ts)
    fc <- forecast(ajuste, h = horas_pronostico, level = 80)
    horas_fc <- seq(fin + 3600, by = "hour", length.out = horas_pronostico)
    real_fc <- base_horas$total[match(as.numeric(horas_fc), as.numeric(base_horas$hora))]  # horas del pronostico que ya ocurrieron
    pronostico <- list(modelo = if (usa_hw) "hw" else "arima",
                       h = I(iso(horas_fc)),
                       media = I(round(positivo(fc$mean), 2)),
                       bajo = I(round(positivo(fc$lower[, 1]), 2)),
                       alto = I(round(positivo(fc$upper[, 1]), 2)))
    if (any(!is.na(real_fc))) pronostico$real <- I(as.integer(real_fc))

    # Titulo: descomposicion STL y horas atipicas (residuo mayor a 2,5 desviaciones)
    comp <- stl(serie_ts, s.window = "periodic")$time.series
    res  <- as.numeric(comp[, "remainder"])
    esp  <- as.numeric(comp[, "trend"] + comp[, "seasonal"])
    corte <- 2.5 * sqrt(mean(res^2))
    idx <- order(res, decreasing = TRUE)
    idx <- head(idx[res[idx] > corte], 8)
    atipicas <- lapply(idx, function(i) list(h = iso(datos$hora[i]), n = as.integer(datos$total[i]),
                                             esperado = round(max(0, esp[i]), 2), titulares = titulares_de(datos$hora[i])))
    descomp <- list(tendencia = I(round(as.numeric(comp[, "trend"]), 3)),
                    ciclo     = I(round(as.numeric(comp[, "seasonal"]), 3)),
                    residuo   = I(round(res, 3)))

    # Titulo: promedio por hora del dia (total y por medio) y fin de semana contra dias habiles
    hd <- hour(datos$hora)
    perfil <- data.frame(hora_dia = 0:23, promedio = sapply(0:23, function(h) round(mean(datos$total[hd == h]), 2)))
    valores <- lapply(cols_medio, function(m) sapply(0:23, function(h) round(mean(datos[[m]][hd == h]), 2)))
    finde <- wday(datos$hora, week_start = 1) >= 6
    fin_semana <- list(habil = round(mean(datos$total[!finde]), 2),
                       finde = if (any(finde)) round(mean(datos$total[finde]), 2) else NA)

    # Titulo: autocorrelacion de 1 a 72 horas
    ac <- as.numeric(acf(as.numeric(datos$total), lag.max = 72, plot = FALSE)$acf)[-1]

    if (es_defecto) {
      n_horas_serie <<- nrow(datos)
      mejor_modelo  <<- mejor
    }
    list(
      ok = TRUE, generado = ahora(),
      periodo = list(inicio = iso(inicio), fin = iso(fin), n_horas = nrow(datos),
                     n_dias = n_dias_r, dias_prueba = dias_prueba,
                     n_noticias = sum(datos$total), promedio_hora = round(mean(datos$total), 2),
                     modo = if (es_defecto) "completo" else "manual"),
      serie = list(h = I(iso(datos$hora)), n = I(as.integer(datos$total))),
      perfil = perfil,
      prueba = list(h = I(iso(datos$hora[(n_train + 1):nrow(datos)])), real = I(as.integer(test)),
                    hw = I(round(hw_pred, 2)), arima = I(round(arima_pred, 2)),
                    lm = I(round(lm_pred, 2)), base = I(round(base_pred, 2))),
      metricas = metricas, mejor_modelo = mejor, pronostico = pronostico,
      descomposicion = descomp, atipicas = atipicas,
      mapa_calor = list(medios = I(cols_medio), valores = valores),
      autocorrelacion = list(valores = I(round(ac, 3)), limite = round(qnorm(0.975) / sqrt(nrow(datos)), 3)),
      fin_semana = fin_semana
    )
  }

  guardar <- function(x, ruta) write_json(x, ruta, auto_unbox = TRUE, na = "null", digits = 5)
  nombre <- function(d, h) sprintf("docs/data/series/%s_%s.json", d, h)

  # Titulo: lapso por defecto (el que se muestra al abrir el dashboard)
  defecto <- tryCatch(analizar(primer_dia, ultimo_dia, TRUE), error = function(e) {
    message("Serie por defecto: ", conditionMessage(e))
    list(ok = FALSE, generado = ahora(), motivo = "No se pudieron ajustar los modelos en esta actualizacion")
  })
  if (isTRUE(defecto$ok)) guardar(defecto, nombre(primer_dia, ultimo_dia))

  # Titulo: lapsos que se calculan en cada corrida, en este orden:
  # 1) los pedidos a mano (variable RANGOS_EXTRA, formato 2026-11-21_2026-11-28 separados por coma)
  # 2) la ventana mas corta (min_dias) que termina el ultimo dia completo, y luego las demas que terminan ese dia
  # 3) el resto de combinaciones (desde, hasta); los lapsos ya calculados no se repiten
  dias_disp <- seq(primer_dia, ultimo_dia, by = "day")
  pares <- tidyr::expand_grid(desde = dias_disp, hasta = dias_disp) %>%
    filter(as.integer(hasta - desde) + 1 >= min_dias)
  if (nrow(pares) > max_rangos) pares <- pares %>% filter(hasta == ultimo_dia | desde == primer_dia)
  pares <- pares %>% mutate(dur = as.integer(hasta - desde) + 1, prio = hasta == ultimo_dia, forzar = FALSE) %>%
    arrange(desc(prio), desc(hasta), dur) %>% select(desde, hasta, forzar)
  extras <- trimws(strsplit(Sys.getenv("RANGOS_EXTRA"), ",")[[1]])
  extras <- extras[grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{4}-[0-9]{2}-[0-9]{2}$", extras)]
  pares_extra <- tibble::tibble(desde = as.Date(substr(extras, 1, 10)), hasta = as.Date(substr(extras, 12, 21)), forzar = TRUE) %>%
    filter(desde >= fecha_inicio_completa, hasta <= ultimo_dia, as.integer(hasta - desde) + 1 >= min_dias)
  pares <- bind_rows(pares_extra, pares) %>% distinct(desde, hasta, .keep_all = TRUE)
  t0 <- Sys.time()
  for (i in seq_len(nrow(pares))) {
    d <- pares$desde[i]; h <- pares$hasta[i]
    if (d == primer_dia && h == ultimo_dia) next
    if (file.exists(nombre(d, h)) && !pares$forzar[i] && !recalcular_series) next
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > presupuesto_seg) {
      message("Series: se agoto el tiempo; los lapsos que faltan se calculan en la siguiente corrida")
      break
    }
    r <- tryCatch(analizar(d, h, FALSE), error = function(e) {
      message("Lapso ", d, " a ", h, ": ", conditionMessage(e)); NULL })
    if (!is.null(r) && isTRUE(r$ok)) guardar(r, nombre(d, h))
  }

  # Titulo: indice de los lapsos disponibles para el menu del dashboard
  f <- list.files("docs/data/series", pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.json$")
  indice <- data.frame(desde = substr(f, 1, 10), hasta = substr(f, 12, 21)) %>% arrange(desde, hasta)
  guardar(list(defecto = list(desde = as.character(primer_dia), hasta = as.character(ultimo_dia)),
               rangos = indice), "docs/data/series/rangos.json")
  defecto
}

serie_web <- tryCatch(generar_series(), error = function(e) {
  message("Series de tiempo: no se pudo calcular (", conditionMessage(e), ")")
  list(ok = FALSE, generado = ahora(), motivo = "No se pudieron ajustar los modelos en esta actualizacion")
})

dir.create("docs/data", showWarnings = FALSE, recursive = TRUE)
write_json(serie_web, "docs/data/series_tiempo.json", auto_unbox = TRUE, na = "null", digits = 5)
message("Archivo generado: docs/data/series_tiempo.json")

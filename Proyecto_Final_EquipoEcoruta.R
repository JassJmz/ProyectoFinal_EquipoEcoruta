# =============================================================================
# PROYECTO INTEGRADOR - ENTREGA FINAL
# Estadistica Aplicada al Analisis de Datos de Sistemas Electronicos (ING-2603)
# Equipo EcoRuta: Bryan E. Barboza Carrillo, Jassiel O. Jimenez Ochoa,
#                 Tania E. Serrano Hernandez
#
# Sistema: prototipo EcoRuta Alert (ESP32-S3 + GPS u-blox NEO-6M), receptor
# estatico. Se integra el ciclo completo de los datos:
#   Bloque 1 (U1) caracterizacion, limpieza, outliers y normalidad
#   Bloque 2 (U2) intervalos de confianza, t-test, ANOVA, supuestos, eta^2
#   Bloque 3 (U3) regresion multiple vs. Random Forest vs. Gradient Boosting
#   Propuesta de optimizacion: umbral de alerta y reduccion de variables
#
# Uso: abrir ProyectoFinal_EquipoEcoruta.Rproj en RStudio y ejecutar (Source),
#      o desde terminal: Rscript Proyecto_Final_EquipoEcoruta.R
# Entradas: data/raw/*.csv     Salidas: data/processed/, resultados/, figuras/
# =============================================================================

SEMILLA <- 2026
set.seed(SEMILLA)

# 0. Paquetes y rutas ----------------------------------------------------------
paquetes <- c("ggplot2", "randomForest", "gbm", "pROC")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) {
  stop("Faltan paquetes: ", paste(faltan, collapse = ", "),
       ". Instalar con install.packages(c(\"", paste(faltan, collapse = "\", \""), "\"))")
}
suppressPackageStartupMessages({
  library(ggplot2); library(randomForest); library(gbm); library(pROC)
})

# Directorio del proyecto: funciona con Rscript, con Source en RStudio y con .Rproj.
args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep("^--file=", args, value = TRUE)
if (length(script_arg) > 0) {
  project_dir <- dirname(normalizePath(sub("^--file=", "", script_arg[1]), mustWork = TRUE))
} else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable() &&
           nzchar(rstudioapi::getSourceEditorContext()$path)) {
  project_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
} else {
  project_dir <- getwd()
}

archivo_A <- file.path(project_dir, "data", "raw", "gps_dataset_practica2.csv")
archivo_B <- file.path(project_dir, "data", "raw", "gps_dataset_final.csv")
if (!file.exists(archivo_A) || !file.exists(archivo_B)) {
  stop("No se encontraron los CSV en data/raw/. Directorio actual: ", project_dir)
}
proc_dir <- file.path(project_dir, "data", "processed")
fig_dir <- file.path(project_dir, "figuras")
res_dir <- file.path(project_dir, "resultados")
for (d in c(proc_dir, fig_dir, res_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

ALFA <- 0.05
CEP_FABRICANTE_M <- 2.5   # exactitud horizontal NEO-6M, CEP 50 % (hoja de datos u-blox)
BLOQUE_S <- 60            # unidad de analisis inferencial (bloques de 60 s)
VENTANA_S <- 30           # ventana movil de los indicadores calculables en el ESP32

guardar <- function(tabla, nombre, dir = res_dir) {
  write.csv(tabla, file.path(dir, nombre), row.names = FALSE, fileEncoding = "UTF-8")
}
figura <- function(p, nombre, ancho = 7, alto = 4.2) {
  ggsave(file.path(fig_dir, nombre), p, width = ancho, height = alto, dpi = 200, bg = "white")
}
tema <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 11))
COLORES <- c(A = "#1F4E79", B = "#C55A11")

# =============================================================================
# BLOQUE 1 (UNIDAD 1): CARACTERIZACION Y LIMPIEZA
# =============================================================================

# 1.1 Importacion ---------------------------------------------------------------
crudo_A <- read.csv(archivo_A, stringsAsFactors = FALSE)
crudo_B <- read.csv(archivo_B, stringsAsFactors = FALSE)
crudo_A$t <- as.POSIXct(crudo_A$timestamp_utc, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
# gps_dataset_final.csv viene en hora local (UTC-7) segun la exportacion de InfluxDB.
crudo_B$t <- as.POSIXct(crudo_B$timestamp_local, format = "%Y-%m-%d %H:%M:%S", tz = "UTC") + 7 * 3600

# 1.2 Ficha de trazabilidad y metadatos --------------------------------------------
huella <- function(f) {
  if (nzchar(Sys.which("shasum"))) {
    sub(" .*", "", system2("shasum", c("-a", "256", shQuote(f)), stdout = TRUE))
  } else if (requireNamespace("digest", quietly = TRUE)) {
    digest::digest(file = f, algo = "sha256")
  } else NA_character_
}
ficha <- data.frame(
  campo = c("Sistema", "Microcontrolador", "Sensor", "Protocolo", "Ubicacion nominal",
            "Condicion de captura", "Sesion A (archivo)", "Sesion A (periodo)",
            "Sesion B (archivo)", "Sesion B (periodo)", "Variables crudas A",
            "Variables crudas B", "SHA-256 A", "SHA-256 B"),
  valor = c("EcoRuta Alert, aviso de proximidad del camion recolector",
            "ESP32-S3", "GPS u-blox NEO-6M (CEP 2.5 m segun fabricante)", "NMEA 0183 por UART",
            "24.4435 N, -104.1264 O (Durango, Dgo.)", "Receptor estatico, antena fija",
            basename(archivo_A),
            paste(format(min(crudo_A$t), "%Y-%m-%d %H:%M"), "a", format(max(crudo_A$t), "%H:%M"), "UTC"),
            basename(archivo_B),
            paste(format(min(crudo_B$t), "%Y-%m-%d %H:%M"), "a", format(max(crudo_B$t), "%H:%M"), "UTC"),
            paste(ncol(crudo_A) - 1, "columnas,", nrow(crudo_A), "filas"),
            paste(ncol(crudo_B) - 1, "columnas,", nrow(crudo_B), "filas"),
            huella(archivo_A), huella(archivo_B))
)
guardar(ficha, "u1_ficha_trazabilidad.csv")

# 1.3 Limpieza ------------------------------------------------------------------
# Sesion A: el registro serial guardo cada epoca dos veces. Se verifica que las
# copias son identicas antes de eliminarlas.
por_t <- split(crudo_A[, c("latitude_raw", "longitude_raw", "satellites", "hdop")], crudo_A$t)
if (!all(vapply(por_t, function(x) nrow(unique(x)) == 1, logical(1)))) {
  stop("Hay epocas repetidas de la sesion A con lecturas distintas")
}
A <- crudo_A[!duplicated(crudo_A$t), ]
# Sesion B: solo epocas con fix valido, 4 o mas satelites y sin marcas repetidas.
B <- crudo_B[crudo_B$estado_gps == 1 & crudo_B$satellites >= 4 & !duplicated(crudo_B$t), ]

bitacora <- data.frame(
  sesion = c("A", "B"),
  filas_crudas = c(nrow(crudo_A), nrow(crudo_B)),
  duplicadas = c(sum(duplicated(crudo_A$t)), sum(duplicated(crudo_B$t))),
  sin_fix = c(0, sum(crudo_B$estado_gps != 1 | crudo_B$satellites < 4)),
  faltantes = c(sum(!complete.cases(crudo_A[, c("latitude_raw", "longitude_raw", "satellites")])),
                sum(!complete.cases(crudo_B[, c("latitude_raw", "longitude_raw", "satellites")]))),
  epocas_validas = c(nrow(A), nrow(B)),
  periodo_s = c(median(diff(as.numeric(A$t))), median(diff(as.numeric(B$t)))),
  duracion_min = c(diff(range(as.numeric(A$t))) / 60, diff(range(as.numeric(B$t))) / 60)
)
guardar(bitacora, "u1_bitacora_limpieza.csv")

# 1.4 Variable de respuesta: desviacion horizontal respecto al centroide ----------
# Sin un punto topografico de referencia esto mide PRECISION (repetibilidad).
a_metros <- function(d) {
  lat0 <- mean(d$latitude_raw); lon0 <- mean(d$longitude_raw)
  m_lat <- 111132.92 - 559.82 * cos(2 * lat0 * pi / 180)
  m_lon <- 111412.84 * cos(lat0 * pi / 180)
  d$este_m <- (d$longitude_raw - lon0) * m_lon
  d$norte_m <- (d$latitude_raw - lat0) * m_lat
  d$desv_m <- sqrt(d$este_m^2 + d$norte_m^2)
  d$t_min <- (as.numeric(d$t) - min(as.numeric(d$t))) / 60
  d
}
comunes <- c("t", "latitude_raw", "longitude_raw", "satellites")
datos <- rbind(cbind(sesion = "A", A[, comunes], hdop = A$hdop),
               cbind(sesion = "B", B[, comunes], hdop = NA_real_))
datos$sesion <- factor(datos$sesion)
datos <- do.call(rbind, lapply(split(datos, datos$sesion), a_metros))
rownames(datos) <- NULL

cen <- aggregate(cbind(latitude_raw, longitude_raw) ~ sesion, datos, mean)
dist_centroides_m <- sqrt((diff(cen$latitude_raw) * 110700)^2 +
  (diff(cen$longitude_raw) * 111412.84 * cos(mean(cen$latitude_raw) * pi / 180))^2)

# 1.5 Resumen estadistico ----------------------------------------------------------
resumen_var <- function(x, variable, sesion) {
  x <- x[!is.na(x)]
  q <- quantile(x, c(0.25, 0.5, 0.75))
  data.frame(variable = variable, sesion = sesion, n = length(x), media = mean(x),
             mediana = unname(q[2]), de = sd(x), ric = unname(q[3] - q[1]),
             cv_pct = 100 * sd(x) / mean(x), min = min(x), max = max(x),
             asimetria = mean((x - mean(x))^3) / sd(x)^3)
}
resumen <- do.call(rbind, lapply(levels(datos$sesion), function(s) {
  d <- datos[datos$sesion == s, ]
  out <- rbind(resumen_var(d$desv_m, "Desviacion horizontal (m)", s),
               resumen_var(d$este_m, "Componente este (m)", s),
               resumen_var(d$norte_m, "Componente norte (m)", s),
               resumen_var(d$satellites, "Satelites en vista", s))
  if (s == "A") out <- rbind(out, resumen_var(d$hdop, "HDOP", s))
  out
}))
resumen$cv_pct[grepl("Componente", resumen$variable)] <- NA  # media ~0: CV sin sentido
guardar(resumen, "u1_resumen_estadistico.csv")

# 1.6 Outliers (regla de Tukey, 1.5 x RIC) -----------------------------------------
datos$outlier <- ave(datos$desv_m, datos$sesion, FUN = function(x) {
  q <- quantile(x, c(0.25, 0.75)); r <- q[2] - q[1]
  as.numeric(x < q[1] - 1.5 * r | x > q[2] + 1.5 * r)
}) == 1
outliers <- do.call(rbind, lapply(split(datos, datos$sesion), function(d) {
  q <- quantile(d$desv_m, c(0.25, 0.75)); r <- q[2] - q[1]
  data.frame(sesion = d$sesion[1], limite_sup_m = unname(q[2] + 1.5 * r),
             n_outliers = sum(d$outlier), pct = 100 * mean(d$outlier),
             media_con = mean(d$desv_m), media_sin = mean(d$desv_m[!d$outlier]),
             mediana_con = median(d$desv_m), mediana_sin = median(d$desv_m[!d$outlier]))
}))
rownames(outliers) <- NULL
guardar(outliers, "u1_outliers_tukey.csv")
# Decision: los valores atipicos se CONSERVAN. Son saltos fisicos reales del
# receptor (multitrayecto), justo el fenomeno que el sistema debe detectar; la
# mediana (CEP) es robusta frente a ellos.

# 1.7 Normalidad: Shapiro-Wilk sobre las lecturas ----------------------------------
autocor <- function(x, k = 1) cor(x[-seq_len(k)], x[seq_len(length(x) - k)])
normalidad_u1 <- do.call(rbind, lapply(split(datos, datos$sesion), function(d) {
  rbind(data.frame(sesion = d$sesion[1], variable = "desv_m", n = nrow(d),
                   W = unname(shapiro.test(d$desv_m)$statistic), p = shapiro.test(d$desv_m)$p.value,
                   r_lag1 = autocor(d$desv_m)),
        data.frame(sesion = d$sesion[1], variable = "log(desv_m)", n = nrow(d),
                   W = unname(shapiro.test(log(d$desv_m))$statistic),
                   p = shapiro.test(log(d$desv_m))$p.value, r_lag1 = autocor(log(d$desv_m))))
}))
rownames(normalidad_u1) <- NULL
guardar(normalidad_u1, "u1_normalidad_lecturas.csv")

# 1.8 Figuras del bloque 1 -----------------------------------------------------------
p <- ggplot(datos, aes(este_m, norte_m, colour = sesion)) +
  geom_point(size = 0.8, alpha = 0.6) +
  geom_point(data = data.frame(este_m = 0, norte_m = 0), colour = "black", shape = 3, size = 4) +
  coord_equal() + facet_wrap(~sesion, labeller = label_both) +
  scale_colour_manual(values = COLORES, guide = "none") +
  labs(x = "Este respecto al centroide (m)", y = "Norte respecto al centroide (m)") + tema
figura(p, "fig01_nube_posiciones.png", 7, 3.8)

p <- ggplot(datos, aes(t_min, desv_m, colour = sesion)) +
  geom_line(linewidth = 0.4) + facet_wrap(~sesion, ncol = 1, scales = "free_y", labeller = label_both) +
  geom_hline(yintercept = CEP_FABRICANTE_M, linetype = 2) +
  scale_colour_manual(values = COLORES, guide = "none") +
  labs(x = "Tiempo desde el inicio de la sesion (min)", y = "Desviacion horizontal (m)") + tema
figura(p, "fig02_serie_temporal.png", 7, 4.2)

p <- ggplot(datos, aes(sesion, desv_m, fill = sesion)) +
  geom_boxplot(outlier.colour = "red", outlier.size = 1.2, width = 0.55) +
  geom_hline(yintercept = CEP_FABRICANTE_M, linetype = 2) +
  annotate("text", x = 0.6, y = CEP_FABRICANTE_M + 0.35, label = "CEP fabricante 2.5 m", hjust = 0, size = 3) +
  scale_fill_manual(values = COLORES, guide = "none") +
  labs(x = "Sesion", y = "Desviacion horizontal (m)") + tema
figura(p, "fig03_boxplot_outliers.png", 5, 3.8)

p <- ggplot(datos, aes(sample = desv_m, colour = sesion)) +
  stat_qq(size = 0.7) + stat_qq_line(colour = "black") +
  facet_wrap(~sesion, scales = "free_y", labeller = label_both) +
  scale_colour_manual(values = COLORES, guide = "none") +
  labs(x = "Cuantiles teoricos N(0,1)", y = "Desviacion horizontal (m)") + tema
figura(p, "fig04_qqplot_lecturas.png", 7, 3.5)

# Conjunto de epocas depuradas (data/processed)
guardar(datos[, c("sesion", "t", "t_min", "latitude_raw", "longitude_raw", "satellites", "hdop",
                  "este_m", "norte_m", "desv_m", "outlier")],
        "epocas_depuradas.csv", proc_dir)

# =============================================================================
# BLOQUE 2 (UNIDAD 2): INFERENCIA ESTADISTICA Y PRUEBAS DE HIPOTESIS
# =============================================================================
# Las lecturas a 1 Hz estan autocorrelacionadas (r_lag1 > 0.9); tratarlas como
# independientes inflaria los grados de libertad. Se agregan en bloques de 60 s.

moda <- function(x) as.numeric(names(which.max(table(x))))
datos$bloque <- floor(datos$t_min * 60 / BLOQUE_S)
bloques <- do.call(rbind, lapply(split(datos, list(datos$sesion, datos$bloque), drop = TRUE), function(d) {
  data.frame(sesion = d$sesion[1], bloque = d$bloque[1], n_epocas = nrow(d),
             cep_m = median(d$desv_m), sat_media = mean(d$satellites),
             sat_moda = moda(d$satellites), hdop_medio = mean(d$hdop))
}))
rownames(bloques) <- NULL
bloques <- bloques[bloques$n_epocas >= 25, ]          # descarta bloques incompletos
bloques <- bloques[order(bloques$sesion, bloques$bloque), ]
guardar(bloques, "bloques_60s.csv", proc_dir)
cep_A <- bloques$cep_m[bloques$sesion == "A"]
cep_B <- bloques$cep_m[bloques$sesion == "B"]

dependencia <- data.frame(
  serie = c("Lecturas sesion A", "Lecturas sesion B", "Bloques 60 s sesion A", "Bloques 60 s sesion B"),
  n = c(sum(datos$sesion == "A"), sum(datos$sesion == "B"), length(cep_A), length(cep_B)),
  r_lag1 = c(autocor(datos$desv_m[datos$sesion == "A"]), autocor(datos$desv_m[datos$sesion == "B"]),
             autocor(cep_A), autocor(cep_B)))
guardar(dependencia, "u2_dependencia_temporal.csv")

# 2.1 Intervalos de confianza del 95 % -----------------------------------------------
ic_t <- function(x, parametro, sesion) {
  x <- x[!is.na(x)]; n <- length(x); m <- mean(x); s <- sd(x)
  e <- qt(1 - ALFA / 2, n - 1) * s / sqrt(n)
  data.frame(parametro = parametro, sesion = sesion, n = n, media = m, de = s,
             ic95_inf = m - e, ic95_sup = m + e)
}
ic_tabla <- rbind(
  ic_t(cep_A, "CEP por bloque (m)", "A"), ic_t(cep_B, "CEP por bloque (m)", "B"),
  ic_t(bloques$sat_media[bloques$sesion == "A"], "Satelites", "A"),
  ic_t(bloques$sat_media[bloques$sesion == "B"], "Satelites", "B"),
  ic_t(bloques$hdop_medio[bloques$sesion == "A"], "HDOP", "A"))
guardar(ic_tabla, "u2_intervalos_confianza.csv")

# 2.2 H1: CEP frente al fabricante (t de una muestra, unilateral) -------------------
# H0: mu_CEP <= 2.5 m   H1: mu_CEP > 2.5 m
t1 <- function(x, sesion) {
  p <- t.test(x, mu = CEP_FABRICANTE_M, alternative = "greater")
  data.frame(sesion = sesion, n = length(x), media_m = mean(x), t = unname(p$statistic),
             gl = unname(p$parameter), p = p$p.value, d_cohen = (mean(x) - CEP_FABRICANTE_M) / sd(x))
}
h1 <- rbind(t1(cep_A, "A"), t1(cep_B, "B"))
h1$p_holm <- p.adjust(h1$p, "holm")
guardar(h1, "u2_h1_t_una_muestra.csv")

# 2.3 H2: diferencia entre sesiones (t de Welch, bilateral) -------------------------
# H0: mu_A = mu_B   H1: mu_A != mu_B
h2_test <- t.test(cep_B, cep_A, var.equal = FALSE)
t_h2 <- unname(h2_test$statistic); gl_h2 <- unname(h2_test$parameter)
de_comb <- sqrt(((length(cep_A) - 1) * var(cep_A) + (length(cep_B) - 1) * var(cep_B)) /
                  (length(cep_A) + length(cep_B) - 2))
boot_dif <- replicate(10000, mean(sample(cep_B, replace = TRUE)) - mean(sample(cep_A, replace = TRUE)))
h2 <- data.frame(contraste = "B - A", dif_m = mean(cep_B) - mean(cep_A), t = t_h2, gl = gl_h2,
                 p = h2_test$p.value, ic95_inf = h2_test$conf.int[1], ic95_sup = h2_test$conf.int[2],
                 d_cohen = (mean(cep_B) - mean(cep_A)) / de_comb, eta2 = t_h2^2 / (t_h2^2 + gl_h2),
                 p_mann_whitney = wilcox.test(cep_B, cep_A, exact = FALSE)$p.value,
                 boot_ic95_inf = unname(quantile(boot_dif, 0.025)),
                 boot_ic95_sup = unname(quantile(boot_dif, 0.975)))
guardar(h2, "u2_h2_t_welch.csv")

# 2.4 H3: ANOVA de un factor, CEP segun satelites en vista (sesion A) --------------
# H0: mu_9-10 = mu_11 = mu_12   H1: al menos una media difiere
sA <- bloques[bloques$sesion == "A", ]
sA$grupo_sat <- factor(ifelse(sA$sat_moda <= 10, "9-10", as.character(sA$sat_moda)),
                       levels = c("9-10", "11", "12"))
modelo_aov <- aov(cep_m ~ grupo_sat, data = sA)
tab <- summary(modelo_aov)[[1]]
ss_e <- tab[1, "Sum Sq"]; ss_r <- tab[2, "Sum Sq"]
gl1 <- tab[1, "Df"]; gl2 <- tab[2, "Df"]; F_obs <- tab[1, "F value"]
anova_tabla <- data.frame(fuente = c("Satelites", "Residuos"), gl = c(gl1, gl2),
                          SC = c(ss_e, ss_r), CM = c(ss_e / gl1, ss_r / gl2),
                          F = c(F_obs, NA), p = c(tab[1, "Pr(>F)"], NA))
guardar(anova_tabla, "u2_h3_anova.csv")
h3_medias <- do.call(rbind, lapply(split(sA$cep_m, sA$grupo_sat), function(x) {
  e <- qt(1 - ALFA / 2, length(x) - 1) * sd(x) / sqrt(length(x))
  data.frame(n = length(x), media_m = mean(x), de_m = sd(x), ic95_inf = mean(x) - e, ic95_sup = mean(x) + e)
}))
h3_medias <- cbind(satelites = rownames(h3_medias), h3_medias); rownames(h3_medias) <- NULL
guardar(h3_medias, "u2_h3_medias.csv")
tukey <- as.data.frame(TukeyHSD(modelo_aov, "grupo_sat")$grupo_sat)
tukey <- cbind(contraste = rownames(tukey), tukey); rownames(tukey) <- NULL
guardar(tukey, "u2_h3_tukey.csv")

# Tamano del efecto eta^2 con IC 95 % (inversion de la F no central)
ic_eta2 <- function(F0, d1, d2, conf = 0.95) {
  a <- (1 - conf) / 2
  ncp_para <- function(prob) {
    f <- function(l) pf(F0, d1, d2, ncp = l) - prob
    if (f(0) < 0) return(0)
    uniroot(f, c(0, 1e4))$root
  }
  l <- c(ncp_para(1 - a), ncp_para(a)); n <- d1 + d2 + 1
  l / (l + n)
}
ic_e <- ic_eta2(F_obs, gl1, gl2)
h3_efecto <- data.frame(eta2 = ss_e / (ss_e + ss_r), eta2_ic95_inf = ic_e[1], eta2_ic95_sup = ic_e[2],
                        p_kruskal = kruskal.test(cep_m ~ grupo_sat, data = sA)$p.value,
                        p_welch = oneway.test(cep_m ~ grupo_sat, data = sA)$p.value)
guardar(h3_efecto, "u2_h3_efecto.csv")

# 2.5 Supuestos: Shapiro-Wilk y Levene (Brown-Forsythe, centrado en la mediana) ----
levene_bf <- function(y, g) {
  z <- abs(y - ave(y, g, FUN = median))
  s <- summary(aov(z ~ g))[[1]]
  c(F = s[1, "F value"], gl1 = s[1, "Df"], gl2 = s[2, "Df"], p = s[1, "Pr(>F)"])
}
res_A <- cep_A - mean(cep_A); res_B <- cep_B - mean(cep_B); res_aov <- residuals(modelo_aov)
fila_sw <- function(x, nombre) {
  s <- shapiro.test(x)
  data.frame(modelo = nombre, n = length(x), W = unname(s$statistic), p_shapiro = s$p.value)
}
supuestos <- rbind(fila_sw(res_A, "H1/H2 sesion A"), fila_sw(res_B, "H1/H2 sesion B"),
                   fila_sw(res_aov, "ANOVA H3"))
guardar(supuestos, "u2_supuestos_shapiro.csv")
lev_h2 <- levene_bf(c(cep_A, cep_B), factor(rep(c("A", "B"), c(length(cep_A), length(cep_B)))))
lev_h3 <- levene_bf(sA$cep_m, sA$grupo_sat)
homoced <- data.frame(modelo = c("H2 (sesiones)", "H3 (satelites)"),
                      F = c(lev_h2["F"], lev_h3["F"]), gl1 = c(lev_h2["gl1"], lev_h3["gl1"]),
                      gl2 = c(lev_h2["gl2"], lev_h3["gl2"]), p = c(lev_h2["p"], lev_h3["p"]))
guardar(homoced, "u2_supuestos_levene.csv")

# 2.6 Figuras del bloque 2 -------------------------------------------------------------
ic_cep <- ic_tabla[ic_tabla$parametro == "CEP por bloque (m)", ]
p <- ggplot(bloques, aes(sesion, cep_m, colour = sesion)) +
  geom_jitter(width = 0.12, size = 1.6, alpha = 0.6) +
  geom_pointrange(data = ic_cep, aes(x = sesion, y = media, ymin = ic95_inf, ymax = ic95_sup),
                  inherit.aes = FALSE, size = 0.5, linewidth = 1, position = position_nudge(x = 0.3)) +
  geom_hline(yintercept = CEP_FABRICANTE_M, linetype = 2) +
  scale_colour_manual(values = COLORES, guide = "none") +
  labs(x = "Sesion", y = "CEP por bloque de 60 s (m)",
       caption = "Puntos: bloques. Barra: media e IC 95 %. Linea discontinua: CEP del fabricante.") + tema
figura(p, "fig05_ic95_cep_sesiones.png", 5.5, 3.8)

p <- ggplot(sA, aes(grupo_sat, cep_m)) +
  geom_boxplot(fill = "#BDD7EE", width = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.1, size = 1.6, colour = COLORES["A"]) +
  labs(x = "Satelites en vista (moda del bloque), sesion A", y = "CEP por bloque (m)") + tema
figura(p, "fig06_anova_satelites.png", 5.5, 3.8)

diag_df <- rbind(data.frame(modelo = "H1/H2 sesion A", r = res_A),
                 data.frame(modelo = "H1/H2 sesion B", r = res_B),
                 data.frame(modelo = "ANOVA H3", r = unname(res_aov)))
diag_df$modelo <- factor(diag_df$modelo, levels = unique(diag_df$modelo))
p <- ggplot(diag_df, aes(sample = r)) + stat_qq(size = 1, colour = "#404040") +
  stat_qq_line() + facet_wrap(~modelo, scales = "free_y") +
  labs(x = "Cuantiles teoricos N(0,1)", y = "Residuos (m)") + tema
figura(p, "fig07_qqplot_residuos.png", 7, 3)

# =============================================================================
# BLOQUE 3 (UNIDAD 3): MODELADO PREDICTIVO Y EVALUACION
# =============================================================================
# Objetivo: que el ESP32 estime la desviacion de cada lectura usando solo
# indicadores que puede calcular a bordo, sin conocer la posicion verdadera.
# Variables predictoras (ventana movil causal, solo pasado y presente):
#   sat         satelites en vista en la epoca
#   sat_min     minimo de satelites en la ventana de 30 s
#   disp_vent   dispersion 2D (m) de las posiciones de la ventana de 30 s
#   salto       distancia a la lectura anterior, normalizada por segundo (m/s)
#   salto_medio media movil del salto en la ventana de 30 s
#   dist_media  distancia (m) entre la lectura y la media acumulada de la sesion
#   t_min       minutos desde el arranque (convergencia del receptor)
# Se excluye la sesion como predictor: en campo el dispositivo no sabe en que
# "sesion" esta; se quiere que las variables fisicas expliquen la diferencia.

ventana_movil <- function(n, k, fun) vapply(seq_len(n), function(i) fun(max(1, i - k + 1):i), numeric(1))
features <- function(d) {
  dt <- median(diff(as.numeric(d$t))); k <- max(3, round(VENTANA_S / dt)); n <- nrow(d)
  d$sat <- d$satellites
  d$sat_min <- ventana_movil(n, k, function(j) min(d$satellites[j]))
  d$disp_vent <- ventana_movil(n, k, function(j) if (length(j) < 3) 0 else sqrt(var(d$este_m[j]) + var(d$norte_m[j])))
  d$salto <- c(0, sqrt(diff(d$este_m)^2 + diff(d$norte_m)^2)) / dt
  d$salto_medio <- ventana_movil(n, k, function(j) mean(d$salto[j]))
  ce <- cumsum(d$este_m) / seq_len(n); cn <- cumsum(d$norte_m) / seq_len(n)
  d$dist_media <- sqrt((d$este_m - ce)^2 + (d$norte_m - cn)^2)
  d
}
modelo_df <- do.call(rbind, lapply(split(datos, datos$sesion), features))
rownames(modelo_df) <- NULL
predictores <- c("sat", "sat_min", "disp_vent", "salto", "salto_medio", "dist_media", "t_min")
modelo_df$degradado <- factor(ifelse(modelo_df$desv_m > CEP_FABRICANTE_M, "si", "no"), levels = c("no", "si"))

# 3.1 Particion train/test por bloques de 60 s (70/30, estratificada por sesion) ---
# Una particion aleatoria por fila pondria lecturas casi identicas (vecinas en el
# tiempo) en ambos conjuntos y sobreestimaria el desempeno.
set.seed(SEMILLA)
bl <- unique(modelo_df[, c("sesion", "bloque")])
bl$conjunto <- "train"
for (s in levels(bl$sesion)) {
  i <- which(bl$sesion == s)
  bl$conjunto[sample(i, round(0.3 * length(i)))] <- "test"
}
modelo_df <- merge(modelo_df, bl, by = c("sesion", "bloque"))
modelo_df <- modelo_df[order(modelo_df$sesion, modelo_df$t), ]
train <- modelo_df[modelo_df$conjunto == "train", ]
test <- modelo_df[modelo_df$conjunto == "test", ]
particion <- as.data.frame.matrix(table(modelo_df$sesion, modelo_df$conjunto))
particion <- cbind(sesion = rownames(particion), particion,
                   pct_degradado_test = tapply(test$degradado == "si", test$sesion, mean) * 100)
guardar(particion, "u3_particion.csv")
guardar(modelo_df[, c("sesion", "bloque", "conjunto", "t", "desv_m", "degradado", predictores)],
        "dataset_modelado.csv", proc_dir)

formula_reg <- as.formula(paste("desv_m ~", paste(predictores, collapse = " + ")))

# 3.2 Ajuste de los tres modelos ------------------------------------------------------
m_lm <- lm(formula_reg, data = train)
vif <- sapply(predictores, function(v) {
  r2 <- summary(lm(as.formula(paste(v, "~", paste(setdiff(predictores, v), collapse = "+"))), train))$r.squared
  1 / (1 - r2)
})

set.seed(SEMILLA)
m_rf <- randomForest(formula_reg, data = train, ntree = 500, mtry = 3, nodesize = 5, importance = TRUE)

# Numero de arboles de GBM elegido por validacion cruzada POR BLOQUES dentro de
# train (la CV interna de gbm divide por filas y, con lecturas autocorrelacionadas,
# seguiria pidiendo arboles indefinidamente).
GBM_MAX <- 3000
set.seed(SEMILLA)
bl_tr <- unique(train[, c("sesion", "bloque")])
bl_tr$fold <- NA
for (s in levels(bl_tr$sesion)) {
  i <- which(bl_tr$sesion == s); bl_tr$fold[i] <- sample(rep(1:5, length.out = length(i)))
}
fold_tr <- merge(train[, c("sesion", "bloque")], bl_tr, by = c("sesion", "bloque"), sort = FALSE)$fold
curva_cv <- rowMeans(sapply(1:5, function(k) {
  tr <- train[fold_tr != k, ]; va <- train[fold_tr == k, ]
  set.seed(SEMILLA + k)
  g <- gbm(formula_reg, data = tr, distribution = "gaussian", n.trees = GBM_MAX, interaction.depth = 3,
           shrinkage = 0.01, bag.fraction = 0.7, n.minobsinnode = 10, verbose = FALSE)
  pr <- predict(g, va, n.trees = seq(50, GBM_MAX, by = 50))
  sqrt(colMeans((va$desv_m - pr)^2))
}))
# Regla de parsimonia: el menor numero de arboles cuyo RMSE de CV queda a <= 1 %
# del minimo (la curva es casi plana despues de ~400 arboles).
n_arboles <- seq(50, GBM_MAX, by = 50)[which(curva_cv <= 1.01 * min(curva_cv))[1]]
guardar(data.frame(n_arboles = seq(50, GBM_MAX, by = 50), rmse_cv = curva_cv), "u3_gbm_curva_cv.csv")

set.seed(SEMILLA)
m_gbm <- gbm(formula_reg, data = train, distribution = "gaussian", n.trees = n_arboles,
             interaction.depth = 3, shrinkage = 0.01, bag.fraction = 0.7,
             n.minobsinnode = 10, verbose = FALSE)

# 3.3 Metricas en el conjunto de prueba ----------------------------------------------
metricas <- function(y, p, ycls) {
  c(RMSE = sqrt(mean((y - p)^2)), MAE = mean(abs(y - p)),
    R2 = 1 - sum((y - p)^2) / sum((y - mean(y))^2),
    AUC = as.numeric(auc(roc(ycls, p, levels = c("no", "si"), direction = "<", quiet = TRUE))))
}
pred <- data.frame(
  observado = test$desv_m, sesion = test$sesion, degradado = test$degradado,
  `Regresion multiple` = predict(m_lm, test),
  `Random Forest` = predict(m_rf, test),
  `Gradient Boosting` = predict(m_gbm, test, n.trees = n_arboles), check.names = FALSE)
modelos <- c("Regresion multiple", "Random Forest", "Gradient Boosting")
tabla_metricas <- do.call(rbind, lapply(modelos, function(m) {
  data.frame(modelo = m, t(metricas(pred$observado, pred[[m]], pred$degradado)),
             RMSE_train = sqrt(mean((train$desv_m - switch(m,
               "Regresion multiple" = fitted(m_lm), "Random Forest" = predict(m_rf),  # OOB
               "Gradient Boosting" = predict(m_gbm, train, n.trees = n_arboles)))^2)))
# Nota: para Random Forest RMSE_train es el error out-of-bag (OOB), no el in-sample.
}))
guardar(tabla_metricas, "u3_metricas_test.csv")
ganador <- tabla_metricas$modelo[which.min(tabla_metricas$RMSE)]

# Validacion cruzada por bloques (5 particiones) para medir estabilidad del ranking
set.seed(SEMILLA)
bl_cv <- unique(modelo_df[, c("sesion", "bloque")])
bl_cv$fold <- NA
for (s in levels(bl_cv$sesion)) {
  i <- which(bl_cv$sesion == s); bl_cv$fold[i] <- sample(rep(1:5, length.out = length(i)))
}
cv_df <- merge(modelo_df, bl_cv, by = c("sesion", "bloque"))
cv_res <- do.call(rbind, lapply(1:5, function(k) {
  tr <- cv_df[cv_df$fold != k, ]; te <- cv_df[cv_df$fold == k, ]
  set.seed(SEMILLA + k)
  rf <- randomForest(formula_reg, tr, ntree = 300, mtry = 3, nodesize = 5)
  gb <- gbm(formula_reg, data = tr, distribution = "gaussian", n.trees = n_arboles,
            interaction.depth = 3, shrinkage = 0.01, bag.fraction = 0.7, n.minobsinnode = 10)
  p <- list(`Regresion multiple` = predict(lm(formula_reg, tr), te), `Random Forest` = predict(rf, te),
            `Gradient Boosting` = predict(gb, te, n.trees = n_arboles))
  do.call(rbind, lapply(names(p), function(m)
    data.frame(fold = k, modelo = m, t(metricas(te$desv_m, p[[m]], te$degradado)))))
}))
cv_resumen <- aggregate(cbind(RMSE, MAE, R2, AUC) ~ modelo, cv_res, function(x) c(media = mean(x), de = sd(x)))
cv_resumen <- do.call(data.frame, cv_resumen)
guardar(cv_res, "u3_cv_bloques_detalle.csv")
guardar(cv_resumen, "u3_cv_bloques_resumen.csv")

# 3.4 Importancia de variables ---------------------------------------------------------
imp_rf <- importance(m_rf, type = 1)  # %IncMSE (permutacion)
imp_gbm <- summary(m_gbm, n.trees = n_arboles, plotit = FALSE)
importancia <- rbind(
  data.frame(modelo = "Random Forest (%IncMSE)", variable = rownames(imp_rf),
             importancia = 100 * imp_rf[, 1] / sum(pmax(imp_rf[, 1], 0))),
  data.frame(modelo = "Gradient Boosting (influencia relativa)", variable = as.character(imp_gbm$var),
             importancia = imp_gbm$rel.inf))
rownames(importancia) <- NULL
guardar(importancia, "u3_importancia_variables.csv")

etiquetas <- c(sat = "Satelites", sat_min = "Satelites minimos (30 s)", disp_vent = "Dispersion ventana 30 s",
               salto = "Salto entre lecturas", salto_medio = "Salto medio (30 s)",
               dist_media = "Distancia a media acumulada", t_min = "Tiempo desde arranque")
importancia$etiqueta <- etiquetas[importancia$variable]
orden <- importancia[importancia$modelo == "Random Forest (%IncMSE)", ]
importancia$etiqueta <- factor(importancia$etiqueta, levels = orden$etiqueta[order(orden$importancia)])
p <- ggplot(importancia, aes(importancia, etiqueta, fill = modelo)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = c("#C55A11", "#1F4E79"), name = NULL) +
  labs(x = "Importancia relativa (%)", y = NULL) + tema
figura(p, "fig08_importancia_variables.png", 7, 4)

# 3.5 Diagnostico grafico ----------------------------------------------------------------
pred_largo <- do.call(rbind, lapply(modelos, function(m)
  data.frame(modelo = m, observado = pred$observado, predicho = pred[[m]], sesion = pred$sesion)))
pred_largo$modelo <- factor(pred_largo$modelo, levels = modelos)
p <- ggplot(pred_largo, aes(observado, predicho, colour = sesion)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2) + geom_point(size = 0.8, alpha = 0.5) +
  facet_wrap(~modelo) + coord_equal() + scale_colour_manual(values = COLORES, name = "Sesion") +
  labs(x = "Desviacion observada (m)", y = "Desviacion predicha (m)") + tema
figura(p, "fig09_observado_vs_predicho.png", 7.5, 3.6)

rocs <- lapply(modelos, function(m) roc(pred$degradado, pred[[m]], levels = c("no", "si"), direction = "<", quiet = TRUE))
roc_df <- do.call(rbind, lapply(seq_along(modelos), function(i)
  data.frame(modelo = sprintf("%s (AUC = %.3f)", modelos[i], auc(rocs[[i]])),
             fpr = 1 - rocs[[i]]$specificities, tpr = rocs[[i]]$sensitivities)))
p <- ggplot(roc_df, aes(fpr, tpr, colour = modelo)) + geom_abline(linetype = 3) +
  geom_path(linewidth = 0.8) + coord_equal() +
  scale_colour_manual(values = c("#7F7F7F", "#1F4E79", "#C55A11"), name = NULL) +
  guides(colour = guide_legend(ncol = 1)) +
  labs(x = "1 - Especificidad", y = "Sensibilidad",
       subtitle = "Clase positiva: lectura con desviacion > 2.5 m") + tema
figura(p, "fig10_roc.png", 5, 5)

res_lm <- data.frame(ajustado = fitted(m_lm), residuo = residuals(m_lm))
p <- ggplot(res_lm, aes(ajustado, residuo)) + geom_point(size = 0.7, alpha = 0.5, colour = "#404040") +
  geom_hline(yintercept = 0, linetype = 2) + geom_smooth(se = FALSE, method = "loess", formula = y ~ x, colour = "#C55A11") +
  labs(x = "Valores ajustados (m)", y = "Residuos (m)", subtitle = "Regresion multiple (entrenamiento)") + tema
figura(p, "fig11_residuos_lm.png", 5, 3.6)

# =============================================================================
# PROPUESTA DE OPTIMIZACION DEL HARDWARE / FIRMWARE
# =============================================================================

# 4.1 Reduccion de variables: modelo del ganador con las 3 mas importantes ---------
top3 <- head(orden$variable[order(-orden$importancia)], 3)
formula_red <- as.formula(paste("desv_m ~", paste(top3, collapse = " + ")))
set.seed(SEMILLA)
m_rf_red <- randomForest(formula_red, data = train, ntree = 500, mtry = 2, nodesize = 5)
reduccion <- rbind(
  data.frame(modelo = "RF completo (7 variables)", t(metricas(test$desv_m, predict(m_rf, test), test$degradado))),
  data.frame(modelo = paste0("RF reducido (", paste(top3, collapse = ", "), ")"),
             t(metricas(test$desv_m, predict(m_rf_red, test), test$degradado))))
guardar(reduccion, "opt_reduccion_variables.csv")

# 4.2 Umbral de alerta implementable en el ESP32 ----------------------------------------
# Regla de un solo indicador: si disp_vent supera u, marcar la posicion como no
# confiable y no disparar el aviso de proximidad. u se elige con el indice de
# Youden en ENTRENAMIENTO y se evalua en PRUEBA.
umbral_de <- function(var) {
  r <- roc(train$degradado, train[[var]], levels = c("no", "si"), direction = "<", quiet = TRUE)
  u <- as.numeric(coords(r, "best", best.method = "youden", ret = "threshold", transpose = FALSE)$threshold[1])
  alerta <- test[[var]] > u; real <- test$degradado == "si"
  data.frame(indicador = var, umbral = u, AUC_train = as.numeric(auc(r)),
             sensibilidad_test = sum(alerta & real) / sum(real),
             especificidad_test = sum(!alerta & !real) / sum(!real),
             exactitud_test = mean(alerta == real))
}
umbrales <- do.call(rbind, lapply(c("disp_vent", "dist_media", "salto_medio", "sat_min"), function(v) {
  if (v == "sat_min") {  # menos satelites = peor: se invierte el signo
    train$sat_inv <<- -train$sat_min; test$sat_inv <<- -test$sat_min
    out <- umbral_de("sat_inv"); out$indicador <- "sat_min (alerta si es menor)"; out$umbral <- -out$umbral
    out
  } else umbral_de(v)
}))
guardar(umbrales, "opt_umbrales_alerta.csv")

# Margen de geocerca recomendado: P95 de la desviacion en la peor sesion + error residual
margen <- data.frame(
  sesion = levels(datos$sesion),
  p95_desv_m = tapply(datos$desv_m, datos$sesion, quantile, 0.95),
  max_desv_m = tapply(datos$desv_m, datos$sesion, max))
margen$margen_recomendado_m <- ceiling(max(margen$p95_desv_m) + tabla_metricas$RMSE[tabla_metricas$modelo == ganador])
guardar(margen, "opt_margen_geocerca.csv")

p <- ggplot(modelo_df, aes(disp_vent, fill = degradado)) +
  geom_histogram(bins = 40, alpha = 0.75, position = "identity") +
  geom_vline(xintercept = umbrales$umbral[umbrales$indicador == "disp_vent"], linetype = 2) +
  scale_fill_manual(values = c(no = "#1F4E79", si = "#C55A11"), name = "Desviacion > 2.5 m") +
  labs(x = "Dispersion de la ventana de 30 s (m)", y = "Numero de lecturas") + tema
figura(p, "fig12_umbral_alerta.png", 6, 3.6)

# =============================================================================
# 5. Trazabilidad de la sesion y resumen en consola
# =============================================================================
writeLines(capture.output(sessionInfo()), file.path(res_dir, "sessionInfo.txt"))
saveRDS(list(lm = m_lm, rf = m_rf, gbm = m_gbm, n_arboles = n_arboles), file.path(res_dir, "modelos.rds"))

options(width = 120, digits = 4)
cat("\n================ BLOQUE 1 ================\n")
print(bitacora, row.names = FALSE)
print(resumen, row.names = FALSE)
print(outliers, row.names = FALSE)
print(normalidad_u1, row.names = FALSE)
cat("Distancia entre centroides A-B (m):", round(dist_centroides_m, 2), "\n")
cat("\n================ BLOQUE 2 ================\n")
print(dependencia, row.names = FALSE)
print(ic_tabla, row.names = FALSE)
cat("\nH1:\n"); print(h1, row.names = FALSE)
cat("\nH2:\n"); print(h2, row.names = FALSE)
cat("\nH3:\n"); print(anova_tabla, row.names = FALSE); print(h3_medias, row.names = FALSE)
print(h3_efecto, row.names = FALSE); print(tukey, row.names = FALSE)
cat("\nSupuestos:\n"); print(supuestos, row.names = FALSE); print(homoced, row.names = FALSE)
cat("\n================ BLOQUE 3 ================\n")
print(particion, row.names = FALSE)
cat("VIF regresion multiple:\n"); print(round(vif, 2))
cat("Arboles GBM (CV por bloques):", n_arboles, "\n")
print(tabla_metricas, row.names = FALSE)
print(cv_resumen, row.names = FALSE)
cat("Modelo ganador (menor RMSE en prueba):", ganador, "\n")
print(importancia[, 1:3], row.names = FALSE)
cat("\n================ OPTIMIZACION ================\n")
print(reduccion, row.names = FALSE)
print(umbrales, row.names = FALSE)
print(margen, row.names = FALSE)
cat("\nListo. Resultados en resultados/, figuras en figuras/, datos en data/processed/\n")

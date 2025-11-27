################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: media_poblacional.r
# PROPÓSITO: Cálculo de la media poblacional
################################################################################

# ==============================================================================
# 1. INSTALACIÓN Y CARGA DE PAQUETES
# ==============================================================================

library(tidyverse)
library(binom)

# ==============================================================================
# 2. CARGAR DATOS
# ==============================================================================

# Cargar datos (asegúrate de tener el archivo en tu directorio de trabajo)
datos_limpios <- readRDS("datos_hollow_knight_limpios.rds")

# ==============================================================================
# 3. PARÁMETROS CONFIGURABLES
# ==============================================================================

nivel_conf_media <- 0.95   # Para la media de Health_Numeric
nivel_conf_prop  <- 0.95   # Para proporción de Dificultad == "Alto"

# ==============================================================================
# 4. UTILIDADES
# ==============================================================================

pct <- function(x, d = 2) paste0(round(100 * x, d), "%")

barra <- function(txt = "", ancho = 80) {
  cat(paste0("\n", paste(rep("=", ancho), collapse = ""), "\n",
             txt, "\n",
             paste(rep("=", ancho), collapse = ""), "\n"))
}

# ==============================================================================
# 5. INTERVALO DE CONFIANZA PARA LA MEDIA - Health_Numeric
# ==============================================================================

barra("A) MEDIA POBLACIONAL: Health_Numeric")

# Verificaciones básicas
if(!("Health_Numeric" %in% names(datos_limpios))) {
  stop("La variable 'Health_Numeric' no existe en el dataset.")
}

if(!is.numeric(datos_limpios$Health_Numeric)) {
  stop("La variable 'Health_Numeric' debe ser numérica.")
}

# Limpieza y parámetros estadísticos
x <- datos_limpios$Health_Numeric
x <- x[!is.na(x)]

n    <- length(x)
xbar <- mean(x)
s    <- sd(x)
se   <- s / sqrt(n)

alfa  <- 1 - nivel_conf_media
tcrit <- qt(1 - alfa/2, df = n - 1)

margen_error_media <- tcrit * se
ic_media <- c(xbar - margen_error_media, xbar + margen_error_media)

# Mostrar resultados
cat("Variable: Health_Numeric (puntos de salud por enemigo)\n")
cat(paste0("Nivel de confianza: ", nivel_conf_media * 100, "%\n"))
cat(paste0("n = ", n, "\n"))
cat(paste0("Media muestral (x̄) = ", round(xbar, 3), "\n"))
cat(paste0("Desv. estándar (s) = ", round(s, 3), "\n"))
cat(paste0("Error estándar (SE) = ", round(se, 3), "\n\n"))

cat("Intervalo de confianza (t-Student):\n")
cat(paste0("  Límite inferior = ", round(ic_media[1], 3), "\n"))
cat(paste0("  Límite superior = ", round(ic_media[2], 3), "\n\n"))

cat("Interpretación:\n")
cat(paste0(
  "Con un ", nivel_conf_media * 100, "% de confianza, ",
  "la media de puntos de salud de TODOS los enemigos en Hollow Knight ",
  "se encuentra entre ", round(ic_media[1], 3), " y ", round(ic_media[2], 3), ". ",
  "Esto refleja la incertidumbre de estimar la media poblacional a partir de la muestra; ",
  "si aumentáramos el nivel de confianza, el intervalo sería más amplio ",
  "(mayor confianza, menor precisión), y viceversa.\n"
))

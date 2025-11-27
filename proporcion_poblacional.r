################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: proporcion_poblacional.r
# PROPÓSITO: Cálculo de la proporción poblacional
################################################################################

# ==============================================================================
# 1. INSTALACIÓN Y CARGA DE PAQUETES
# ==============================================================================

library(tidyverse)
library(binom)

# ==============================================================================
# 2. CARGAR DATOS
# ==============================================================================

datos_limpios <- readRDS("datos_hollow_knight_limpios.rds")

# ==============================================================================
# 3. PARÁMETROS CONFIGURABLES
# ==============================================================================

nivel_conf_media <- 0.95 # Para la media de Health_Numeric
nivel_conf_prop <- 0.95 # Para la proporción de Dificultad == "Alto"

# ==============================================================================
# 4. UTILIDADES
# ==============================================================================

pct <- function(x, d = 2) paste0(round(100*x, d), "%")

barra <- function(txt = "", ancho = 80) {
  cat(paste0("\n", paste(rep("=", ancho), collapse = ""), "\n", txt, "\n",
             paste(rep("=", ancho), collapse = ""), "\n"))
}

# ==============================================================================
# 5. PROPORCIÓN POBLACIONAL - Dificultad == 'Alto'
# ==============================================================================
  
barra("B) PROPORCIÓN POBLACIONAL: Dificultad == 'Alto'")

# Verificación de existencia de variable
if(!("Dificultad" %in% names(datos_limpios))) {
  stop("La variable 'Dificultad' no existe en el dataset.")
}

# Filtrar valores no NA y contar éxitos
dif <- datos_limpios$Dificultad
dif <- dif[!is.na(dif)]

n_prop <- length(dif)
x_alt  <- sum(dif == "Alto")
phat   <- x_alt / n_prop

cat("Variable: Dificultad (categoría 'Alto')\n")
cat(paste0("Nivel de confianza: ", nivel_conf_prop * 100, "%\n"))
cat(paste0("n = ", n_prop, "\n"))
cat(paste0("x = ", x_alt, " (enemigos de alta dificultad)\n"))
cat(paste0("Proporción muestral (p̂) = ", round(phat, 4), " = ", pct(phat), "\n\n"))

# ------------------------------------------------------------------------------
# Método Normal (Wald) con corrección si n es grande
# ------------------------------------------------------------------------------
z_alpha <- qnorm(1 - (1 - nivel_conf_prop) / 2)
se_prop <- sqrt(phat * (1 - phat) / n_prop)
ic_prop_norm <- c(phat - z_alpha * se_prop, phat + z_alpha * se_prop)
ic_prop_norm <- pmin(pmax(ic_prop_norm, 0), 1)  # truncar entre 0 y 1 por seguridad

cat("Intervalo de confianza (Método Normal/Wald aprox.):\n")
cat(paste0("  Límite inferior = ", round(ic_prop_norm[1], 4), " = ", pct(ic_prop_norm[1]), "\n"))
cat(paste0("  Límite superior = ", round(ic_prop_norm[2], 4), " = ", pct(ic_prop_norm[2]), "\n\n"))

# ------------------------------------------------------------------------------
# Métodos recomendados (Wilson y Exacto)
# ------------------------------------------------------------------------------

wilson <- binom.confint(x = x_alt, n = n_prop, conf.level = nivel_conf_prop, methods = "wilson")
exacto <- binom.confint(x = x_alt, n = n_prop, conf.level = nivel_conf_prop, methods = "exact")

cat("Intervalo de confianza (Wilson):\n")
cat(paste0("  Límite inferior = ", round(wilson$lower, 4), " = ", pct(wilson$lower), "\n"))
cat(paste0("  Límite superior = ", round(wilson$upper, 4), " = ", pct(wilson$upper), "\n\n"))

cat("Intervalo de confianza (Exacto Clopper–Pearson):\n")
cat(paste0("  Límite inferior = ", round(exacto$lower, 4), " = ", pct(exacto$lower), "\n"))
cat(paste0("  Límite superior = ", round(exacto$upper, 4), " = ", pct(exacto$upper), "\n\n"))

# ------------------------------------------------------------------------------
# Interpretación
# ------------------------------------------------------------------------------

cat("Interpretación:\n")
cat(paste0(
  "Con un ", nivel_conf_prop * 100, "% de confianza, ",
  "la proporción de enemigos de ALTA dificultad en Hollow Knight ",
  "está entre ", pct(wilson$lower), " y ", pct(wilson$upper),
  " (método Wilson; recomendado por su buen desempeño con proporciones).\n",
  "Esto significa que, si repitiéramos el muestreo muchas veces y calculáramos ",
  "un intervalo de este tipo cada vez, aproximadamente el ",
  nivel_conf_prop * 100, "% de esos intervalos contendría la verdadera proporción poblacional.\n\n"
))

# ==============================================================================
# 6. NOTA SOBRE CONFIANZA VS. PRECISIÓN
# ==============================================================================

barra("NOTA: Confianza vs. Precisión")

cat(paste0(
  "• Subir el nivel de confianza (por ejemplo, de 90% a 99%) ensancha el intervalo: mayor confianza, menor precisión.\n",
  "• Bajar el nivel de confianza lo estrecha: menor confianza, mayor precisión.\n",
  "• Si el tamaño muestral aumenta, ambos intervalos tienden a ser más estrechos (mayor precisión).\n"
))

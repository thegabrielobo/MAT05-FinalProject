################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: diferencia_proporciones.r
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
# 5. DIFERENCIA DE PROPORCIONES POBLACIONALES
# ==============================================================================

# Enemigos de ALTA dificultad entre FUERTES vs NO FUERTES

cat("EJEMPLO 1: Proporción de Alta Dificultad en Enemigos FUERTES vs NO FUERTES\n")

# Calcular proporciones para cada grupo
# Grupo 1: Enemigos NO fuertes
n1 <- sum(datos_limpios$Es_Fuerte == "No")
x1 <- sum(datos_limpios$Es_Fuerte == "No" & datos_limpios$Dificultad == "Alto")
p1 <- x1 / n1

# Grupo 2: Enemigos FUERTES
n2 <- sum(datos_limpios$Es_Fuerte == "Sí")
x2 <- sum(datos_limpios$Es_Fuerte == "Sí" & datos_limpios$Dificultad == "Alto")
p2 <- x2 / n2

cat("Grupo 1 (Enemigos NO FUERTES):\n")
cat(paste("  - n =", n1, "\n"))
cat(paste("  - x =", x1, "(enemigos de alta dificultad)\n"))
cat(paste("  - p̂₁ =", round(p1, 4), "=", round(p1*100, 2), "%\n\n"))

cat("Grupo 2 (Enemigos FUERTES):\n")
cat(paste("  - n =", n2, "\n"))
cat(paste("  - x =", x2, "(enemigos de alta dificultad)\n"))
cat(paste("  - p̂₂ =", round(p2, 4), "=", round(p2*100, 2), "%\n\n"))

# Diferencia
dif_obs1 <- p2 - p1
cat(paste("Diferencia observada (p̂₂ - p̂₁) =", round(dif_obs1, 4), 
          "=", round(dif_obs1*100, 2), "%\n\n"))

# Intervalo de confianza
nivel_conf <- 0.95
z_alpha <- qnorm(1 - (1-nivel_conf)/2)

se_dif1 <- sqrt((p1*(1-p1)/n1) + (p2*(1-p2)/n2))
margen_error1 <- z_alpha * se_dif1

ic_inferior1 <- dif_obs1 - margen_error1
ic_superior1 <- dif_obs1 + margen_error1

cat(paste("Intervalo de confianza al", nivel_conf*100, "%\n"))
cat(paste("  - Límite inferior:", round(ic_inferior1, 4), "=", round(ic_inferior1*100, 2), "%\n"))
cat(paste("  - Límite superior:", round(ic_superior1, 4), "=", round(ic_superior1*100, 2), "%\n\n"))

# Interpretación
cat("INTERPRETACIÓN:\n")
if (ic_inferior1 > 0) {
  cat("Como el intervalo es completamente positivo, hay evidencia de que\n")
  cat("los enemigos FUERTES tienen MAYOR proporción de alta dificultad.\n\n")
} else if (ic_superior1 < 0) {
  cat("Como el intervalo es completamente negativo, hay evidencia de que\n")
  cat("los enemigos NO FUERTES tienen MAYOR proporción de alta dificultad.\n\n")
} else {
  cat("Como el intervalo no es significante, NO hay evidencia suficiente\n")
  cat("de diferencia significativa entre los grupos.\n\n")
}

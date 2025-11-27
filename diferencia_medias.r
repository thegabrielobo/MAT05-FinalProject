################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: diferencia_medias.r
# PROPÓSITO: IC para Diferencia de Medias (Welch) - Health_Numeric por Rango_Salud
################################################################################

# ==============================================================================
# 1. CARGA DE PAQUETES Y CONFIGURACIÓN
# ==============================================================================

library(tidyverse)

# Parámetro ajustable
nivel_conf_dif <- 0.95

# ==============================================================================
# 2. UTILIDADES DE IMPRESIÓN
# ==============================================================================

pct <- function(x, d = 2) paste0(round(100*x, d), "%")
num <- function(x, d = 3) round(x, d)
barra <- function(txt = "", ancho = 80) {
  cat(paste0("\n", paste(rep("=", ancho), collapse = ""), "\n", txt, "\n",
             paste(rep("=", ancho), collapse = ""), "\n"))
}

# ==============================================================================
# 3. CARGAR DATOS
# ==============================================================================

# Cargar datos
datos_limpios <- readRDS("datos_hollow_knight_limpios.rds")

# ==============================================================================
# 4. VERIFICACIONES Y PREPARACIÓN DE DATOS
# ==============================================================================

# Verificaciones básicas
stopifnot("Health_Numeric" %in% names(datos_limpios))
if (!is.numeric(datos_limpios$Health_Numeric)) {
  stop("La variable 'Health_Numeric' debe ser numérica.")
}

# Si no existe Rango_Salud o faltan niveles, lo construimos
if (!("Rango_Salud" %in% names(datos_limpios)) ||
    !all(c("1-20", "51-100") %in% unique(na.omit(datos_limpios$Rango_Salud)))) {
  
  datos_limpios <- datos_limpios %>%
    mutate(
      Rango_Salud = case_when(
        !is.na(Health_Numeric) & Health_Numeric >= 1 & Health_Numeric <= 20 ~ "1-20",
        !is.na(Health_Numeric) & Health_Numeric >= 21 & Health_Numeric <= 50 ~ "21-50",
        !is.na(Health_Numeric) & Health_Numeric >= 51 & Health_Numeric <= 100 ~ "51-100",
        TRUE ~ NA_character_
      )
    )
}

# ==============================================================================
# 5. SELECCIÓN DE GRUPOS Y ESTADÍSTICOS
# ==============================================================================

# Filtrar los dos grupos objetivo
g1_lab <- "1-20"
g2_lab <- "51-100"

x1 <- datos_limpios %>%
  filter(Rango_Salud == g1_lab) %>%
  pull(Health_Numeric) %>% na.omit()

x2 <- datos_limpios %>%
  filter(Rango_Salud == g2_lab) %>%
  pull(Health_Numeric) %>% na.omit()

# Chequeos de tamaño muestral
if (length(x1) < 2 || length(x2) < 2) {
  stop("Alguno de los grupos tiene menos de 2 observaciones. No se puede calcular IC de Welch.")
}

# Estadísticos por grupo
n1 <- length(x1); n2 <- length(x2)
m1 <- mean(x1);   m2 <- mean(x2)
s1 <- sd(x1);     s2 <- sd(x2)

# ==============================================================================
# 6. CÁLCULO DEL INTERVALO DE CONFIANZA (MÉTODO WELCH)
# ==============================================================================

# Diferencia (medio-alto - bajo)
dif_obs <- m2 - m1

# Error estándar y gl de Welch
se_dif <- sqrt( (s1^2/n1) + (s2^2/n2) )
df_welch <- ( (s1^2/n1 + s2^2/n2)^2 ) /
  ( ((s1^2/n1)^2)/(n1-1) + ((s2^2/n2)^2)/(n2-1) )

alfa <- 1 - nivel_conf_dif
tcrit <- qt(1 - alfa/2, df = df_welch)

margen_error <- tcrit * se_dif
ic_inf <- dif_obs - margen_error
ic_sup <- dif_obs + margen_error

# ==============================================================================
# 7. RESULTADOS - DIFERENCIA DE MEDIAS
# ==============================================================================

# Impresión de resultados
barra("DIFERENCIA ENTRE MEDIAS: Health_Numeric por Rango_Salud (Welch)")

cat("Variable: Health_Numeric\n")
cat(paste0("Grupos: ", g1_lab, " vs ", g2_lab, "\n"))
cat(paste0("Nivel de confianza: ", nivel_conf_dif*100, "%\n\n"))

cat("Estadísticos por grupo:\n")
cat(paste0("  ", g1_lab, ": n = ", n1, ", media = ", num(m1), ", s = ", num(s1), "\n"))
cat(paste0("  ", g2_lab, ": n = ", n2, ", media = ", num(m2), ", s = ", num(s2), "\n\n"))

cat("IC de la diferencia de medias (", g2_lab, " - ", g1_lab, ") usando Welch:\n", sep = "")
cat(paste0("  Límite inferior: ", num(ic_inf), " puntos\n"))
cat(paste0("  Límite superior: ", num(ic_sup), " puntos\n"))
cat(paste0("  Diferencia observada (x̄_", g2_lab, " - x̄_", g1_lab, ") = ", num(dif_obs), " puntos\n\n"))

# (Opcional) Validación con t.test de Welch
tt <- t.test(x2, x1, var.equal = FALSE, conf.level = nivel_conf_dif)
cat("Validación (t.test Welch):\n")
cat(paste0("  IC ", nivel_conf_dif*100, "%: [", num(tt$conf.int[1]), ", ", num(tt$conf.int[2]), "]\n"))
cat(paste0("  Diferencia estimada (m2 - m1): ", num(diff(rev(tt$estimate))), " puntos\n"))  # mean(x2)-mean(x1)

# Nota breve de interpretación automática (opcional)
cat("\nInterpretación automática (breve):\n")
if (ic_inf > 0) {
  cat("  El intervalo es completamente positivo: el rango 51-100 tiene mayor media de salud que 1-20.\n")
} else if (ic_sup < 0) {
  cat("  El intervalo es completamente negativo: el rango 1-20 tiene menor media de salud que 51-100 (equiv., 51-100 es mayor).\n")
} else {
  cat("  El intervalo incluye 0: no hay evidencia suficiente de diferencia significativa de medias entre los rangos.\n")
}

cat("\nEl intervalo es completamente positivo: el rango 51-100 tiene mayor media de salud que 1-20.\n")

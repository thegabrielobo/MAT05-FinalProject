################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: pruebas_hipotesis.r
# PROPÓSITO: Pruebas de hipótesis - Diferencia de medias y proporciones
################################################################################

# ==============================================================================
# 1. CARGA DE DATOS
# ==============================================================================

cat("================================================================================\n")
cat("  PRUEBAS DE HIPÓTESIS - HOLLOW KNIGHT\n")
cat("================================================================================\n\n")

df <- read.csv("datos_hollow_knight_limpios.csv", stringsAsFactors = FALSE)

# Chequeo rápido de estructura
# str(df)

# ==============================================================================
# 2. PRUEBA 1: DIFERENCIA DE MEDIAS - GEO (Bajo vs Medio)
# ==============================================================================

cat("================================================================================\n")
cat("# PRUEBA 1: DIFERENCIA DE MEDIAS (GEO)\n")
cat("# Dificultad: 'Bajo' vs 'Medio'\n")
cat("================================================================================\n\n")

# ------------------------------------------------------------------------------
# Paso 1: Planteamiento de hipótesis
# ------------------------------------------------------------------------------
cat("Paso 1: Hipótesis\n")
cat("H0: μ_Bajo = μ_Medio\n")
cat("H1: μ_Bajo ≠ μ_Medio\n\n")

# ------------------------------------------------------------------------------
# Paso 2: Selección del estadístico
# ------------------------------------------------------------------------------
cat("Paso 2: Estadístico de prueba\n")
cat("- Se utiliza prueba t de Welch (dos muestras independientes,\n")
cat("  varianzas y tamaños de muestra posiblemente distintos).\n\n")

# ------------------------------------------------------------------------------
# Preparación de datos
# ------------------------------------------------------------------------------
geo_bajo  <- subset(df, Dificultad == "Bajo")$Geo_Numeric
geo_medio <- subset(df, Dificultad == "Medio")$Geo_Numeric

# Eliminar NA por seguridad
geo_bajo  <- geo_bajo[!is.na(geo_bajo)]
geo_medio <- geo_medio[!is.na(geo_medio)]

# ------------------------------------------------------------------------------
# Paso 3: Cálculo del estadístico t (manual)
# ------------------------------------------------------------------------------
cat("Paso 3: Cálculo del estadístico t (manual)\n")

# Estadísticos básicos
m_bajo  <- mean(geo_bajo)
m_medio <- mean(geo_medio)

s2_bajo  <- var(geo_bajo)
s2_medio <- var(geo_medio)

n_bajo  <- length(geo_bajo)
n_medio <- length(geo_medio)

t_calc <- (m_bajo - m_medio) / sqrt(s2_bajo/n_bajo + s2_medio/n_medio)

cat(sprintf("Media (Bajo):  %.4f\n", m_bajo))
cat(sprintf("Media (Medio): %.4f\n", m_medio))
cat(sprintf("Varianza (Bajo):  %.4f\n", s2_bajo))
cat(sprintf("Varianza (Medio): %.4f\n", s2_medio))
cat(sprintf("n (Bajo):  %d\n", n_bajo))
cat(sprintf("n (Medio): %d\n", n_medio))
cat(sprintf("t calculado (Welch): %.4f\n\n", t_calc))

# ------------------------------------------------------------------------------
# Paso 4: Valor crítico
# ------------------------------------------------------------------------------
cat("Paso 4: Valor crítico (α = 0.05, prueba bilateral)\n")

alpha <- 0.05

# Grados de libertad de Welch
df_welch <- ( (s2_bajo/n_bajo + s2_medio/n_medio)^2 ) /
  ( (s2_bajo/n_bajo)^2/(n_bajo-1) + (s2_medio/n_medio)^2/(n_medio-1) )

t_critico <- qt(1 - alpha/2, df = df_welch)

cat(sprintf("Grados de libertad (Welch): %.4f\n", df_welch))
cat(sprintf("Valor crítico t (±): ±%.4f\n\n", t_critico))

# ------------------------------------------------------------------------------
# Paso 5: Decisión y conclusión
# ------------------------------------------------------------------------------
cat("Paso 5: Decisión\n")

if (abs(t_calc) > t_critico) {
  cat("Decisión: |t_calc| > |t_critico| → Se rechaza H0.\n")
  cat("Conclusión: Existe evidencia estadística de que el Geo promedio\n")
  cat("es diferente entre enemigos de dificultad 'Bajo' y 'Medio'.\n\n")
} else {
  cat("Decisión: |t_calc| ≤ |t_critico| → No se rechaza H0.\n")
  cat("Conclusión: NO hay evidencia estadística suficiente para afirmar\n")
  cat("que el Geo promedio sea diferente entre enemigos de dificultad\n")
  cat("'Bajo' y 'Medio'. Las diferencias observadas pueden atribuirse\n")
  cat("a la variabilidad muestral.\n\n")
}

# ------------------------------------------------------------------------------
# Validación con t.test de R
# ------------------------------------------------------------------------------
cat("Validación con t.test() de R:\n")
resultado_t <- t.test(geo_bajo, geo_medio,
                      alternative = "two.sided",
                      var.equal = FALSE)
print(resultado_t)
cat("\n\n")

# ==============================================================================
# 3. PRUEBA 2: DIFERENCIA DE PROPORCIONES - Enemigos FUERTES (Medio vs Alto)
# ==============================================================================

cat("================================================================================\n")
cat("# PRUEBA 2: DIFERENCIA DE PROPORCIONES\n")
cat("# Proporción de enemigos FUERTES\n")
cat("# Dificultad: 'Medio' vs 'Alto'\n")
cat("================================================================================\n\n")

# ------------------------------------------------------------------------------
# Paso 1: Planteamiento de hipótesis
# ------------------------------------------------------------------------------
cat("Paso 1: Hipótesis\n")
cat("H0: p_Medio = p_Alto\n")
cat("H1: p_Medio ≠ p_Alto\n\n")

# ------------------------------------------------------------------------------
# Paso 2: Selección del estadístico
# ------------------------------------------------------------------------------
cat("Paso 2: Estadístico de prueba\n")
cat("- Se utiliza prueba z para diferencia de proporciones.\n")
cat("- Variable dicotómica: Es_Fuerte (Sí / No).\n\n")

# ------------------------------------------------------------------------------
# Preparación de datos
# ------------------------------------------------------------------------------
medios <- subset(df, Dificultad == "Medio")$Es_Fuerte
altos  <- subset(df, Dificultad == "Alto")$Es_Fuerte

# Convertimos a 1/0
medios_bin <- ifelse(medios == "Sí", 1, 0)
altos_bin  <- ifelse(altos  == "Sí", 1, 0)

# ------------------------------------------------------------------------------
# Paso 3: Cálculo del estadístico z (manual)
# ------------------------------------------------------------------------------
cat("Paso 3: Cálculo del estadístico z (manual)\n")

p_med <- mean(medios_bin)
p_alt <- mean(altos_bin)

n_med <- length(medios_bin)
n_alt <- length(altos_bin)

# Proporción combinada (pooled)
p_pool <- (sum(medios_bin) + sum(altos_bin)) / (n_med + n_alt)

z_calc <- (p_med - p_alt) / sqrt(p_pool * (1 - p_pool) * (1/n_med + 1/n_alt))

cat(sprintf("Proporción de FUERTES (Medio): %.4f (%.2f%%)\n", p_med, p_med*100))
cat(sprintf("Proporción de FUERTES (Alto):  %.4f (%.2f%%)\n", p_alt, p_alt*100))
cat(sprintf("Proporción combinada (pooled): %.4f\n", p_pool))
cat(sprintf("n (Medio): %d\n", n_med))
cat(sprintf("n (Alto):  %d\n", n_alt))
cat(sprintf("z calculado: %.4f\n\n", z_calc))

# ------------------------------------------------------------------------------
# Paso 4: Valor crítico
# ------------------------------------------------------------------------------
cat("Paso 4: Valor crítico (α = 0.05, prueba bilateral)\n")

z_crit <- qnorm(1 - alpha/2)
cat(sprintf("Valor crítico z (±): ±%.4f\n\n", z_crit))

# ------------------------------------------------------------------------------
# Paso 5: Decisión y conclusión
# ------------------------------------------------------------------------------
cat("Paso 5: Decisión\n")

if (abs(z_calc) > z_crit) {
  cat("Decisión: |z_calc| > |z_crit| → Se rechaza H0.\n")
  cat("Conclusión: Existe evidencia estadística de que la proporción de\n")
  cat("enemigos FUERTES es diferente entre dificultad 'Medio' y 'Alto'.\n")
  cat("En particular, uno de los niveles muestra una mayor presencia de\n")
  cat("enemigos fuertes, lo que refleja un aumento real de dificultad.\n\n")
} else {
  cat("Decisión: |z_calc| ≤ |z_crit| → No se rechaza H0.\n")
  cat("Conclusión: NO hay evidencia estadística suficiente para afirmar\n")
  cat("que la proporción de enemigos FUERTES sea diferente entre\n")
  cat("dificultad 'Medio' y 'Alto'. Las diferencias observadas podrían\n")
  cat("deberse al azar.\n\n")
}

# ------------------------------------------------------------------------------
# Validación con prop.test() de R
# ------------------------------------------------------------------------------
cat("Validación con prop.test() de R:\n")

x <- c(sum(medios_bin), sum(altos_bin))  # éxitos
n <- c(n_med, n_alt)                     # tamaños

resultado_prop <- prop.test(x, n, correct = FALSE)
print(resultado_prop)

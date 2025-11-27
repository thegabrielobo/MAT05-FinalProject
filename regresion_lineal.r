################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: regresion_lineal.r
# PROPÓSITO: Análisis de regresión lineal entre Health_Numeric y Geo_Numeric
################################################################################

# ==============================================================================
# 1. INSTALACIÓN Y CARGA DE PAQUETES
# ==============================================================================

library(tidyverse)
library(ggplot2)
library(readxl)

# ==============================================================================
# 2. CARGAR Y PREPARAR DATOS
# ==============================================================================

# Cargar datos
datos_originales <- read_excel("dataset.xlsx")
datos_limpios <- datos_originales%>%
	mutate(
	Health_Numeric = as.numeric(Health),
	Geo_Numeric = as.numeric(Geo)
	)%>%
	filter(!is.na(Health_Numeric) & !is.na(Geo_Numeric))
	
	
x <- datos_limpios$Health_Numeric
y <- datos_limpios$Geo_Numeric

# ==============================================================================
# 3. VARIABLES SELECCIONADAS Y ESTADÍSTICAS DESCRIPTIVAS
# ==============================================================================

cat("a. VARIABLES SELECCIONADAS:\n")
cat("Variable INDEPENDIENTE (X): Health_Numeric\n")
cat("Variable DEPENDIENTE (Y): Geo_Numeric\n")
cat(paste("n =", length(x), "\n\n"))

cat("Estadísticas Descriptivas:\n")
cat("Health (X):", "Media:", round(mean(x), 2), "| SD:", round(sd(x), 2), 
    "| Rango: [", min(x), ",", max(x), "]\n")
cat("Geo (Y):", "Media:", round(mean(y), 2), "| SD:", round(sd(y), 2), 
    "| Rango: [", min(y), ",", max(y), "]\n\n")

# ==============================================================================
# 4. MODELO DE REGRESIÓN LINEAL
# ==============================================================================

modelo <- lm(Geo_Numeric ~ Health_Numeric, data = datos_limpios)
coeficientes <- coef(modelo)
intercepto <- coeficientes[1]
pendiente <- coeficientes[2]

cat("b. ECUACIÓN DE REGRESIÓN:\n")
cat(sprintf("ŷ = %.4f + %.4f * x\n\n", intercepto, pendiente))

# ==============================================================================
# 5. GRÁFICOS DE DISPERSIÓN Y REGRESIÓN
# ==============================================================================

# Gráfico 1: Diagrama de dispersión inicial
p1 <- ggplot(datos_limpios, aes(x = Health_Numeric, y = Geo_Numeric)) +
  geom_point(color = "darkblue", alpha = 0.6, size = 3) +
  labs(title = "Diagrama de Dispersión: Geo vs Health",
       x = "Health (Puntos de Salud)",
       y = "Geo (Moneda Otorgada)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p1)
ggsave("01_dispersion_inicial.png", p1, width = 10, height = 7, dpi = 300)

# Gráfico 2: Modelo de regresión con línea ajustada
p2 <- ggplot(datos_limpios, aes(x = Health_Numeric, y = Geo_Numeric)) +
  geom_point(color = "darkblue", alpha = 0.6, size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "red", fill = "pink", 
              alpha = 0.3, linewidth = 1.2) +
  labs(title = "Modelo de Regresión Lineal: Geo vs Health",
       subtitle = sprintf("ŷ = %.2f + %.2f*x", intercepto, pendiente),
       x = "Health (Puntos de Salud)",
       y = "Geo (Moneda Otorgada)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p2)
ggsave("02_regresion_con_linea.png", p2, width = 10, height = 7, dpi = 300)

cat("Tipo de correlación:", ifelse(pendiente > 0, "POSITIVA", "NEGATIVA"), "\n\n")

# ==============================================================================
# 6. COEFICIENTE DE DETERMINACIÓN Y CORRELACIÓN
# ==============================================================================

r_cuadrado <- summary(modelo)$r.squared
r_cuadrado_ajustado <- summary(modelo)$adj.r.squared
correlacion <- cor(x, y)

cat("c. COEFICIENTES:\n")
cat(sprintf("R² = %.4f (%.2f%% de variabilidad explicada)\n", 
            r_cuadrado, r_cuadrado * 100))
cat(sprintf("R² ajustado = %.4f\n", r_cuadrado_ajustado))
cat(sprintf("r = %.4f\n\n", correlacion))

# ==============================================================================
# 7. INTERVALOS DE CONFIANZA PARA LOS COEFICIENTES
# ==============================================================================

ic_coeficientes <- confint(modelo, level = 0.95)

cat("d. INTERVALOS DE CONFIANZA AL 95%:\n")
cat(sprintf("B₀ (Intersecto): %.4f | IC: [%.4f, %.4f]\n", 
            intercepto, ic_coeficientes[1,1], ic_coeficientes[1,2]))
cat(sprintf("B₁ (Pendiente): %.4f | IC: [%.4f, %.4f]\n\n", 
            pendiente, ic_coeficientes[2,1], ic_coeficientes[2,2]))

# Gráfico de intervalos de confianza
df_ic <- data.frame(
  Coeficiente = c("Intersecto (B₀)", "Pendiente (B₁)"),
  Estimacion = c(intercepto, pendiente),
  IC_Inferior = c(ic_coeficientes[1,1], ic_coeficientes[2,1]),
  IC_Superior = c(ic_coeficientes[1,2], ic_coeficientes[2,2])
)

p3 <- ggplot(df_ic, aes(x = Coeficiente, y = Estimacion)) +
  geom_point(size = 4, color = "darkblue") +
  geom_errorbar(aes(ymin = IC_Inferior, ymax = IC_Superior),
                width = 0.2, size = 1, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(title = "Intervalos de Confianza al 95% para los Coeficientes",
       x = "", y = "Valor del Coeficiente") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p3)
ggsave("03_intervalos_confianza_coeficientes.png", p3, width = 10, height = 6, dpi = 300)

# ==============================================================================
# 8. PRUEBAS DE HIPÓTESIS
# ==============================================================================

resumen <- summary(modelo)
coef_tabla <- resumen$coefficients

cat("e. PRUEBAS DE HIPÓTESIS (α = 0.05):\n\n")

cat("PRUEBA 1: H₀: B₀ = 0\n")
cat(sprintf("t = %.4f | p-value = %.6f\n", 
            coef_tabla[1, "t value"], coef_tabla[1, "Pr(>|t|)"]))
cat(ifelse(coef_tabla[1, "Pr(>|t|)"] < 0.05, 
           "Decisión: RECHAZAR H₀\n\n", "Decisión: NO RECHAZAR H₀\n\n"))

cat("PRUEBA 2: H₀: B₁ = 0\n")
cat(sprintf("t = %.4f | p-value = %.6f\n", 
            coef_tabla[2, "t value"], coef_tabla[2, "Pr(>|t|)"]))
cat(ifelse(coef_tabla[2, "Pr(>|t|)"] < 0.05, 
           "Decisión: RECHAZAR H₀\n\n", "Decisión: NO RECHAZAR H₀\n\n"))

# ==============================================================================
# 9. PREDICCIONES CON INTERVALOS DE CONFIANZA Y PREDICCIÓN
# ==============================================================================

valores_health <- c(10, 25, 50, 75, 100, 150, 200)

pred_conf <- predict(modelo, 
                     newdata = data.frame(Health_Numeric = valores_health),
                     interval = "confidence", level = 0.95)

pred_pred <- predict(modelo, 
                     newdata = data.frame(Health_Numeric = valores_health),
                     interval = "prediction", level = 0.95)

tabla_pred <- data.frame(
  Health = valores_health,
  Geo_Estimado = pred_conf[, "fit"],
  IC_Conf_Inf = pred_conf[, "lwr"],
  IC_Conf_Sup = pred_conf[, "upr"],
  IC_Pred_Inf = pred_pred[, "lwr"],
  IC_Pred_Sup = pred_pred[, "upr"]
)

cat("f. PREDICCIONES:\n")
print(tabla_pred, row.names = FALSE)
cat("\n")

# Gráfico de predicciones con intervalos
df_pred <- data.frame(
  Health = valores_health,
  Geo_Est = pred_pred[, "fit"],
  IC_Inf = pred_pred[, "lwr"],
  IC_Sup = pred_pred[, "upr"]
)

p4 <- ggplot(datos_limpios, aes(x = Health_Numeric, y = Geo_Numeric)) +
  geom_point(alpha = 0.4, size = 2, color = "gray50") +
  geom_line(data = df_pred, aes(x = Health, y = Geo_Est), 
            color = "red", size = 1.2) +
  geom_ribbon(data = df_pred, aes(x = Health, y = Geo_Est, 
                                  ymin = IC_Inf, ymax = IC_Sup),
              fill = "red", alpha = 0.2) +
  geom_point(data = df_pred, aes(x = Health, y = Geo_Est),
             color = "red", size = 4, shape = 18) +
  labs(title = "Predicciones con Intervalos de Predicción al 95%",
       x = "Health (Puntos de Salud)",
       y = "Geo (Moneda Otorgada)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p4)
ggsave("04_predicciones_con_intervalos.png", p4, width = 12, height = 7, dpi = 300)

# ==============================================================================
# 10. RESUMEN FINAL
# ==============================================================================

cat("RESUMEN:\n")
cat(sprintf("Ecuación: ŷ = %.4f + %.4f*x\n", intercepto, pendiente))
cat(sprintf("R² = %.4f | r = %.4f | Error estándar = %.4f\n", 
            r_cuadrado, correlacion, resumen$sigma))
cat("Archivos generados: 01-04 .png\n")

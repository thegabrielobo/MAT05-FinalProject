################################################################################
# PROYECTO: Análisis Estadístico - Hollow Knight Combat Dataset
# CURSO: Probabilidad y Estadística 2 (MAT-05)
# ARCHIVO: setup_hollow_knight.R
# PROPÓSITO: Configuración inicial y carga del dataset (CON VARIABLE GEO)
################################################################################

# ==============================================================================
# 1. INSTALACIÓN Y CARGA DE PAQUETES NECESARIOS
# ==============================================================================

# Lista de paquetes necesarios
paquetes <- c("readxl",      # Para leer archivos Excel
              "tidyverse",   # Colección de paquetes para análisis de datos
              "ggplot2",     # Para gráficos avanzados
              "dplyr",       # Manipulación de datos
              "binom",       # Intervalos de confianza para proporciones
              "nortest")     # Pruebas de normalidad

# Instalar paquetes que no estén instalados
paquetes_nuevos <- paquetes[!(paquetes %in% installed.packages()[,"Package"])]
if(length(paquetes_nuevos)) install.packages(paquetes_nuevos)

# Cargar todos los paquetes
invisible(lapply(paquetes, library, character.only = TRUE))

cat("✓ Todos los paquetes cargados exitosamente\n\n")

# ==============================================================================
# 2. CONFIGURACIÓN DEL DIRECTORIO DE TRABAJO
# ==============================================================================

# Establecer directorio de trabajo (MODIFICAR SEGÚN TU COMPUTADORA)
setwd("C:/Users/danib/Documents/ProyectoEstadistica")

# Verificar directorio actual
cat("Directorio de trabajo actual:\n")
cat(getwd(), "\n\n")

# ==============================================================================
# 3. CARGAR EL DATASET
# ==============================================================================

cat("Cargando dataset de Hollow Knight...\n")

# Ruta al archivo Excel
ruta_archivo <- "dataset.xlsx"

# Cargar el dataset
datos_originales <- read_excel(ruta_archivo)

cat("✓ Dataset cargado exitosamente\n\n")

# ==============================================================================
# 4. EXPLORACIÓN INICIAL DEL DATASET
# ==============================================================================

cat("================================================================================\n")
cat("EXPLORACIÓN INICIAL DEL DATASET\n")
cat("================================================================================\n\n")

# Dimensiones
cat("Dimensiones del dataset:\n")
cat(paste("  - Filas (enemigos):", nrow(datos_originales), "\n"))
cat(paste("  - Columnas (variables):", ncol(datos_originales), "\n\n"))

# Estructura
cat("Estructura del dataset:\n")
str(datos_originales)
cat("\n")

# Primeras filas
cat("Primeras 10 filas del dataset:\n")
print(head(datos_originales, 10))
cat("\n")

# Nombres de columnas
cat("Nombres de las columnas:\n")
print(names(datos_originales))
cat("\n")

# ==============================================================================
# 5. LIMPIEZA Y PREPARACIÓN DE DATOS
# ==============================================================================

cat("================================================================================\n")
cat("LIMPIEZA Y PREPARACIÓN DE DATOS\n")
cat("================================================================================\n\n")

# Crear una copia para trabajar
datos <- datos_originales

# Verificar valores faltantes
cat("Valores faltantes por columna:\n")
print(colSums(is.na(datos)))
cat("\n")

# Verificar valores únicos en la columna Health
cat("Valores únicos en la columna Health:\n")
print(table(datos$Health, useNA = "always"))
cat("\n")

# La columna Health tiene algunos valores como "—" que necesitan limpieza
# Convertir "—" y valores no numéricos a NA
datos$Health_Numeric <- as.numeric(datos$Health)

# Convertir Geo a numérico también (por si tiene valores no numéricos)
datos$Geo_Numeric <- as.numeric(datos$Geo)

# Ver cuántos valores no se pudieron convertir
cat("Valores que no se pudieron convertir a numérico en Health:\n")
valores_no_numericos_health <- datos[is.na(datos$Health_Numeric) & !is.na(datos$Health), ]
print(valores_no_numericos_health)
cat("\n")

cat("Valores que no se pudieron convertir a numérico en Geo:\n")
valores_no_numericos_geo <- datos[is.na(datos$Geo_Numeric) & !is.na(datos$Geo), ]
print(valores_no_numericos_geo)
cat("\n")

# Eliminar filas con Health NA para los análisis numéricos
datos_limpios <- datos %>%
  filter(!is.na(Health_Numeric))

cat(paste("Datos después de la limpieza:", nrow(datos_limpios), "enemigos\n\n"))

# ==============================================================================
# 6. CREAR VARIABLES ADICIONALES PARA EL ANÁLISIS
# ==============================================================================

cat("================================================================================\n")
cat("CREACIÓN DE VARIABLES ADICIONALES\n")
cat("================================================================================\n\n")

# Variable categórica: Nivel de dificultad basado en Health
datos_limpios <- datos_limpios %>%
  mutate(
    Dificultad = case_when(
      Health_Numeric <= 10 ~ "Bajo",
      Health_Numeric > 10 & Health_Numeric <= 50 ~ "Medio",
      Health_Numeric > 50 ~ "Alto"
    ),
    Dificultad = factor(Dificultad, levels = c("Bajo", "Medio", "Alto")),
    
    # Variable binaria: Es enemigo fuerte?
    Es_Fuerte = ifelse(Health_Numeric > median(Health_Numeric), "Sí", "No"),
    Es_Fuerte = factor(Es_Fuerte),
    
    # Variable categórica: Rango de salud
    Rango_Salud = case_when(
      Health_Numeric <= 20 ~ "1-20",
      Health_Numeric > 20 & Health_Numeric <= 50 ~ "21-50",
      Health_Numeric > 50 & Health_Numeric <= 100 ~ "51-100",
      Health_Numeric > 100 ~ "101+"
    ),
    Rango_Salud = factor(Rango_Salud, levels = c("1-20", "21-50", "51-100", "101+")),
    

  )

cat("Variables creadas:\n")
cat("  - Health_Numeric: Salud como variable numérica\n")
cat("  - Geo_Numeric: Geo como variable numérica\n")
cat("  - Dificultad: Categorización en Bajo/Medio/Alto\n")
cat("  - Es_Fuerte: Binaria basada en la mediana\n")
cat("  - Rango_Salud: Rangos de salud\n\n")

# Resumen de las nuevas variables
cat("Distribución de Dificultad:\n")
print(table(datos_limpios$Dificultad))
cat("\n")

cat("Distribución de Es_Fuerte:\n")
print(table(datos_limpios$Es_Fuerte))
cat("\n")

cat("Distribución de Rango_Salud:\n")
print(table(datos_limpios$Rango_Salud))
cat("\n")

# ==============================================================================
# 7. ESTADÍSTICAS DESCRIPTIVAS
# ==============================================================================

cat("================================================================================\n")
cat("ESTADÍSTICAS DESCRIPTIVAS\n")
cat("================================================================================\n\n")

# Para la variable Health_Numeric
cat("Estadísticas de Health (Puntos de Salud):\n")
cat(paste("  - Media:", round(mean(datos_limpios$Health_Numeric), 2), "\n"))
cat(paste("  - Mediana:", median(datos_limpios$Health_Numeric), "\n"))
cat(paste("  - Desviación estándar:", round(sd(datos_limpios$Health_Numeric), 2), "\n"))
cat(paste("  - Mínimo:", min(datos_limpios$Health_Numeric), "\n"))
cat(paste("  - Máximo:", max(datos_limpios$Health_Numeric), "\n"))
cat(paste("  - Q1:", quantile(datos_limpios$Health_Numeric, 0.25), "\n"))
cat(paste("  - Q3:", quantile(datos_limpios$Health_Numeric, 0.75), "\n"))
cat("\n")

# Para la variable Geo_Numeric
cat("Estadísticas de Geo (Monedas que da el enemigo):\n")
cat(paste("  - Media:", round(mean(datos_limpios$Geo_Numeric, na.rm = TRUE), 2), "\n"))
cat(paste("  - Mediana:", median(datos_limpios$Geo_Numeric, na.rm = TRUE), "\n"))
cat(paste("  - Desviación estándar:", round(sd(datos_limpios$Geo_Numeric, na.rm = TRUE), 2), "\n"))
cat(paste("  - Mínimo:", min(datos_limpios$Geo_Numeric, na.rm = TRUE), "\n"))
cat(paste("  - Máximo:", max(datos_limpios$Geo_Numeric, na.rm = TRUE), "\n"))
cat(paste("  - Q1:", quantile(datos_limpios$Geo_Numeric, 0.25, na.rm = TRUE), "\n"))
cat(paste("  - Q3:", quantile(datos_limpios$Geo_Numeric, 0.75, na.rm = TRUE), "\n"))
cat("\n")

# Resumen completo
cat("Resumen estadístico completo de Health:\n")
print(summary(datos_limpios$Health_Numeric))
cat("\n")

cat("Resumen estadístico completo de Geo:\n")
print(summary(datos_limpios$Geo_Numeric))
cat("\n")

# ==============================================================================
# 8. MOSTRAR GEO DE CADA ENEMIGO
# ==============================================================================

cat("================================================================================\n")
cat("GEO DE CADA ENEMIGO\n")
cat("================================================================================\n\n")

# Crear tabla con Name y Geo
tabla_geo <- datos_limpios %>%
  select(Name, Geo_Numeric) %>%
  arrange(desc(Geo_Numeric))

cat("Tabla de enemigos ordenados por Geo (de mayor a menor):\n\n")
print(tabla_geo, n = Inf)
cat("\n")

# Enemigos que dan más Geo
cat("Top 10 enemigos que dan más Geo:\n")
top_geo <- datos_limpios %>%
  select(Name, Health_Numeric, Geo_Numeric) %>%
  arrange(desc(Geo_Numeric)) %>%
  head(10)
print(top_geo)
cat("\n")

# ==============================================================================
# 9. GUARDAR DATOS PROCESADOS
# ==============================================================================

# Guardar el dataset limpio para uso posterior
saveRDS(datos_limpios, "datos_hollow_knight_limpios.rds")
write.csv(datos_limpios, "datos_hollow_knight_limpios.csv", row.names = FALSE)

cat("================================================================================\n")
cat("✓ CONFIGURACIÓN COMPLETADA EXITOSAMENTE\n")
cat("================================================================================\n\n")
cat("Archivos generados:\n")
cat("  - datos_hollow_knight_limpios.rds (formato R)\n")
cat("  - datos_hollow_knight_limpios.csv (formato CSV)\n\n")
cat("El objeto 'datos_limpios' está listo para análisis.\n")
cat("Ejecuta 'View(datos_limpios)' para ver el dataset en RStudio.\n\n")

# ==============================================================================
# 10. INFORMACIÓN PARA EL SIGUIENTE PASO
# ==============================================================================

cat("================================================================================\n")
cat("VARIABLES DISPONIBLES PARA EL AVANCE 2\n")
cat("================================================================================\n\n")
cat("Para los análisis requeridos, puedes usar:\n\n")
cat("1. Para intervalo de confianza de la MEDIA:\n")
cat("   - Health_Numeric (puntos de salud de los enemigos)\n")
cat("   - Geo_Numeric (monedas que da el enemigo)\n\n")
cat("2. Para intervalo de confianza de una PROPORCIÓN:\n")
cat("   - Proporción de enemigos fuertes (Es_Fuerte == 'Sí')\n")
cat("   - Proporción de enemigos de alta dificultad (Dificultad == 'Alto')\n\n")
cat("3. Para DIFERENCIA DE PROPORCIONES (dos grupos):\n")
cat("   - Comparar proporción de algo entre enemigos fuertes vs débiles\n")
cat("   - Comparar entre diferentes rangos de salud\n")
cat("   - Comparar rentabilidad entre diferentes niveles de dificultad\n\n")
cat("4. Para DIFERENCIA DE MEDIAS (dos grupos):\n")
cat("   - Comparar Health_Numeric entre dos grupos de dificultad\n")
cat("   - Comparar Health_Numeric entre enemigos fuertes y débiles\n")
cat("   - Comparar Geo_Numeric entre enemigos de diferentes dificultades\n\n")

# Mostrar el dataset automáticamente en RStudio si está disponible
if (interactive()) {
  View(datos_limpios)
  cat("✓ Dataset mostrado en el visor de RStudio\n")
}
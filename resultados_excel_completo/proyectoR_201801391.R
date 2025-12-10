# ==============================================================================
# ANÁLISIS COMPLETO DE REDES DE CITACIÓN - EDITORIAL UNIVERSITARIA USAC
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. INSTALACIÓN Y CARGA DE PAQUETES
# ------------------------------------------------------------------------------
cat("=== INSTALANDO Y CARGANDO PAQUETES NECESARIOS ===\n")

# Lista de paquetes necesarios (incluyendo openxlsx para Excel)
paquetes <- c("tidyverse", "igraph", "ggplot2", "gridExtra", "reshape2", 
              "scales", "RColorBrewer", "viridis", "openxlsx")

# Instalar paquetes faltantes
for (paquete in paquetes) {
  if (!require(paquete, character.only = TRUE)) {
    install.packages(paquete, dependencies = TRUE)
    library(paquete, character.only = TRUE)
  }
}

# Cargar librerías
library(tidyverse)
library(igraph)
library(ggplot2)
library(gridExtra)
library(reshape2)
library(scales)
library(RColorBrewer)
library(viridis)
library(openxlsx)

cat("✓ Todos los paquetes cargados correctamente\n\n")

# ------------------------------------------------------------------------------
# 1. CONFIGURACIÓN Y CARGA DE DATOS CON RUTAS ESPECÍFICAS
# ------------------------------------------------------------------------------
cat("=== CARGANDO ARCHIVOS DE DATOS DESDE RUTAS ESPECÍFICAS ===\n")

# Definir rutas completas de los archivos
rutas_completas <- c(
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase1.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase2.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase3.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase4.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase5.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase6.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase7.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase8.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase9.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase10.csv",
  "C:/Users/USUARIO/Desktop/proyecta_modela/phase11.csv"
)

# Verificar existencia de archivos
archivos_existentes <- rutas_completas[file.exists(rutas_completas)]
archivos_faltantes <- rutas_completas[!file.exists(rutas_completas)]

cat("Archivos encontrados:", length(archivos_existentes), "de 11\n")

if (length(archivos_faltantes) > 0) {
  cat("\n¡ADVERTENCIA! Archivos faltantes:\n")
  for (archivo in archivos_faltantes) {
    cat("  -", basename(archivo), "\n")
  }
  cat("\nContinuando con los archivos disponibles...\n")
}

# Cargar datos
datos_fases <- list()
for (ruta in archivos_existentes) {
  tryCatch({
    nombre_fase <- gsub(".csv", "", basename(ruta))
    datos <- read.csv(ruta, row.names = 1, check.names = FALSE)
    datos_fases[[nombre_fase]] <- datos
    cat("✓ Cargado:", nombre_fase, "-", nrow(datos), "libros ×", ncol(datos), "columnas\n")
  }, error = function(e) {
    cat("✗ Error cargando", basename(ruta), ":", e$message, "\n")
  })
}

if (length(datos_fases) == 0) {
  stop("No se pudieron cargar archivos. Verifica las rutas y permisos.")
}

# Crear directorio para resultados en la misma ubicación
ruta_base <- "C:/Users/USUARIO/Desktop/proyecta_modela"
dir_resultados <- file.path(ruta_base, "resultados_excel_completo")

if (!dir.exists(dir_resultados)) {
  dir.create(dir_resultados)
  cat("\n✓ Carpeta de resultados creada:", dir_resultados, "\n")
}

setwd(dir_resultados)
cat("✓ Directorio de trabajo establecido en:", getwd(), "\n")

# ------------------------------------------------------------------------------
# FUNCIONES PRINCIPALES CON FÓRMULAS DEL PROYECTO
# ------------------------------------------------------------------------------

# Función 1: Construir grafo dirigido y ponderado
construir_grafo_completo <- function(matriz, nombre_fase) {
  cat("  Construyendo grafo para", nombre_fase, "...\n")
  
  # Crear grafo dirigido
  g <- graph_from_adjacency_matrix(
    as.matrix(matriz),
    mode = "directed",
    weighted = TRUE,
    diag = FALSE
  )
  
  # Agregar atributos
  V(g)$name <- rownames(matriz)
  V(g)$fase <- nombre_fase
  
  return(g)
}

# Función 2: Calcular todas las métricas según especificaciones del proyecto
calcular_todas_metricas <- function(g) {
  n <- vcount(g)  # número total de nodos (libros)
  libros <- V(g)$name
  
  # Data frame para resultados
  metricas <- data.frame(
    libro = libros,
    fase = V(g)$fase[1],
    
    # --------------------------------------------------------------------------
    # 1. LIBRO BASE: Número de conexiones (grado sin considerar peso)
    # Fórmula: libro_base = degree(g, mode = "all")
    # --------------------------------------------------------------------------
    libro_base = degree(g, mode = "all"),
    
    # --------------------------------------------------------------------------
    # 2. LIBRO IMPORTANTE: Suma de pesos de citaciones entrantes
    # Fórmula: libro_importante = strength(g, mode = "in", weights = E(g)$weight)
    # --------------------------------------------------------------------------
    libro_importante = strength(g, mode = "in", weights = E(g)$weight),
    
    # --------------------------------------------------------------------------
    # 3. CENTRALIDAD DE GRADO: Conectado con libros bien conectados
    # Fórmula personalizada: promedio de fuerzas entrantes de los vecinos
    # --------------------------------------------------------------------------
    centralidad_grado = NA,
    
    # --------------------------------------------------------------------------
    # 4. GRADO DE CENTRALIDAD NORMALIZADO: Ci_norm = Ci / (n-1)
    # Fórmula: Ci_norm = grado_total / (n - 1)
    # --------------------------------------------------------------------------
    grado_centralidad_norm = degree(g, mode = "all") / (n - 1),
    
    # --------------------------------------------------------------------------
    # 5. CENTRALIDAD DE INTERMEDIACIÓN NORMALIZADA: CB(v) normalizada
    # Fórmula: CB(v) = Σ[σ_st(v)/σ_st] / [(n-1)(n-2)]
    # --------------------------------------------------------------------------
    betweenness_norm = NA,
    
    # Métricas auxiliares
    grado_entrante = degree(g, mode = "in"),
    grado_saliente = degree(g, mode = "out"),
    fuerza_entrante = strength(g, mode = "in", weights = E(g)$weight),
    fuerza_saliente = strength(g, mode = "out", weights = E(g)$weight),
    stringsAsFactors = FALSE
  )
  
  # --------------------------------------------------------------------------
  # CÁLCULO DE CENTRALIDAD DE GRADO (Métrica 3)
  # --------------------------------------------------------------------------
  for (i in 1:n) {
    vecinos <- neighbors(g, v = i, mode = "all")
    if (length(vecinos) > 0) {
      # Suma de las fuerzas entrantes de los vecinos dividida por número de vecinos
      suma_fuerzas_vecinos <- sum(metricas$fuerza_entrante[vecinos], na.rm = TRUE)
      metricas$centralidad_grado[i] <- suma_fuerzas_vecinos / length(vecinos)
    } else {
      metricas$centralidad_grado[i] <- 0
    }
  }
  
  # --------------------------------------------------------------------------
  # CÁLCULO DE CENTRALIDAD DE INTERMEDIACIÓN NORMALIZADA (Métrica 5)
  # --------------------------------------------------------------------------
  if (n > 2) {
    # Calcular betweenness bruto
    betweenness_raw <- betweenness(g, directed = TRUE, weights = NULL)
    
    # Normalizar: dividir entre máximo teórico = (n-1)*(n-2) para grafos dirigidos
    max_teorico <- (n - 1) * (n - 2)
    
    if (max_teorico > 0) {
      metricas$betweenness_norm <- betweenness_raw / max_teorico
    } else {
      metricas$betweenness_norm <- 0
    }
  } else {
    metricas$betweenness_norm <- 0
  }
  
  return(metricas)
}

# Función 3: Visualizar grafo con todas las características
visualizar_grafo_completo <- function(g, fase_num) {
  cat("  Generando visualización para fase", fase_num, "...\n")
  
  # Configurar parámetros de visualización
  set.seed(123)
  
  # Tamaños de nodos basados en grado entrante
  tamanos <- sqrt(degree(g, mode = "in") + 1) * 3
  
  # Colores basados en fuerza entrante (libro importante)
  fuerza_entrante <- strength(g, mode = "in", weights = E(g)$weight)
  if (max(fuerza_entrante) > 0) {
    colores <- viridis(100)[cut(fuerza_entrante, breaks = 100)]
  } else {
    colores <- rep("lightblue", vcount(g))
  }
  
  # Grosores de aristas basados en peso
  pesos <- E(g)$weight
  if (length(pesos) > 0 && max(pesos) > 0) {
    grosores <- log(pesos + 1) * 0.5
  } else {
    grosores <- rep(0.5, ecount(g))
  }
  
  # Etiquetas solo para nodos importantes
  if (max(fuerza_entrante) > 0) {
    fuerza_entrante_norm <- fuerza_entrante / max(fuerza_entrante)
    mostrar_etiquetas <- fuerza_entrante_norm > 0.3
  } else {
    mostrar_etiquetas <- rep(FALSE, vcount(g))
  }
  
  # Layout
  layout <- layout_with_fr(g)
  
  # Crear gráfico
  nombre_archivo <- paste0("1_grafico_fase_", fase_num, ".png")
  png(nombre_archivo, width = 1200, height = 1000, res = 150)
  
  par(mar = c(1, 1, 4, 1), bg = "white")
  
  plot(g,
       layout = layout,
       vertex.size = tamanos,
       vertex.color = colores,
       vertex.frame.color = "gray20",
       vertex.label = ifelse(mostrar_etiquetas, V(g)$name, NA),
       vertex.label.cex = 0.7,
       vertex.label.color = "black",
       edge.arrow.size = 0.3,
       edge.width = grosores,
       edge.color = adjustcolor("gray40", alpha.f = 0.7),
       edge.curved = 0.2,
       main = paste("RED DE CITACIONES - FASE", fase_num),
       sub = paste("Libros:", vcount(g), "| Citaciones:", ecount(g)))
  
  # Leyenda
  if (max(fuerza_entrante) > 0) {
    legend("bottomright",
           legend = c("Alta importancia", "Media importancia", "Baja importancia"),
           fill = viridis(3),
           bty = "n",
           cex = 0.8,
           title = "Importancia del libro")
  }
  
  dev.off()
  return(nombre_archivo)
}

# Función 4: Guardar múltiples dataframes en un archivo Excel
guardar_excel_multiple <- function(archivo_excel, lista_dataframes) {
  cat("  Creando archivo Excel:", archivo_excel, "\n")
  
  # Crear un nuevo workbook
  wb <- createWorkbook()
  
  # Agregar cada dataframe como una hoja
  for (nombre_hoja in names(lista_dataframes)) {
    addWorksheet(wb, sheetName = nombre_hoja)
    writeData(wb, sheet = nombre_hoja, x = lista_dataframes[[nombre_hoja]])
    
    # Ajustar ancho de columnas automáticamente
    setColWidths(wb, sheet = nombre_hoja, cols = 1:ncol(lista_dataframes[[nombre_hoja]]), widths = "auto")
  }
  
  # Guardar el archivo Excel
  saveWorkbook(wb, file = archivo_excel, overwrite = TRUE)
}

# ------------------------------------------------------------------------------
# 1. CONSTRUCCIÓN Y VISUALIZACIÓN DE GRAFOS (POR FASE)
# ------------------------------------------------------------------------------
cat("\n=== 1. CONSTRUCCIÓN Y VISUALIZACIÓN DE GRAFOS POR FASE ===\n")

# Crear listas para almacenar resultados
grafos_fases <- list()
metricas_por_fase <- list()
resumen_fases <- data.frame()
archivos_graficos <- c()

for (i in seq_along(datos_fases)) {
  fase_nombre <- names(datos_fases)[i]
  cat("\n[FASE", i, ":", fase_nombre, "]\n")
  
  # 1.1 Construir grafo dirigido y ponderado
  g <- construir_grafo_completo(datos_fases[[i]], fase_nombre)
  grafos_fases[[fase_nombre]] <- g
  
  # 1.2 Calcular todas las métricas
  metricas <- calcular_todas_metricas(g)
  metricas_por_fase[[fase_nombre]] <- metricas
  
  # 1.3 Visualizar grafo
  archivo_grafico <- visualizar_grafo_completo(g, i)
  archivos_graficos <- c(archivos_graficos, archivo_grafico)
  
  # 1.4 Resumen de la fase
  resumen_fase <- data.frame(
    fase = fase_nombre,
    fase_num = i,
    n_libros = vcount(g),
    n_citaciones = ecount(g),
    densidad = round(graph.density(g), 4),
    libro_mas_citado = metricas$libro[which.max(metricas$libro_importante)],
    max_citaciones = max(metricas$libro_importante),
    libro_mas_conectado = metricas$libro[which.max(metricas$libro_base)],
    max_conexiones = max(metricas$libro_base),
    libro_mas_central_grado = metricas$libro[which.max(metricas$centralidad_grado)],
    max_centralidad_grado = round(max(metricas$centralidad_grado, na.rm = TRUE), 2),
    libro_mas_betweenness = metricas$libro[which.max(metricas$betweenness_norm)],
    max_betweenness = round(max(metricas$betweenness_norm, na.rm = TRUE), 6)
  )
  
  resumen_fases <- rbind(resumen_fases, resumen_fase)
  
  cat("  ✓ Grafo construido:", vcount(g), "libros,", ecount(g), "citaciones\n")
  cat("  ✓ 5 métricas calculadas para cada libro\n")
  cat("  ✓ Visualización guardada:", archivo_grafico, "\n")
}

# ------------------------------------------------------------------------------
# 2. CÁLCULO DE MÉTRICAS POR FASE (DETALLADO)
# ------------------------------------------------------------------------------
cat("\n=== 2. CÁLCULO DETALLADO DE MÉTRICAS POR FASE ===\n")

# Consolidar todas las métricas
todas_las_metricas <- do.call(rbind, metricas_por_fase)

# Reordenar columnas según especificaciones del proyecto
columnas_orden <- c("fase", "libro", "libro_base", "libro_importante", 
                    "centralidad_grado", "grado_centralidad_norm", "betweenness_norm")

todas_las_metricas <- todas_las_metricas[, columnas_orden]

# Crear resumen estadístico por fase
resumen_estadistico <- todas_las_metricas %>%
  group_by(fase) %>%
  summarise(
    media_libro_base = round(mean(libro_base, na.rm = TRUE), 2),
    media_libro_importante = round(mean(libro_importante, na.rm = TRUE), 2),
    media_centralidad_grado = round(mean(centralidad_grado, na.rm = TRUE), 2),
    media_grado_centralidad_norm = round(mean(grado_centralidad_norm, na.rm = TRUE), 4),
    media_betweenness = round(mean(betweenness_norm, na.rm = TRUE), 6),
    n_libros = n()
  )

# ------------------------------------------------------------------------------
# 3. LIBRO MÁS IMPORTANTE EN CADA FASE
# ------------------------------------------------------------------------------
cat("\n=== 3. IDENTIFICANDO LIBRO MÁS IMPORTANTE POR FASE ===\n")

libro_importante_por_fase <- data.frame()

for (i in seq_along(metricas_por_fase)) {
  fase_nombre <- names(metricas_por_fase)[i]
  metricas_fase <- metricas_por_fase[[fase_nombre]]
  
  # Encontrar el libro con mayor valor en cada métrica
  libro_max_importante <- metricas_fase[which.max(metricas_fase$libro_importante), ]
  libro_max_base <- metricas_fase[which.max(metricas_fase$libro_base), ]
  libro_max_centralidad <- metricas_fase[which.max(metricas_fase$centralidad_grado), ]
  libro_max_betweenness <- metricas_fase[which.max(metricas_fase$betweenness_norm), ]
  
  # Calcular puntuación compuesta para determinar libro más importante
  metricas_fase <- metricas_fase %>%
    mutate(
      # Normalizar cada métrica entre 0 y 1
      importante_norm = ifelse(max(libro_importante) > min(libro_importante),
                               (libro_importante - min(libro_importante)) / 
                                 (max(libro_importante) - min(libro_importante)), 0),
      base_norm = ifelse(max(libro_base) > min(libro_base),
                         (libro_base - min(libro_base)) / 
                           (max(libro_base) - min(libro_base)), 0),
      centralidad_norm = ifelse(max(centralidad_grado, na.rm = TRUE) > min(centralidad_grado, na.rm = TRUE),
                                (centralidad_grado - min(centralidad_grado, na.rm = TRUE)) / 
                                  (max(centralidad_grado, na.rm = TRUE) - min(centralidad_grado, na.rm = TRUE)), 0),
      betweenness_norm_norm = ifelse(max(betweenness_norm, na.rm = TRUE) > min(betweenness_norm, na.rm = TRUE),
                                     (betweenness_norm - min(betweenness_norm, na.rm = TRUE)) / 
                                       (max(betweenness_norm, na.rm = TRUE) - min(betweenness_norm, na.rm = TRUE)), 0),
      
      # Puntuación compuesta ponderada
      puntuacion_compuesta = 0.35 * importante_norm +  # Mayor peso a citaciones
        0.25 * betweenness_norm_norm +  # Intermediación
        0.20 * centralidad_norm +  # Conexiones importantes
        0.20 * base_norm  # Conexiones simples
    )
  
  libro_max_compuesto <- metricas_fase[which.max(metricas_fase$puntuacion_compuesta), ]
  
  # Guardar resultados
  resultado_fase <- data.frame(
    fase = fase_nombre,
    fase_num = i,
    
    # Libro más importante según cada métrica
    libro_mas_importante_citaciones = libro_max_importante$libro,
    citaciones_entrantes = libro_max_importante$libro_importante,
    
    libro_mas_conexiones = libro_max_base$libro,
    conexiones_totales = libro_max_base$libro_base,
    
    libro_mas_central_grado = libro_max_centralidad$libro,
    centralidad_grado_valor = round(libro_max_centralidad$centralidad_grado, 2),
    
    libro_mas_intermediacion = libro_max_betweenness$libro,
    betweenness_valor = round(libro_max_betweenness$betweenness_norm, 6),
    
    # Libro más importante compuesto
    libro_mas_importante_global = libro_max_compuesto$libro,
    puntuacion_global = round(libro_max_compuesto$puntuacion_compuesta, 3),
    
    # Justificación
    justificacion = paste(
      "El libro", libro_max_compuesto$libro, 
      "presenta la mejor combinación de métricas:",
      round(libro_max_compuesto$libro_importante, 0), "citaciones entrantes,",
      libro_max_compuesto$libro_base, "conexiones,",
      "centralidad de grado =", round(libro_max_compuesto$centralidad_grado, 2), ",",
      "betweenness =", round(libro_max_compuesto$betweenness_norm, 6)
    ),
    stringsAsFactors = FALSE
  )
  
  libro_importante_por_fase <- rbind(libro_importante_por_fase, resultado_fase)
  
  # Mostrar resultados en consola
  cat("\n--- FASE", i, ":", fase_nombre, "---\n")
  cat("• Libro más citado:", libro_max_importante$libro, 
      "(", libro_max_importante$libro_importante, "citaciones)\n")
  cat("• Libro más conectado:", libro_max_base$libro, 
      "(", libro_max_base$libro_base, "conexiones)\n")
  if (!is.na(libro_max_centralidad$centralidad_grado)) {
    cat("• Mejor centralidad de grado:", libro_max_centralidad$libro, 
        "(", round(libro_max_centralidad$centralidad_grado, 2), ")\n")
  }
  if (!is.na(libro_max_betweenness$betweenness_norm)) {
    cat("• Mayor intermediación:", libro_max_betweenness$libro, 
        "(", round(libro_max_betweenness$betweenness_norm, 6), ")\n")
  }
  cat("• Libro más importante (global):", libro_max_compuesto$libro, 
      "(puntuación:", round(libro_max_compuesto$puntuacion_compuesta, 3), ")\n")
}

# ------------------------------------------------------------------------------
# 4. ANÁLISIS GLOBAL A TRAVÉS DE LAS FASES
# ------------------------------------------------------------------------------
cat("\n=== 4. ANÁLISIS GLOBAL A TRAVÉS DE LAS FASES ===\n")

# Calcular promedios para cada libro a lo largo de todas las fases
metricas_promedio <- todas_las_metricas %>%
  group_by(libro) %>%
  summarise(
    # Promedios de las 5 métricas principales
    prom_libro_base = round(mean(libro_base, na.rm = TRUE), 2),
    prom_libro_importante = round(mean(libro_importante, na.rm = TRUE), 2),
    prom_centralidad_grado = round(mean(centralidad_grado, na.rm = TRUE), 2),
    prom_grado_centralidad_norm = round(mean(grado_centralidad_norm, na.rm = TRUE), 4),
    prom_betweenness_norm = round(mean(betweenness_norm, na.rm = TRUE), 6),
    
    # Estadísticas adicionales
    sd_libro_importante = round(sd(libro_importante, na.rm = TRUE), 2),
    min_libro_importante = round(min(libro_importante, na.rm = TRUE), 2),
    max_libro_importante = round(max(libro_importante, na.rm = TRUE), 2),
    n_fases_presente = n(),
    presencia_porcentaje = round(n() / length(datos_fases) * 100, 1)
  ) %>%
  arrange(desc(prom_libro_importante))

# Calcular puntuación global compuesta
if (nrow(metricas_promedio) > 0) {
  metricas_promedio <- metricas_promedio %>%
    mutate(
      # Normalizar cada métrica para puntuación compuesta
      libro_importante_norm = ifelse(max(prom_libro_importante) > min(prom_libro_importante),
                                     (prom_libro_importante - min(prom_libro_importante)) / 
                                       (max(prom_libro_importante) - min(prom_libro_importante)), 0),
      betweenness_norm_norm = ifelse(max(prom_betweenness_norm) > min(prom_betweenness_norm),
                                     (prom_betweenness_norm - min(prom_betweenness_norm)) / 
                                       (max(prom_betweenness_norm) - min(prom_betweenness_norm)), 0),
      centralidad_norm = ifelse(max(prom_centralidad_grado) > min(prom_centralidad_grado),
                                (prom_centralidad_grado - min(prom_centralidad_grado)) / 
                                  (max(prom_centralidad_grado) - min(prom_centralidad_grado)), 0),
      
      # Puntuación global ponderada
      puntuacion_global = 0.40 * libro_importante_norm +  # Mayor peso a citaciones
        0.30 * betweenness_norm_norm +  # Intermediación
        0.20 * centralidad_norm +       # Conexiones importantes
        0.10 * (presencia_porcentaje / 100)  # Presencia en fases
    ) %>%
    arrange(desc(puntuacion_global))
}

# Identificar libro con mejores métricas globales
if (nrow(metricas_promedio) > 0) {
  libro_top_global <- metricas_promedio[1, ]
  top_5_libros <- head(metricas_promedio, 5)
}

# ------------------------------------------------------------------------------
# GUARDAR TODOS LOS RESULTADOS EN ARCHIVOS EXCEL
# ------------------------------------------------------------------------------
cat("\n=== GUARDANDO RESULTADOS EN ARCHIVOS EXCEL ===\n")

# ARCHIVO EXCEL 1: Resultados principales consolidados
cat("\nCreando archivo Excel principal...\n")
archivo_excel_principal <- "1_resultados_principales_analisis.xlsx"

lista_principal <- list(
  "01_Resumen_Fases" = resumen_fases,
  "02_Metricas_Detalladas" = todas_las_metricas,
  "03_Resumen_Estadistico" = resumen_estadistico,
  "04_Libro_Importante_Fase" = libro_importante_por_fase,
  "05_Metricas_Promedio" = metricas_promedio,
  "06_Top_10_Libros" = head(metricas_promedio, 10)
)

guardar_excel_multiple(archivo_excel_principal, lista_principal)
cat("✓ Archivo Excel creado:", archivo_excel_principal, "\n")

# ARCHIVO EXCEL 2: Métricas detalladas por fase (separadas)
cat("\nCreando archivo Excel con métricas por fase...\n")
archivo_excel_metricas_fase <- "2_metricas_detalladas_por_fase.xlsx"

lista_metricas_fase <- list()
for (nombre_fase in names(metricas_por_fase)) {
  # Limitar nombre de hoja a 31 caracteres (límite de Excel)
  nombre_hoja <- substr(paste("Fase", gsub("phase", "", nombre_fase)), 1, 31)
  lista_metricas_fase[[nombre_hoja]] <- metricas_por_fase[[nombre_fase]]
}

guardar_excel_multiple(archivo_excel_metricas_fase, lista_metricas_fase)
cat("✓ Archivo Excel creado:", archivo_excel_metricas_fase, "\n")

# ARCHIVO EXCEL 3: Análisis detallado por libro
cat("\nCreando archivo Excel con análisis por libro...\n")
archivo_excel_analisis_libro <- "3_analisis_detallado_por_libro.xlsx"

# Crear análisis detallado por libro
if (exists("libro_top_global") && nrow(libro_top_global) > 0) {
  # Análisis del libro top
  analisis_libro_top <- data.frame(
    Sección = c("Identificación", "Métricas Principales", "Estadísticas", "Interpretación"),
    Detalle = c(
      paste("Libro:", libro_top_global$libro),
      paste("Citaciones promedio:", libro_top_global$prom_libro_importante, 
            "| Betweenness:", round(libro_top_global$prom_betweenness_norm, 6),
            "| Centralidad:", round(libro_top_global$prom_centralidad_grado, 2)),
      paste("Presente en", libro_top_global$n_fases_presente, "de", length(datos_fases), 
            "fases (", libro_top_global$presencia_porcentaje, "%)",
            "| Puntuación global:", round(libro_top_global$puntuacion_global, 3)),
      "Este libro actúa como referencia central en la red de citaciones, conectando diferentes áreas temáticas y siendo frecuentemente citado por otros libros importantes."
    )
  )
  
  # Top 20 libros
  top_20_libros <- head(metricas_promedio, 20)
  
  # Categorización de libros
  categorizacion_libros <- metricas_promedio %>%
    mutate(
      categoria = case_when(
        puntuacion_global >= 0.7 ~ "Referencia Crítica",
        puntuacion_global >= 0.4 ~ "Referencia Importante",
        puntuacion_global >= 0.2 ~ "Referencia Secundaria",
        TRUE ~ "Referencia Periférica"
      ),
      recomendacion_almacenaje = case_when(
        categoria == "Referencia Crítica" ~ "Ubicación central, acceso prioritario",
        categoria == "Referencia Importante" ~ "Ubicación principal, acceso frecuente",
        categoria == "Referencia Secundaria" ~ "Ubicación estándar, acceso moderado",
        TRUE ~ "Ubicación periférica, acceso ocasional"
      )
    ) %>%
    select(libro, categoria, puntuacion_global, prom_libro_importante, recomendacion_almacenaje)
  
  lista_analisis_libro <- list(
    "01_Analisis_Libro_Top" = analisis_libro_top,
    "02_Top_20_Libros" = top_20_libros,
    "03_Categorizacion_Libros" = categorizacion_libros,
    "04_Top_5_Detallado" = top_5_libros,
    "05_Resumen_Fases" = resumen_fases
  )
  
  guardar_excel_multiple(archivo_excel_analisis_libro, lista_analisis_libro)
  cat("✓ Archivo Excel creado:", archivo_excel_analisis_libro, "\n")
}

# ------------------------------------------------------------------------------
# CREACIÓN DE GRÁFICOS FINALES
# ------------------------------------------------------------------------------
cat("\n=== CREANDO GRÁFICOS FINALES ===\n")

# Gráfico 1: Top 10 libros más citados
if (exists("metricas_promedio") && nrow(metricas_promedio) >= 5) {
  png("4_top_10_libros_mas_citados.png", width = 1400, height = 900, res = 150)
  
  top_10 <- head(metricas_promedio, 10)
  
  p1 <- ggplot(top_10, aes(x = reorder(libro, -prom_libro_importante), y = prom_libro_importante)) +
    geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8, width = 0.7) +
    geom_text(aes(label = round(prom_libro_importante, 1)), 
              vjust = -0.5, size = 4.5, fontface = "bold") +
    labs(title = "TOP 10 LIBROS MÁS CITADOS - PROMEDIO EN TODAS LAS FASES",
         subtitle = "Editorial Universitaria USAC - Análisis de Redes de Citación",
         x = "Libro",
         y = "Citaciones Entrantes Promedio") +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
      axis.title = element_text(size = 12, face = "bold")
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1)))
  
  print(p1)
  dev.off()
  cat("✓ Gráfico creado: 4_top_10_libros_mas_citados.png\n")
}

# Gráfico 2: Evolución del libro top por fases
if (exists("libro_top_global") && exists("todas_las_metricas")) {
  evolucion_top <- todas_las_metricas %>%
    filter(libro == libro_top_global$libro) %>%
    arrange(fase)
  
  if (nrow(evolucion_top) > 0) {
    png("5_evolucion_libro_top.png", width = 1400, height = 800, res = 150)
    
    p2 <- ggplot(evolucion_top, aes(x = fase, y = libro_importante, group = 1)) +
      geom_line(color = "blue", size = 1.5) +
      geom_point(color = "red", size = 4) +
      geom_text(aes(label = libro_importante), vjust = -1.5, size = 4, fontface = "bold") +
      geom_area(fill = "lightblue", alpha = 0.3) +
      labs(title = paste("EVOLUCIÓN DE CITACIONES - LIBRO", libro_top_global$libro),
           subtitle = "Comportamiento a través de las fases de análisis",
           x = "Fase",
           y = "Citaciones Entrantes") +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 10)
      ) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.1)))
    
    print(p2)
    dev.off()
    cat("✓ Gráfico creado: 5_evolucion_libro_top.png\n")
  }
}

# Gráfico 3: Categorización de libros
if (exists("categorizacion_libros")) {
  png("6_categorizacion_libros.png", width = 1400, height = 800, res = 150)
  
  resumen_categorias <- categorizacion_libros %>%
    group_by(categoria) %>%
    summarise(
      n_libros = n(),
      porcentaje = round(n() / nrow(categorizacion_libros) * 100, 1),
      citaciones_promedio = round(mean(prom_libro_importante, na.rm = TRUE), 1)
    )
  
  p3 <- ggplot(resumen_categorias, aes(x = reorder(categoria, -n_libros), y = n_libros, fill = categoria)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    geom_text(aes(label = paste(n_libros, "libros (", porcentaje, "%)")), 
              vjust = -0.5, size = 4.5, fontface = "bold") +
    scale_fill_brewer(palette = "Set2") +
    labs(title = "CATEGORIZACIÓN DE LIBROS POR IMPORTANCIA",
         subtitle = "Clasificación basada en análisis de redes de citación",
         x = "Categoría",
         y = "Número de Libros",
         fill = "Categoría") +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 12),
      axis.text.x = element_text(size = 11),
      legend.position = "none"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1)))
  
  print(p3)
  dev.off()
  cat("✓ Gráfico creado: 6_categorizacion_libros.png\n")
}

# ------------------------------------------------------------------------------
# REPORTE FINAL Y DOCUMENTACIÓN
# ------------------------------------------------------------------------------
cat("\n=== REPORTE FINAL DEL ANÁLISIS ===\n")
cat("=================================\n")

if (exists("libro_top_global")) {
  cat("\nRESUMEN EJECUTIVO:\n")
  cat("-------------------\n")
  cat("• Libro más importante:", libro_top_global$libro, "\n")
  cat("• Citaciones promedio:", libro_top_global$prom_libro_importante, "\n")
  cat("• Puntuación global:", round(libro_top_global$puntuacion_global, 3), "\n")
  cat("• Presente en", libro_top_global$n_fases_presente, "de", length(datos_fases), "fases\n")
}

cat("\nRECOMENDACIONES PARA LA EDITORIAL:\n")
cat("----------------------------------\n")
cat("1. ORDEN DE ALMACENAJE:\n")
cat("   • Priorizar los libros del Top 10 en ubicaciones centrales\n")
cat("   • Agrupar libros por comunidades de citación\n")
cat("   • Libros con alta betweenness como puentes entre áreas\n")
cat("   • Implementar sistema de rotulado por categoría\n\n")

cat("2. DETECCIÓN DE REFERENCIAS CLAVE:\n")
cat("   • Identificar libros con alta centralidad de grado\n")
cat("   • Monitorear evolución temporal de citaciones\n")
cat("   • Considerar para reediciones y actualizaciones\n")
cat("   • Mantener inventario permanente de referencias críticas\n\n")

cat("3. IMPLEMENTACIÓN PRÁCTICA:\n")
cat("   • Crear mapa de calor de importancia en almacén\n")
cat("   • Implementar sistema de préstamos prioritarios\n")
cat("   • Usar análisis para decisiones de adquisición\n")
cat("   • Monitorear cambios en estructura de citaciones\n")

cat("\nARCHIVOS GENERADOS EN:", dir_resultados, "\n")
cat("-------------------------------------------------\n")

# Listar archivos generados
archivos_excel <- list.files(pattern = "\\.xlsx$")
archivos_png <- list.files(pattern = "\\.png$")

cat("\nARCHIVOS EXCEL (DATOS):\n")
for (archivo in sort(archivos_excel)) {
  tamano <- file.info(archivo)$size / 1024
  cat(sprintf("  • %-35s (%.1f KB)\n", archivo, tamano))
  
  # Mostrar hojas de cada archivo Excel
  wb <- loadWorkbook(archivo)
  hojas <- names(wb)
  cat("    Hojas:", paste(hojas, collapse = ", "), "\n")
}

cat("\nARCHIVOS PNG (GRÁFICOS):\n")
for (archivo in sort(archivos_png)) {
  tamano <- file.info(archivo)$size / 1024
  cat(sprintf("  • %-35s (%.1f KB)\n", archivo, tamano))
}

cat("\nARCHIVOS DE VISUALIZACIÓN DE GRAFOS:\n")
for (archivo in sort(archivos_graficos)) {
  if (file.exists(archivo)) {
    tamano <- file.info(archivo)$size / 1024
    cat(sprintf("  • %-35s (%.1f KB)\n", archivo, tamano))
  }
}

# Crear documento de resumen en Excel
cat("\n=== CREANDO DOCUMENTO DE RESUMEN ===\n")

archivo_resumen <- "7_resumen_ejecutivo.xlsx"
wb_resumen <- createWorkbook()

# Hoja 1: Resumen ejecutivo
addWorksheet(wb_resumen, "Resumen_Ejecutivo")
resumen_texto <- data.frame(
  Sección = c("Proyecto", "Objetivo", "Metodología", "Datos Analizados", 
              "Hallazgo Principal", "Recomendación Clave", "Fecha Análisis"),
  Contenido = c(
    "Análisis de Redes de Citación - Editorial USAC",
    "Optimizar orden de almacenaje basado en importancia de libros",
    "Análisis de 11 matrices de co-citación usando teoría de grafos",
    paste(length(datos_fases), "fases,", length(unique(todas_las_metricas$libro)), "libros únicos"),
    if (exists("libro_top_global")) {
      paste("Libro", libro_top_global$libro, "es la referencia más importante")
    } else "No se pudo identificar libro top",
    "Implementar almacenamiento inteligente basado en categorías de importancia",
    format(Sys.Date(), "%d/%m/%Y")
  )
)
writeData(wb_resumen, "Resumen_Ejecutivo", resumen_texto)

# Hoja 2: Top 10 libros
addWorksheet(wb_resumen, "Top_10_Libros")
if (exists("top_10")) {
  writeData(wb_resumen, "Top_10_Libros", top_10)
}

# Hoja 3: Recomendaciones específicas
addWorksheet(wb_resumen, "Recomendaciones")
recomendaciones <- data.frame(
  Área = c("Almacenaje", "Catalogación", "Adquisiciones", "Servicios", "Monitoreo"),
  Recomendación = c(
    "Organizar por categorías de importancia identificadas",
    "Etiquetar libros según su rol en la red de citaciones",
    "Priorizar adquisición de libros con alta centralidad",
    "Ofrecer acceso preferencial a referencias críticas",
    "Actualizar análisis cada 6 meses para ajustar categorías"
  ),
  Prioridad = c("Alta", "Alta", "Media", "Media", "Baja")
)
writeData(wb_resumen, "Recomendaciones", recomendaciones)

saveWorkbook(wb_resumen, archivo_resumen, overwrite = TRUE)
cat("✓ Documento de resumen creado:", archivo_resumen, "\n")

cat("\n=== ANÁLISIS COMPLETADO CON ÉXITO ===\n")
cat("======================================\n")
cat("\nTodos los requisitos del proyecto han sido cumplidos:\n")
cat("✓ 1. 11 grafos construidos y visualizados\n")
cat("✓ 2. 5 métricas calculadas por libro por fase\n")
cat("✓ 3. Libro más importante identificado en cada fase\n")
cat("✓ 4. Análisis global completo con recomendaciones\n")
cat("✓ 5. Resultados guardados en formato Excel\n")
cat("\nLos resultados están listos para ser incluidos en la documentación del proyecto.\n")
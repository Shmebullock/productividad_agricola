# =============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# SCRIPT 03: CREAR Y GUARDAR SIETE GRÁFICOS
# =============================================================================
# ¿QUÉ HACE ESTE SCRIPT?
# - Abre SOLAMENTE la base final creada por el script 02.
# - Elabora siete gráficos descriptivos para la investigación.
# - Guarda cada gráfico como una imagen PNG de 300 dpi en 04_graficos/.
#
# IMPORTANTE:
# - No lee las bases originales del INEC, el Excel de precios ni la base 01.
# - No vuelve a limpiar datos ni cambia los cálculos de productividad.
# - Cada fila de la base final representa un Identificador (cuestionario).
# - 'sup_ha' mide el tamaño total; 'productividad_usd_ha' ya fue calculada
#   en el script 02 utilizando 'superficie_transitoria_ha'.
# - Los gráficos son descriptivos: por sí solos no prueban causalidad.
#
# ORGANIZACIÓN ESPERADA:
# productividad_agricola/
#   02_datos_procesados/
#     02_base_unidades_limpia.csv     <- única entrada de este script
#   03_scripts/
#     03_generar_graficos.R         <- este archivo
#   04_graficos/                    <- se crea automáticamente
#
# PARA EJECUTARLO:
#   Rscript 03_scripts/03_generar_graficos.R
# También puede abrir el proyecto en RStudio y ejecutar este archivo.
# =============================================================================

# PASO 1. PREPARAR LOS PAQUETES ---------------------------------------------
# readr lee el CSV, dplyr resume datos, tidyr organiza los 11 grupos,
# ggplot2 crea los gráficos y scales da formato a los ejes.
paquetes <- c("readr", "dplyr", "tidyr", "ggplot2", "scales")
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes) > 0) {
  message("Instalando paquetes necesarios: ", paste(faltantes, collapse = ", "))
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}
for (paquete in paquetes) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    stop("No se pudo cargar el paquete: ", paquete, call. = FALSE)
  }
  suppressPackageStartupMessages(library(paquete, character.only = TRUE))
}

# Esta función detiene la ejecución si un dato indispensable no es correcto.
comprobar <- function(condicion, mensaje) {
  if (!isTRUE(condicion)) stop(mensaje, call. = FALSE)
}

# PASO 2. ENCONTRAR LA CARPETA DEL PROYECTO ---------------------------------
# Busca la raíz del repositorio, sin usar rutas particulares de una computadora.
# Funciona si se ejecuta desde la raíz, desde RStudio o indicando la ruta
# completa del archivo en Rscript.
encontrar_raiz <- function() {
  argumentos <- commandArgs(trailingOnly = FALSE)
  archivo_comando <- sub("^--file=", "", grep("^--file=", argumentos, value = TRUE))
  archivos_source <- unlist(lapply(sys.frames(), function(f) f$ofile),
                            use.names = FALSE)
  ubicaciones <- c(getwd(), archivo_comando, archivos_source)
  candidatos <- unique(unlist(lapply(ubicaciones, function(ubicacion) {
    ubicacion <- normalizePath(ubicacion, winslash = "/", mustWork = FALSE)
    carpeta <- if (dir.exists(ubicacion)) ubicacion else dirname(ubicacion)
    c(carpeta, dirname(carpeta))
  }), use.names = FALSE))

  for (candidato in candidatos) {
    if (dir.exists(file.path(candidato, "03_scripts")) &&
        file.exists(file.path(candidato, "02_datos_procesados",
                             "02_base_unidades_limpia.csv"))) {
      return(candidato)
    }
  }
  stop(paste0(
    "No se encontró el repositorio con la base final. ",
    "Revise que exista '02_datos_procesados/02_base_unidades_limpia.csv' ",
    "y que este script esté en '03_scripts'."
  ), call. = FALSE)
}

raiz <- encontrar_raiz()
archivo_base <- file.path(raiz, "02_datos_procesados",
                           "02_base_unidades_limpia.csv")
carpeta_graficos <- file.path(raiz, "04_graficos")
dir.create(carpeta_graficos, recursive = TRUE, showWarnings = FALSE)
comprobar(dir.exists(carpeta_graficos),
         "No se pudo crear la carpeta 04_graficos.")

# PASO 3. ABRIR Y COMPROBAR LA BASE FINAL ----------------------------------
# Esta es la ÚNICA base que se lee. No se vuelven a unir ni filtrar registros.
message("Paso 3/11: abriendo la base final del script 02...")
base <- readr::read_csv(
  archivo_base,
  col_types = readr::cols(.default = readr::col_guess(),
                          Identificador = readr::col_character()),
  show_col_types = FALSE
)

# Variables necesarias para los siete gráficos.
columnas_necesarias <- c(
  "Identificador", "sup_ha", "productividad_usd_ha",
  "valor_total_explotacion_usd", "categoria_tamano"
)
faltan_columnas <- setdiff(columnas_necesarias, names(base))
comprobar(length(faltan_columnas) == 0,
         paste0("Faltan columnas en la base final: ",
                paste(faltan_columnas, collapse = ", ")))

# El script 02 crea 11 columnas con este patrón: valor_[grupo]_usd.
# Se excluye 'valor_total_explotacion_usd' porque NO es un grupo.
columnas_grupos <- grep("^valor_.+_usd$", names(base), value = TRUE)
columnas_grupos <- setdiff(columnas_grupos, "valor_total_explotacion_usd")
comprobar(length(columnas_grupos) == 11,
         paste0("Se esperaban 11 columnas de valor por grupo y se encontraron ",
                length(columnas_grupos), ". Ejecute el script 02 actualizado."))

# Comprueba las variables sin quitar registros de la base.
comprobar(nrow(base) > 0 && !anyNA(base$Identificador) &&
            !anyDuplicated(base$Identificador),
         "La base debe contener identificadores únicos y no vacíos.")
comprobar(all(c("sup_ha", "productividad_usd_ha",
                "valor_total_explotacion_usd") %in% names(base)),
         "Faltan variables principales de superficie, productividad o valor.")
comprobar(is.numeric(base$sup_ha) &&
            is.numeric(base$productividad_usd_ha) &&
            is.numeric(base$valor_total_explotacion_usd),
         "Las columnas de superficie, productividad y valor deben ser numéricas.")
comprobar(all(is.finite(base$sup_ha)) && all(base$sup_ha > 0),
         "La superficie total tiene valores vacíos, infinitos o no positivos.")
comprobar(all(is.finite(base$productividad_usd_ha)) &&
            all(base$productividad_usd_ha >= 0),
         "La productividad tiene valores vacíos, infinitos o negativos.")
comprobar(all(is.finite(base$valor_total_explotacion_usd)) &&
            all(base$valor_total_explotacion_usd >= 0),
         "El valor total tiene valores vacíos, infinitos o negativos.")
comprobar(!anyNA(base$categoria_tamano) &&
            all(base$categoria_tamano %in% c("Pequena", "Mediana", "Grande")),
         "La clasificación de tamaño debe ser Pequena, Mediana o Grande.")
comprobar(all(vapply(base[columnas_grupos], is.numeric, logical(1))),
         "Los valores de los 11 grupos deben ser numéricos.")
comprobar(all(is.finite(as.matrix(base[columnas_grupos]))) &&
            all(as.matrix(base[columnas_grupos]) >= 0),
         "Hay valores vacíos, infinitos o negativos en los 11 grupos.")

# El control evita mostrar una composición incorrecta de los grupos.
suma_grupos <- rowSums(as.matrix(base[columnas_grupos]))
comprobar(all(abs(suma_grupos - base$valor_total_explotacion_usd) < 0.011),
         "La suma de los 11 grupos no coincide con el valor total por identificador.")

# Creamos una etiqueta legible para el tamaño, sin modificar el CSV original.
base <- base %>%
  mutate(tamano = factor(categoria_tamano,
                         levels = c("Pequena", "Mediana", "Grande"),
                         labels = c("Pequeña", "Mediana", "Grande")))

# PASO 4. DEFINIR EL ESTILO DE TODOS LOS GRÁFICOS ---------------------------
# Se usa el mismo diseño para que las siete figuras sean consistentes.
colores_tamano <- c("Pequeña" = "#167D91",
                    "Mediana" = "#D8A03A",
                    "Grande" = "#6B5593")
color_general <- "#167D91"
color_tendencia <- "#C35445"
formato_numero <- scales::label_number(big.mark = ".", decimal.mark = ",")
formato_usd <- scales::label_number(big.mark = ".", decimal.mark = ",",
                                    prefix = "$ ")

estilo <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10, colour = "#555555"),
    plot.caption = element_text(size = 9, colour = "#666666", hjust = 0),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.margin = margin(13, 18, 12, 13)
  )

# Guarda una figura en 04_graficos con calidad adecuada para un artículo.
guardar_grafico <- function(grafico, nombre, ancho = 10, alto = 6.5) {
  destino <- file.path(carpeta_graficos, nombre)
  ggplot2::ggsave(
    filename = destino, plot = grafico,
    width = ancho, height = alto, units = "in",
    dpi = 300, bg = "white", limitsize = TRUE
  )
  message("  Guardado: ", destino)
}

# La escala pseudologarítmica muestra tanto valores pequeños como grandes.
# A diferencia de log10 puro, admite el valor cero. No excluye observaciones.
escala_amplia <- scales::pseudo_log_trans(base = 10, sigma = 1)

# Especificamos pocas marcas en los ejes para que las cifras no se monten.
# Son solamente etiquetas: NO cambian superficies ni productividades.
# ggplot2 muestra únicamente las marcas que queden dentro del gráfico.
marcas_superficie <- c(0, 1, 10, 100, 1000, 10000, 100000)
marcas_productividad <- c(0, 100, 1000, 10000, 100000, 1000000)

fuente <- "Fuente: elaboración propia con la base final ESPAC 2025 (script 02)."

# PASO 5. GRÁFICO 1: NÚMERO DE IDENTIFICADORES SEGÚN TAMAÑO ------------------
# Cuenta cuántos identificadores hay en cada categoría.
message("Paso 5/11: gráfico 1, distribución por tamaño...")
conteos <- base %>% count(tamano, .drop = FALSE, name = "cantidad")

grafico_1 <- ggplot(conteos, aes(x = tamano, y = cantidad, fill = tamano)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = formato_numero(cantidad)), vjust = -0.5,
            size = 4, fontface = "bold") +
  scale_fill_manual(values = colores_tamano) +
  scale_y_continuous(labels = formato_numero,
                     expand = expansion(mult = c(0, 0.14))) +
  labs(title = "Distribución de identificadores por tamaño",
       subtitle = "Clasificación según la superficie total (sup_ha)",
       x = "Categoría de tamaño", y = "Número de identificadores",
       caption = fuente) +
  estilo

guardar_grafico(grafico_1, "01_distribucion_tamano.png")

# PASO 6. GRÁFICO 2: DISTRIBUCIÓN DE LA SUPERFICIE TOTAL --------------------
# Histograma: muestra cuántas observaciones tienen superficies similares.
# Los 40 intervalos se forman sobre el eje pseudologarítmico.
# Las marcas elegidas hacen legibles los valores desde áreas pequeñas a grandes.
message("Paso 6/11: gráfico 2, distribución de superficie...")
grafico_2 <- ggplot(base, aes(x = sup_ha)) +
  geom_histogram(bins = 40, fill = color_general,
                 colour = "white", linewidth = 0.25) +
  scale_x_continuous(trans = escala_amplia,
                     breaks = marcas_superficie, labels = formato_numero) +
  scale_y_continuous(labels = formato_numero) +
  labs(title = "Distribución de la superficie total",
       subtitle = "Intervalos del histograma en escala pseudologarítmica",
       x = "Superficie total (hectáreas)", y = "Número de identificadores",
       caption = fuente) +
  estilo

guardar_grafico(grafico_2, "02_distribucion_superficie.png")

# PASO 7. GRÁFICO 3: DISTRIBUCIÓN DE LA PRODUCTIVIDAD -----------------------
# Histograma: muestra cómo se reparten los valores de USD/ha.
# No confundir productividad por hectárea con ganancia del agricultor.
# Los 40 intervalos se forman en escala pseudologarítmica; no hay exclusiones.
message("Paso 7/11: gráfico 3, distribución de productividad...")
grafico_3 <- ggplot(base, aes(x = productividad_usd_ha)) +
  geom_histogram(bins = 40, fill = color_general,
                 colour = "white", linewidth = 0.25) +
  scale_x_continuous(trans = escala_amplia,
                     breaks = marcas_productividad, labels = formato_usd) +
  scale_y_continuous(labels = formato_numero) +
  labs(title = "Distribución de la productividad monetaria",
       subtitle = "Valor bruto por hectárea; intervalos en escala pseudologarítmica",
       x = "Productividad (USD/ha)", y = "Número de identificadores",
       caption = fuente) +
  estilo

guardar_grafico(grafico_3, "03_distribucion_productividad.png")

# PASO 8. GRÁFICO 4: PRODUCTIVIDAD SEGÚN EL TAMAÑO --------------------------
# El diagrama de cajas muestra la mediana, la dispersión y los valores
# extremos de cada categoría. No elimina ninguno de esos valores.
# La escala vertical es pseudologarítmica para mostrar valores muy distintos.
message("Paso 8/11: gráfico 4, productividad por tamaño...")
grafico_4 <- ggplot(base, aes(x = tamano, y = productividad_usd_ha,
                               fill = tamano)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.25, outlier.size = 0.7,
               show.legend = FALSE) +
  scale_fill_manual(values = colores_tamano) +
  scale_y_continuous(trans = escala_amplia,
                     breaks = marcas_productividad, labels = formato_usd) +
  labs(title = "Productividad según el tamaño de la explotación",
       subtitle = "Comparación de medianas, dispersión y valores extremos",
       x = "Categoría de tamaño", y = "Productividad (USD/ha)",
       caption = paste(fuente, "Eje vertical pseudologarítmico.")) +
  estilo

guardar_grafico(grafico_4, "04_productividad_por_tamano.png")

# PASO 9. GRÁFICO 5: RELACIÓN ENTRE TAMAÑO Y PRODUCTIVIDAD ------------------
# Cada punto representa un identificador. La línea roja resume una tendencia
# lineal EN LAS ESCALAS PSEUDOLOGARÍTMICAS, no una relación causal.
# Se emplea 'sup_ha' en X, no 'superficie_transitoria_ha'.
# Las marcas claras evitan cifras superpuestas en ambos ejes.
message("Paso 9/11: gráfico 5, relación tamaño-productividad...")
grafico_5 <- ggplot(base, aes(x = sup_ha, y = productividad_usd_ha)) +
  geom_point(colour = color_general, alpha = 0.20, size = 1.1) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = color_tendencia, linewidth = 1) +
  scale_x_continuous(trans = escala_amplia,
                     breaks = marcas_superficie, labels = formato_numero) +
  scale_y_continuous(trans = escala_amplia,
                     breaks = marcas_productividad, labels = formato_usd) +
  labs(title = "Relación entre superficie total y productividad",
       subtitle = "Cada punto es un identificador; línea de tendencia descriptiva",
       x = "Superficie total (hectáreas)", y = "Productividad (USD/ha)",
       caption = paste(fuente,
                       "Ejes pseudologarítmicos; tendencia descriptiva ajustada en esa escala.")) +
  estilo

guardar_grafico(grafico_5, "05_relacion_tamano_productividad.png",
                ancho = 10, alto = 7)

# PASO 10. GRÁFICO 6: PRODUCTIVIDAD MEDIANA POR TAMAÑO ----------------------
# La mediana es el valor central de cada categoría y suele ser menos
# sensible a valores muy grandes o pequeños que el promedio.
message("Paso 10/11: gráfico 6, productividad mediana por tamaño...")
medianas <- base %>%
  group_by(tamano) %>%
  summarise(mediana_usd_ha = median(productividad_usd_ha), .groups = "drop")

grafico_6 <- ggplot(medianas, aes(x = tamano, y = mediana_usd_ha,
                                   fill = tamano)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = formato_usd(mediana_usd_ha)), vjust = -0.45,
            size = 3.8, fontface = "bold") +
  scale_fill_manual(values = colores_tamano) +
  scale_y_continuous(labels = formato_usd,
                     expand = expansion(mult = c(0, 0.16))) +
  labs(title = "Productividad mediana por categoría de tamaño",
       subtitle = "Mediana calculada directamente sobre cada identificador",
       x = "Categoría de tamaño", y = "Productividad mediana (USD/ha)",
       caption = fuente) +
  estilo

guardar_grafico(grafico_6, "06_productividad_mediana.png")

# PASO 11. GRÁFICO 7: COMPOSICIÓN DEL VALOR POR GRUPO Y TAMAÑO --------------
# Las once columnas guardan el valor monetario de cada grupo por identificador.
# Se suman por tamaño y se obtiene el porcentaje de cada grupo dentro del
# valor TOTAL de la categoría. No se calcula productividad por grupo.
message("Paso 11/11: gráfico 7, composición de los 11 grupos...")

# Convierte un nombre de columna en una etiqueta para la leyenda.
# Ejemplo: 'valor_leguminosas_tiernas_usd' -> 'Leguminosas tiernas'.
nombre_legible <- function(x) {
  x <- sub("^valor_", "", x)
  x <- sub("_usd$", "", x)
  x <- gsub("_", " ", x)
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}

composicion <- base %>%
  select(tamano, all_of(columnas_grupos)) %>%
  tidyr::pivot_longer(cols = all_of(columnas_grupos),
                      names_to = "columna_grupo", values_to = "valor_grupo_usd") %>%
  group_by(tamano, columna_grupo) %>%
  summarise(valor_grupo_usd = sum(valor_grupo_usd), .groups = "drop") %>%
  group_by(tamano) %>%
  mutate(valor_categoria = sum(valor_grupo_usd),
         proporcion = if_else(valor_categoria > 0,
                              valor_grupo_usd / valor_categoria, NA_real_)) %>%
  ungroup()

comprobar(all(is.finite(composicion$proporcion)),
         "No es posible crear porcentajes: una categoría no tiene valor total positivo.")

# Ordena los grupos de mayor a menor aporte en el conjunto de datos.
orden_columnas <- composicion %>%
  group_by(columna_grupo) %>%
  summarise(valor = sum(valor_grupo_usd), .groups = "drop") %>%
  arrange(desc(valor)) %>%
  pull(columna_grupo)
composicion <- composicion %>%
  mutate(grupo = factor(columna_grupo, levels = orden_columnas,
                        labels = nombre_legible(orden_columnas)))

grafico_7 <- ggplot(composicion, aes(x = tamano, y = proporcion, fill = grupo)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.15) +
  scale_fill_viridis_d(option = "D", end = 0.95, direction = -1) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1,
                                                   decimal.mark = ","),
                     breaks = seq(0, 1, by = 0.25),
                     expand = expansion(mult = c(0, 0.01))) +
  coord_cartesian(ylim = c(0, 1)) +
  # La leyenda usa tres columnas y no repite un título a un lado.
  guides(fill = guide_legend(ncol = 3, byrow = TRUE, title = NULL)) +
  labs(title = "Composición del valor agrícola por grupo y tamaño",
       subtitle = "Participación de los 11 grupos en el valor total de cada categoría",
       x = "Categoría de tamaño", y = "Participación en el valor total",
       fill = NULL, caption = fuente) +
  estilo +
  theme(legend.text = element_text(size = 10),
        legend.key.width = grid::unit(0.6, "cm"),
        legend.spacing.x = grid::unit(0.35, "cm"))

guardar_grafico(grafico_7, "07_composicion_grupos.png", ancho = 13, alto = 8.5)

# RESUMEN FINAL -------------------------------------------------------------
# Si llega aquí, se guardaron los siete gráficos con los mismos datos de entrada.
cat("\nSCRIPT 03 TERMINADO CORRECTAMENTE\n")
cat("Base leída: ", archivo_base, "\n", sep = "")
cat("Identificadores utilizados: ", nrow(base), "\n", sep = "")
cat("Grupos de productos: ", length(columnas_grupos), "\n", sep = "")
cat("Gráficos guardados: 7\n")
cat("Carpeta de salida: ", carpeta_graficos, "\n", sep = "")
# No se sobrescribe ni modifica la base final del script 02.

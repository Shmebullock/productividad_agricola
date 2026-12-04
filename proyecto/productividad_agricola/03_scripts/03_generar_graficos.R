# =============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# SCRIPT 03: CREAR Y GUARDAR DIEZ GRÁFICOS
# =============================================================================
# ¿QUÉ HACE ESTE SCRIPT?
# - Abre SOLAMENTE la base final creada por el script 02.
# - Elabora diez gráficos descriptivos para la investigación.
# - Los tres últimos describen el nivel educativo, el riego y la fertilización
#   según el tamaño, usando porcentajes de respuestas válidas sin ponderar.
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
message("Paso 3/14: abriendo la base final del script 02...")
base <- readr::read_csv(
  archivo_base,
  col_types = readr::cols(.default = readr::col_guess(),
                          Identificador = readr::col_character()),
  show_col_types = FALSE
)

# Variables necesarias para los diez gráficos.
columnas_necesarias <- c(
  "Identificador", "sup_ha", "productividad_usd_ha",
  "valor_total_explotacion_usd", "categoria_tamano",
  "nivel_educativo", "riego", "fertilizantes"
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

# Comprueba las tres variables de control creadas por el script 02.
# Educación: 0 = ninguna, 1 = primaria, 2 = secundaria, 3 = superior,
# 4 = posgrado. Riego y fertilizantes: 1 = sí, 0 = no.
# Se admiten NA en las tres columnas; no se reemplazan por ceros.
comprobar(all(is.na(base$nivel_educativo) |
                base$nivel_educativo %in% 0:4),
         "Hay códigos incorrectos en nivel_educativo.")
comprobar(all(is.na(base$riego) | base$riego %in% c(0, 1)),
         "Hay códigos incorrectos en riego.")
comprobar(all(is.na(base$fertilizantes) | base$fertilizantes %in% c(0, 1)),
         "Hay códigos incorrectos en fertilizantes.")

# Se informa cuántos datos faltan por tamaño y variable. Solo se excluyen
# del denominador de SU gráfico; la base final no pierde observaciones.
faltantes_control <- base %>%
  group_by(tamano, .drop = FALSE) %>%
  summarise(total_identificadores = n(),
            sin_educacion = sum(is.na(nivel_educativo)),
            sin_riego = sum(is.na(riego)),
            sin_fertilizantes = sum(is.na(fertilizantes)),
            .groups = "drop")
message("Datos faltantes en las variables de control por tamaño:")
print(faltantes_control, width = Inf)

# PASO 4. DEFINIR EL ESTILO DE TODOS LOS GRÁFICOS ---------------------------
# Se usa el mismo diseño para que las diez figuras sean consistentes.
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

# Formato común de los porcentajes de las tres variables de control.
formato_porcentaje <- scales::label_percent(accuracy = 0.1, decimal.mark = ",")
# Etiquetas con el número de respuestas válidas de cada categoría de tamaño.
# El número n puede variar entre gráficos debido a los datos faltantes.
etiquetas_validos <- function(tabla) {
  setNames(paste0(as.character(tabla$tamano), "\n(n = ",
                  formato_numero(tabla$total_validos), ")"),
           as.character(tabla$tamano))
}
nota_control <- paste0(fuente,
  "\nPorcentajes sobre respuestas válidas de cada tamaño; n = respuestas válidas.",
  "\nResultados de la muestra analítica sin ponderaciones muestrales.")

# PASO 5. GRÁFICO 1: NÚMERO DE IDENTIFICADORES SEGÚN TAMAÑO ------------------
# Cuenta cuántos identificadores hay en cada categoría.
message("Paso 5/14: gráfico 1, distribución por tamaño...")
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
message("Paso 6/14: gráfico 2, distribución de superficie...")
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
message("Paso 7/14: gráfico 3, distribución de productividad...")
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
message("Paso 8/14: gráfico 4, productividad por tamaño...")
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
message("Paso 9/14: gráfico 5, relación tamaño-productividad...")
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
message("Paso 10/14: gráfico 6, productividad mediana por tamaño...")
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
message("Paso 11/14: gráfico 7, composición de los 11 grupos...")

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

# PASO 12. GRÁFICO 8: NIVEL EDUCATIVO SEGÚN EL TAMAÑO -----------------------
# Cuenta los cinco niveles educativos dentro de cada categoría de tamaño.
# Las barras apiladas suman 100 % de las respuestas válidas de cada tamaño.
# NA no significa ausencia de instrucción: el código 0 sí significa ninguna.
# Los porcentajes pequeños (< 5 %) no se etiquetan para evitar superposiciones,
# pero sus segmentos se conservan. Si no hay respuestas, se indica Sin datos.
message("Paso 12/14: gráfico 8, nivel educativo por tamaño...")

educacion <- base %>%
  filter(!is.na(nivel_educativo)) %>%
  mutate(educacion = factor(nivel_educativo,
                            levels = 0:4,
                            labels = c("Ninguna", "Primaria", "Secundaria",
                                       "Superior", "Posgrado"))) %>%
  count(tamano, educacion, name = "cantidad", .drop = FALSE) %>%
  group_by(tamano) %>%
  mutate(total_validos = sum(cantidad),
         proporcion = if_else(total_validos > 0,
                              cantidad / total_validos, NA_real_)) %>%
  ungroup()

validos_educacion <- faltantes_control %>%
  transmute(tamano, total_validos = total_identificadores - sin_educacion)

# Paleta ordenada de los niveles educativos y contraste de las etiquetas.
colores_educacion <- c("Ninguna" = "#440154", "Primaria" = "#3B528B",
                       "Secundaria" = "#21918C", "Superior" = "#5EC962",
                       "Posgrado" = "#DCE319")
colores_texto_educacion <- c("Ninguna" = "white", "Primaria" = "white",
                             "Secundaria" = "black", "Superior" = "black",
                             "Posgrado" = "black")

# Se mantienen las tres categorías de tamaño aunque alguna no tenga datos.
grafico_8 <- ggplot(filter(educacion, !is.na(proporcion)),
                    aes(x = tamano, y = proporcion, fill = educacion)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = if_else(proporcion >= 0.05,
                                formato_porcentaje(proporcion), ""),
                colour = educacion, group = educacion),
            position = position_stack(vjust = 0.5), size = 3.5,
            fontface = "bold", show.legend = FALSE) +
  geom_text(data = filter(validos_educacion, total_validos == 0),
            aes(x = tamano, y = 0.5, label = "Sin datos"),
            inherit.aes = FALSE, colour = "#666666") +
  scale_fill_manual(values = colores_educacion, drop = FALSE) +
  scale_colour_manual(values = colores_texto_educacion, guide = "none") +
  scale_x_discrete(limits = levels(base$tamano),
                   labels = etiquetas_validos(validos_educacion)) +
  scale_y_continuous(labels = formato_porcentaje,
                     breaks = seq(0, 1, by = 0.25),
                     expand = expansion(mult = c(0, 0.01))) +
  coord_cartesian(ylim = c(0, 1)) +
  guides(fill = guide_legend(nrow = 1, title = NULL)) +
  labs(title = "Nivel educativo según la categoría de tamaño",
       subtitle = "Distribución de los niveles de instrucción de la persona productora o responsable",
       x = "Categoría de tamaño", y = "Porcentaje de identificadores",
       fill = NULL,
       caption = paste0(nota_control, "\nSe etiquetan los segmentos de 5 % o más.")) +
  estilo

guardar_grafico(grafico_8, "08_nivel_educativo_por_tamano.png")

# PASO 13. GRÁFICO 9: USO DE RIEGO SEGÚN EL TAMAÑO --------------------------
# Riego = 1 cuando al menos un cultivo analizado usa riego; no implica que
# todos los cultivos lo usen. Riego = 0 cuando todos reportan que no lo usan.
# Se divide el número de respuestas afirmativas entre las respuestas válidas
# de cada tamaño. No se interpreta NA como No ni se mide superficie regada.
message("Paso 13/14: gráfico 9, uso de riego por tamaño...")

riego_tamano <- base %>%
  group_by(tamano, .drop = FALSE) %>%
  summarise(total_identificadores = n(),
            total_validos = sum(!is.na(riego)),
            utilizan_riego = sum(riego == 1, na.rm = TRUE),
            no_utilizan_riego = sum(riego == 0, na.rm = TRUE),
            datos_faltantes = sum(is.na(riego)),
            .groups = "drop") %>%
  mutate(proporcion = if_else(total_validos > 0,
                              utilizan_riego / total_validos, NA_real_))

# Las etiquetas indican el porcentaje y el eje X muestra el n válido.
# Se deja espacio por encima de 100 % solo para las etiquetas de las barras.
grafico_9 <- ggplot(filter(riego_tamano, !is.na(proporcion)),
                    aes(x = tamano, y = proporcion, fill = tamano)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = formato_porcentaje(proporcion)),
            vjust = -0.5, size = 4, fontface = "bold") +
  geom_text(data = filter(riego_tamano, total_validos == 0),
            aes(x = tamano, y = 0.5, label = "Sin datos"),
            inherit.aes = FALSE, colour = "#666666") +
  scale_fill_manual(values = colores_tamano) +
  scale_x_discrete(limits = levels(base$tamano),
                   labels = etiquetas_validos(riego_tamano)) +
  scale_y_continuous(labels = formato_porcentaje,
                     breaks = seq(0, 1, by = 0.25),
                     expand = expansion(mult = c(0, 0.08))) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Uso de riego según la categoría de tamaño",
       subtitle = "Uso de riego en al menos uno de los cultivos analizados",
       x = "Categoría de tamaño", y = "Porcentaje que utiliza riego",
       caption = nota_control) +
  estilo

guardar_grafico(grafico_9, "09_uso_riego_por_tamano.png")

# PASO 14. GRÁFICO 10: USO DE FERTILIZANTES SEGÚN EL TAMAÑO -----------------
# Fertilizantes = 1 cuando al menos un cultivo analizado utiliza fertilizantes;
# 0 cuando todos reportan que no los usan. No mide dosis ni superficie tratada.
# El porcentaje se obtiene sobre las respuestas válidas de cada tamaño.
# Se conservan los colores y la escala del gráfico de riego para compararlos.
message("Paso 14/14: gráfico 10, uso de fertilizantes por tamaño...")

fertilizantes_tamano <- base %>%
  group_by(tamano, .drop = FALSE) %>%
  summarise(total_identificadores = n(),
            total_validos = sum(!is.na(fertilizantes)),
            utilizan_fertilizantes = sum(fertilizantes == 1, na.rm = TRUE),
            no_utilizan_fertilizantes = sum(fertilizantes == 0, na.rm = TRUE),
            datos_faltantes = sum(is.na(fertilizantes)),
            .groups = "drop") %>%
  mutate(proporcion = if_else(total_validos > 0,
                              utilizan_fertilizantes / total_validos, NA_real_))

grafico_10 <- ggplot(filter(fertilizantes_tamano, !is.na(proporcion)),
                     aes(x = tamano, y = proporcion, fill = tamano)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = formato_porcentaje(proporcion)),
            vjust = -0.5, size = 4, fontface = "bold") +
  geom_text(data = filter(fertilizantes_tamano, total_validos == 0),
            aes(x = tamano, y = 0.5, label = "Sin datos"),
            inherit.aes = FALSE, colour = "#666666") +
  scale_fill_manual(values = colores_tamano) +
  scale_x_discrete(limits = levels(base$tamano),
                   labels = etiquetas_validos(fertilizantes_tamano)) +
  scale_y_continuous(labels = formato_porcentaje,
                     breaks = seq(0, 1, by = 0.25),
                     expand = expansion(mult = c(0, 0.08))) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Uso de fertilizantes según la categoría de tamaño",
       subtitle = "Uso de fertilizantes en al menos uno de los cultivos analizados",
       x = "Categoría de tamaño", y = "Porcentaje que utiliza fertilizantes",
       caption = nota_control) +
  estilo

guardar_grafico(grafico_10, "10_uso_fertilizantes_por_tamano.png")

# RESUMEN FINAL -------------------------------------------------------------
# Si llega aquí, se guardaron los diez gráficos con los mismos datos de entrada.
cat("\nSCRIPT 03 TERMINADO CORRECTAMENTE\n")
cat("Base leída: ", archivo_base, "\n", sep = "")
cat("Identificadores utilizados: ", nrow(base), "\n", sep = "")
cat("Grupos de productos: ", length(columnas_grupos), "\n", sep = "")
cat("Variables de control: 3\n")
cat("Gráficos guardados: 10\n")
cat("Carpeta de salida: ", carpeta_graficos, "\n", sep = "")
# No se sobrescribe ni modifica la base final del script 02.

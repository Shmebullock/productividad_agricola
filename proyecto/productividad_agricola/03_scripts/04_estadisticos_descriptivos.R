# =============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# SCRIPT 04: CREAR Y GUARDAR DOS TABLAS DE ESTADÍSTICOS DESCRIPTIVOS
# =============================================================================
# ¿QUÉ HACE ESTE SCRIPT?
# - Abre SOLAMENTE la base final creada por el script 02.
# - Calcula los estadísticos generales de las cuatro variables cuantitativas.
# - Compara la productividad y las variables de control por tamaño.
# - Guarda las dos tablas en PNG (300 dpi) y LaTeX (.tex).
#
# IMPORTANTE:
# - No lee las bases originales del INEC, el Excel de precios ni la base 01.
# - No vuelve a depurar datos ni cambia los cálculos de productividad.
# - Cada fila de la base final representa un Identificador (cuestionario).
# - Los porcentajes de educación, riego y fertilizantes se calculan sobre
#   las respuestas válidas de cada variable y categoría de tamaño.
# - Los datos faltantes se informan por separado; no se reemplazan por cero.
# - Los resultados describen la muestra analítica sin ponderación muestral.
# - No se estiman modelos econométricos ni se realizan pruebas de hipótesis.
#
# ORGANIZACIÓN ESPERADA:
# productividad_agricola/
#   02_datos_procesados/
#     02_base_unidades_limpia.csv     <- única entrada de este script
#   03_scripts/
#     04_estadisticos_descriptivos.R  <- este archivo
#   Resultados/                     <- carpeta existente (nombre flexible)
#
# SALIDAS (en la carpeta de resultados existente):
#   01_estadisticos_generales.png
#   01_estadisticos_generales.tex
#   02_estadisticos_por_tamano.png
#   02_estadisticos_por_tamano.tex
#
# PARA EJECUTARLO:
#   Rscript 03_scripts/04_estadisticos_descriptivos.R
# También puede abrir el proyecto en RStudio y ejecutar este archivo.
# Para incluir los .tex en el artículo: cargar booktabs y graphicx en el
# preámbulo de LaTeX y usar \input{ruta/al/archivo.tex}.
# =============================================================================

# PASO 1. PREPARAR LOS PAQUETES ---------------------------------------------
# readr lee el CSV; stats calcula los estadísticos; grid y grDevices dibujan
# las tablas en PNG. Los últimos tres vienen incluidos en R, por lo que no
# necesitamos un navegador ni una instalación de LaTeX para generar archivos.
paquetes <- c("readr")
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

# PASO 2. ENCONTRAR LAS CARPETAS DEL PROYECTO --------------------------------
# Se mantiene el procedimiento de los scripts anteriores: buscar la raíz
# desde el proyecto abierto o desde la ubicación del propio script.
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

# NO se crea una carpeta nueva. Se busca la carpeta de resultados existente
# en la raíz, con o sin prefijo numérico (por ejemplo, Resultados, resultados
# o 05_resultados). Si tiene otro nombre o ubicación, puede indicarse aquí
# su ruta relativa a la raíz, por ejemplo "06_resultados".
carpeta_resultados_relativa <- NULL
if (is.null(carpeta_resultados_relativa)) {
  carpetas <- list.dirs(raiz, full.names = TRUE, recursive = FALSE)
  coincidencias <- carpetas[grepl("^([0-9]+[_. -]*)?resultados$",
                                  basename(carpetas), ignore.case = TRUE)]
  comprobar(length(coincidencias) == 1L,
           paste0("No se encontró una única carpeta de resultados existente. ",
                  "Indique su ruta en 'carpeta_resultados_relativa' (paso 2)."))
  carpeta_resultados <- coincidencias[1]
} else {
  carpeta_resultados <- file.path(raiz, carpeta_resultados_relativa)
}
comprobar(dir.exists(carpeta_resultados),
         "La carpeta de resultados indicada no existe. No se creará otra carpeta.")

# PASO 3. ABRIR Y COMPROBAR LA BASE FINAL -----------------------------------
# Se lee únicamente la base 02. Identificador se conserva como texto para
# mantener sus 17 dígitos. Las variables cuantitativas y los controles se
# leen como números, incluso si alguna columna de control está toda vacía.
message("Paso 3/8: abriendo y comprobando la base final...")
base <- readr::read_csv(
  archivo_base,
  na = c("", "NA"),
  col_types = readr::cols(
    .default = readr::col_guess(), Identificador = readr::col_character(),
    sup_ha = readr::col_double(), superficie_transitoria_ha = readr::col_double(),
    valor_total_explotacion_usd = readr::col_double(),
    productividad_usd_ha = readr::col_double(),
    categoria_tamano = readr::col_character(),
    nivel_educativo = readr::col_double(), riego = readr::col_double(),
    fertilizantes = readr::col_double()
  ), show_col_types = FALSE
)

columnas_necesarias <- c(
  "Identificador", "sup_ha", "superficie_transitoria_ha",
  "valor_total_explotacion_usd", "productividad_usd_ha", "categoria_tamano",
  "nivel_educativo", "riego", "fertilizantes"
)
faltan_columnas <- setdiff(columnas_necesarias, names(base))
comprobar(length(faltan_columnas) == 0,
         paste0("Faltan columnas en la base final: ",
                paste(faltan_columnas, collapse = ", "),
                ". Ejecute el script 02 actualizado."))
comprobar(nrow(readr::problems(base)) == 0L,
         "Hay problemas de lectura del CSV. Revise readr::problems(base).")
comprobar(nrow(base) == 6678L && !anyNA(base$Identificador) &&
            all(nzchar(base$Identificador)) && !anyDuplicated(base$Identificador),
         "Se esperaban 6.678 identificadores únicos y no vacíos del script 02.")

# Se comprueban las variables principales sin eliminar observaciones.
comprobar(all(is.finite(base$sup_ha)) && all(base$sup_ha > 0),
         "La superficie total tiene valores vacíos, infinitos o no positivos.")
comprobar(all(is.finite(base$superficie_transitoria_ha)) &&
            all(base$superficie_transitoria_ha > 0),
         "La superficie transitoria tiene valores no válidos.")
comprobar(all(is.finite(base$valor_total_explotacion_usd)) &&
            all(base$valor_total_explotacion_usd >= 0),
         "El valor bruto de producción tiene valores no válidos.")
comprobar(all(is.finite(base$productividad_usd_ha)) &&
            all(base$productividad_usd_ha >= 0),
         "La productividad tiene valores no válidos.")
comprobar(!anyNA(base$categoria_tamano) &&
            all(base$categoria_tamano %in% c("Pequena", "Mediana", "Grande")),
         "La clasificación de tamaño debe ser Pequena, Mediana o Grande.")

# Se admiten NA en los controles, pero no códigos distintos a los acordados.
comprobar(all(is.na(base$nivel_educativo) | base$nivel_educativo %in% 0:4),
         "Hay códigos incorrectos en nivel_educativo.")
comprobar(all(is.na(base$riego) | base$riego %in% c(0, 1)),
         "Hay códigos incorrectos en riego.")
comprobar(all(is.na(base$fertilizantes) | base$fertilizantes %in% c(0, 1)),
         "Hay códigos incorrectos en fertilizantes.")

# PASO 4. DEFINIR EL FORMATO Y ESTILO DE LAS TABLAS -------------------------
# Se conservan los resultados numéricos sin redondear durante los cálculos.
# Solo se cambia su presentación al generar las tablas: dos decimales,
# coma decimal, punto de miles y conteos enteros. Un guion largo indica
# un estadístico no disponible (por ejemplo, si no hay respuestas válidas).
message("Paso 4/8: definiendo el formato de las tablas...")
formato_numero <- function(x, decimales = 2L) {
  salida <- rep("—", length(x))
  validos <- is.finite(x)
  salida[validos] <- formatC(x[validos], format = "f", digits = decimales,
                             big.mark = ".", decimal.mark = ",")
  salida
}

# El porcentaje se calcula sobre datos válidos de la VARIABLE correspondiente.
# Una categoría sin respuestas válidas no tiene porcentaje calculable.
porcentaje_valido <- function(x, codigo) {
  n_validos <- sum(!is.na(x))
  if (n_validos == 0L) return(NA_real_)
  100 * sum(x == codigo, na.rm = TRUE) / n_validos
}

fuente <- "Fuente: elaboración propia con la base final ESPAC 2025 (script 02)."

# PASO 5. CALCULAR LA TABLA 1: ESTADÍSTICOS DESCRIPTIVOS GENERALES ----------
# Se resumen las cuatro variables cuantitativas de toda la muestra.
# N es el número de observaciones válidas. La desviación estándar es la
# muestral, calculada por sd() con denominador n - 1.
message("Paso 5/8: calculando los estadísticos generales...")
variables <- c("sup_ha", "superficie_transitoria_ha",
               "valor_total_explotacion_usd", "productividad_usd_ha")
etiquetas <- c("Superficie total (ha)", "Superficie transitoria (ha)",
               "Valor bruto de producción (USD)", "Productividad económica (USD/ha)")

resumir_variable <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0L) return(c(0, rep(NA_real_, 5)))
  c(n, mean(x), stats::median(x), stats::sd(x), min(x), max(x))
}

# La matriz numérica conserva la precisión original para comprobaciones.
tabla1_numerica <- t(vapply(variables, function(v) {
  resumir_variable(base[[v]])
}, numeric(6)))
colnames(tabla1_numerica) <- c("N", "Media", "Mediana", "D.E.", "Mínimo", "Máximo")
rownames(tabla1_numerica) <- etiquetas

# Se construye la versión de presentación sin modificar la matriz numérica.
tabla1 <- cbind(
  Variable = etiquetas,
  N = formato_numero(tabla1_numerica[, "N"], 0L),
  Media = formato_numero(tabla1_numerica[, "Media"]),
  Mediana = formato_numero(tabla1_numerica[, "Mediana"]),
  `D.E.` = formato_numero(tabla1_numerica[, "D.E."]),
  `Mínimo` = formato_numero(tabla1_numerica[, "Mínimo"]),
  `Máximo` = formato_numero(tabla1_numerica[, "Máximo"])
)
titulo1 <- "Tabla 1. Estadísticos descriptivos generales"
notas1 <- c(
  fuente,
  "Nota: N = observaciones válidas; D.E. = desviación estándar muestral.",
  "La superficie transitoria incluye los terrenos TRANSITORIO y BARBECHO seleccionados en el script 02.",
  "El valor bruto es estimado y no equivale a ganancias. Estadísticos sin ponderación muestral."
)

# PASO 6. CALCULAR LA TABLA 2: ESTADÍSTICOS SEGÚN EL TAMAÑO -----------------
# La primera sección compara el número de identificadores, la superficie
# y la productividad. Las siguientes describen las tres variables de control.
# No se calcula la media del nivel educativo, pues sus códigos son categorías.
# El uso de riego/fertilizantes significa que al menos un cultivo analizado
# utiliza la práctica. Los NA no se interpretan como respuestas negativas.
message("Paso 6/8: calculando los estadísticos por tamaño...")

resumir_tamano <- function(datos) {
  n <- nrow(datos)
  c(
    n,
    100 * n / nrow(base),
    if (n > 0L) mean(datos$sup_ha) else NA_real_,
    if (n > 0L) mean(datos$productividad_usd_ha) else NA_real_,
    if (n > 0L) stats::median(datos$productividad_usd_ha) else NA_real_,
    if (n > 1L) stats::sd(datos$productividad_usd_ha) else NA_real_,
    NA_real_, # Encabezado: nivel educativo.
    vapply(0:4, function(codigo) porcentaje_valido(datos$nivel_educativo, codigo),
           numeric(1)),
    NA_real_, # Encabezado: prácticas agrícolas.
    porcentaje_valido(datos$riego, 1),
    porcentaje_valido(datos$fertilizantes, 1),
    NA_real_, # Encabezado: datos faltantes.
    sum(is.na(datos$nivel_educativo)),
    sum(is.na(datos$riego)),
    sum(is.na(datos$fertilizantes))
  )
}

# Se conserva el orden Pequeña, Mediana, Grande. La columna Total se calcula
# sobre toda la muestra; NO es el promedio de las tres columnas anteriores.
categorias <- c("Pequena", "Mediana", "Grande")
tabla2_numerica <- vapply(categorias, function(categoria) {
  resumir_tamano(base[base$categoria_tamano == categoria, , drop = FALSE])
}, numeric(19))
tabla2_numerica <- cbind(tabla2_numerica, Total = resumir_tamano(base))
colnames(tabla2_numerica) <- c("Pequeña", "Mediana", "Grande", "Total")

indicadores <- c(
  "Número de identificadores", "Participación (%)", "Superficie media (ha)",
  "Productividad media (USD/ha)", "Productividad mediana (USD/ha)",
  "D.E. de la productividad (USD/ha)",
  "Nivel educativo (%)", "Sin instrucción", "Primaria", "Secundaria",
  "Superior", "Posgrado", "Prácticas agrícolas (%)", "Utiliza riego",
  "Utiliza fertilizantes", "Datos faltantes (n)", "Nivel educativo", "Riego",
  "Fertilizantes"
)
rownames(tabla2_numerica) <- indicadores

# Validaciones de conteos y porcentajes antes de generar archivos.
comprobar(sum(tabla2_numerica[1, 1:3]) == nrow(base) &&
            abs(sum(tabla2_numerica[2, 1:3]) - 100) < 1e-8,
         "Los conteos o las participaciones por tamaño no coinciden con el total.")
for (j in seq_len(ncol(tabla2_numerica))) {
  n <- tabla2_numerica[1, j]
  faltantes <- tabla2_numerica[17:19, j]
  comprobar(all(faltantes >= 0 & faltantes <= n),
           "Los conteos de datos faltantes no son válidos.")
  p_educacion <- tabla2_numerica[8:12, j]
  comprobar(if (n - faltantes[1] > 0) {
    all(is.finite(p_educacion)) && abs(sum(p_educacion) - 100) < 1e-8
  } else all(is.na(p_educacion)),
  "Los porcentajes educativos no coinciden con las respuestas válidas.")
  p_practicas <- tabla2_numerica[14:15, j]
  comprobar(all(ifelse(n - faltantes[2:3] > 0,
                       is.finite(p_practicas) & p_practicas >= 0 & p_practicas <= 100,
                       is.na(p_practicas))),
           "Los porcentajes de prácticas agrícolas no son válidos.")
}

# Las filas de encabezado de sección se muestran sin cifras.
filas_seccion <- c(7L, 13L, 16L)
filas_conteo <- c(1L, 17L, 18L, 19L)
valores_tabla2 <- matrix("", nrow = length(indicadores), ncol = 4,
                         dimnames = list(NULL, colnames(tabla2_numerica)))
for (i in setdiff(seq_along(indicadores), filas_seccion)) {
  valores_tabla2[i, ] <- formato_numero(tabla2_numerica[i, ],
                                        if (i %in% filas_conteo) 0L else 2L)
}
tabla2 <- cbind(Indicador = indicadores, valores_tabla2)
titulo2 <- "Tabla 2. Estadísticos descriptivos según la categoría de tamaño"
notas2 <- c(
  fuente,
  "Nota: porcentajes de controles sobre respuestas válidas de cada variable y tamaño; — = no disponible.",
  "Riego y fertilizantes: uso en al menos un cultivo transitorio analizado. D.E. = desviación estándar.",
  "El total se calcula sobre toda la muestra. Datos sin ponderación muestral."
)

# PASO 7. GENERAR Y GUARDAR LAS TABLAS EN PNG Y LATEX -----------------------
# Las dos versiones usan las mismas matrices de presentación para evitar
# diferencias de cifras. El diseño es académico: fondo blanco, texto negro,
# cifras alineadas a la derecha y líneas horizontales sin bordes verticales.
message("Paso 7/8: guardando las tablas en PNG y LaTeX...")

# Dibuja una tabla con grid (incluido en R) y la guarda en PNG a 300 dpi.
# Las anchuras de las columnas se calculan según el contenido real, para
# evitar que se superpongan los números o que se corten las etiquetas.
guardar_tabla_png <- function(tabla, titulo, notas, nombre, secciones = integer()) {
  destino <- file.path(carpeta_resultados, nombre)
  # Se calcula la anchura con el mismo dispositivo y tamaño de letra.
  # El archivo temporal se elimina y no queda en la carpeta de resultados.
  temporal <- tempfile(fileext = ".png")
  on.exit(unlink(temporal), add = TRUE)
  argumentos_png <- list(width = 10, height = 4, units = "in", res = 300,
                         bg = "white")
  if (capabilities("cairo")) argumentos_png$type <- "cairo"
  do.call(grDevices::png, c(list(filename = temporal), argumentos_png))
  dispositivo_medicion <- grDevices::dev.cur()
  on.exit(if (dispositivo_medicion %in% grDevices::dev.list()) {
    grDevices::dev.off(dispositivo_medicion)
  }, add = TRUE)
  grid::grid.newpage()
  ancho_texto <- function(x, tam = 11, negrita = FALSE) {
    vapply(x, function(texto) {
      grob <- grid::textGrob(texto, gp = grid::gpar(fontfamily = "sans",
                              fontsize = tam, fontface = if (negrita) "bold" else "plain"))
      grid::convertWidth(grid::grobWidth(grob), "inches", valueOnly = TRUE)
    }, numeric(1))
  }
  anchos <- vapply(seq_len(ncol(tabla)), function(j) {
    max(c(ancho_texto(colnames(tabla)[j], negrita = TRUE),
          ancho_texto(tabla[, j]),
          if (j == 1L && length(secciones)) ancho_texto(tabla[secciones, j], negrita = TRUE))) + 0.34
  }, numeric(1))
  ancho <- max(sum(anchos) + 0.64, ancho_texto(titulo, 15, TRUE) + 0.64,
               max(ancho_texto(notas, 10)) + 0.64)
  # Si el título o las notas son más anchos, se distribuye el espacio extra.
  anchos <- anchos + (ancho - 0.64 - sum(anchos)) / ncol(tabla)
  grDevices::dev.off(dispositivo_medicion)

  alto_fila <- 0.34
  alto <- 1.30 + nrow(tabla) * alto_fila + length(notas) * 0.23
  argumentos_png$width <- ancho
  argumentos_png$height <- alto
  do.call(grDevices::png, c(list(filename = destino), argumentos_png))
  dispositivo_final <- grDevices::dev.cur()
  on.exit(if (dispositivo_final %in% grDevices::dev.list()) {
    grDevices::dev.off(dispositivo_final)
  }, add = TRUE)
  grid::grid.newpage()

  bordes <- 0.32 + c(0, cumsum(anchos))
  texto <- function(etiqueta, x, y, tam = 11, negrita = FALSE, just = "left") {
    grid::grid.text(etiqueta, x = grid::unit(x, "inches"),
                    y = grid::unit(alto - y, "inches"),
                    just = c(just, "centre"),
                    gp = grid::gpar(fontfamily = "sans", fontsize = tam,
                                    fontface = if (negrita) "bold" else "plain",
                                    col = "black"))
  }
  linea <- function(y, grosor = 0.7) {
    grid::grid.lines(x = grid::unit(c(bordes[1], tail(bordes, 1)), "inches"),
                     y = grid::unit(rep(alto - y, 2), "inches"),
                     gp = grid::gpar(col = "black", lwd = grosor))
  }

  texto(titulo, bordes[1], 0.30, tam = 15, negrita = TRUE)
  inicio <- 0.60
  linea(inicio, 1.2)
  for (j in seq_len(ncol(tabla))) {
    x <- if (j == 1L) bordes[j] + 0.12 else bordes[j + 1L] - 0.12
    texto(colnames(tabla)[j], x, inicio + alto_fila / 2,
          negrita = TRUE, just = if (j == 1L) "left" else "right")
  }
  linea(inicio + alto_fila)

  for (i in seq_len(nrow(tabla))) {
    y <- inicio + i * alto_fila
    es_seccion <- i %in% secciones
    if (es_seccion) linea(y, 0.5)
    for (j in seq_len(ncol(tabla))) {
      x <- if (j == 1L) bordes[j] + 0.12 else bordes[j + 1L] - 0.12
      texto(tabla[i, j], x, y + alto_fila / 2,
            negrita = es_seccion, just = if (j == 1L) "left" else "right")
    }
  }
  final <- inicio + (nrow(tabla) + 1) * alto_fila
  linea(final, 1.2)
  for (i in seq_along(notas)) {
    texto(notas[i], bordes[1], final + 0.17 + (i - 1) * 0.23, tam = 10)
  }
  grDevices::dev.off(dispositivo_final)
  message("  Guardado: ", destino)
}

# Protege los caracteres especiales de LaTeX (por ejemplo, el signo %).
# Se recorren los caracteres una sola vez para no volver a escapar las barras.
escapar_latex <- function(x) {
  equivalencias <- c("\\" = "\\textbackslash{}", "{" = "\\{", "}" = "\\}",
                     "$" = "\\$", "&" = "\\&", "#" = "\\#", "_" = "\\_",
                     "%" = "\\%", "~" = "\\textasciitilde{}",
                     "^" = "\\textasciicircum{}", "—" = "\\textemdash{}")
  vapply(x, function(s) {
    caracteres <- strsplit(enc2utf8(s), "", fixed = TRUE)[[1]]
    especiales <- caracteres %in% names(equivalencias)
    caracteres[especiales] <- unname(equivalencias[caracteres[especiales]])
    paste0(caracteres, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

# El archivo .tex contiene una tabla lista para incluir con \input{}.
# booktabs dibuja las líneas horizontales; graphicx ajusta el ancho a la
# página. No se compila un PDF ni se necesita tener LaTeX instalado en R.
# El artículo asigna automáticamente el número a cada tabla mediante caption.
guardar_tabla_latex <- function(tabla, titulo, notas, nombre, etiqueta,
                                secciones = integer()) {
  destino <- file.path(carpeta_resultados, nombre)
  columnas <- paste0("l", paste(rep("r", ncol(tabla) - 1L), collapse = ""))
  titulo_latex <- sub("^Tabla [0-9]+\\. ", "", titulo)
  fin_fila <- " \\\\"
  encabezado <- paste0("\\textbf{", escapar_latex(colnames(tabla)), "}")
  lineas <- c(
    "% Tabla generada automáticamente por 04_estadisticos_descriptivos.R",
    "% Requiere \\usepackage{booktabs,graphicx} en el preámbulo.",
    "\\begin{table}[htbp]", "\\centering", "\\small",
    paste0("\\caption{", escapar_latex(titulo_latex), "}"),
    paste0("\\label{", etiqueta, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    paste0("\\begin{tabular}{@{}", columnas, "@{}}"),
    "\\toprule", paste0(paste(encabezado, collapse = " & "), fin_fila),
    "\\midrule"
  )
  for (i in seq_len(nrow(tabla))) {
    if (i %in% secciones) {
      lineas <- c(lineas, "\\midrule",
                  paste0("\\multicolumn{", ncol(tabla), "}{@{}l}{\\textbf{",
                         escapar_latex(tabla[i, 1]), "}}", fin_fila))
    } else {
      lineas <- c(lineas, paste0(paste(escapar_latex(tabla[i, ]),
                                       collapse = " & "), fin_fila))
    }
  }
  lineas <- c(lineas, "\\bottomrule", "\\end{tabular}%", "}",
              "\\par\\smallskip", "\\begin{minipage}{\\linewidth}",
              "\\footnotesize\\raggedright",
              paste0(escapar_latex(notas), "\\par"),
              "\\end{minipage}", "\\end{table}")
  writeLines(enc2utf8(lineas), destino, useBytes = TRUE)
  message("  Guardado: ", destino)
}

guardar_tabla_png(tabla1, titulo1, notas1, "01_estadisticos_generales.png")
guardar_tabla_latex(tabla1, titulo1, notas1, "01_estadisticos_generales.tex",
                    "tab:estadisticos-generales")
guardar_tabla_png(tabla2, titulo2, notas2, "02_estadisticos_por_tamano.png",
                  secciones = filas_seccion)
guardar_tabla_latex(tabla2, titulo2, notas2, "02_estadisticos_por_tamano.tex",
                    "tab:estadisticos-por-tamano", secciones = filas_seccion)

# PASO 8. RESUMEN FINAL ----------------------------------------------------
# Se muestran las dos tablas en la consola para poder revisar los cálculos.
# Se comprueba que los cuatro archivos existan antes de anunciar el final.
message("Paso 8/8: comprobando los archivos y mostrando los resultados...")
archivos_salida <- file.path(carpeta_resultados, c(
  "01_estadisticos_generales.png", "01_estadisticos_generales.tex",
  "02_estadisticos_por_tamano.png", "02_estadisticos_por_tamano.tex"
))
comprobar(all(file.exists(archivos_salida)) &&
            all(file.info(archivos_salida)$size > 0),
         "No se guardaron correctamente los cuatro archivos esperados.")
cat("\n", titulo1, "\n", sep = "")
print(tabla1, quote = FALSE)
cat("\n", titulo2, "\n", sep = "")
print(tabla2, quote = FALSE)
cat("\nSCRIPT 04 TERMINADO CORRECTAMENTE\n")
cat("Base leída: ", archivo_base, "\n", sep = "")
cat("Identificadores utilizados: ", nrow(base), "\n", sep = "")
cat("Tablas generadas: 2\n")
cat("Archivos guardados: 4 (2 PNG y 2 LaTeX)\n")
cat("Carpeta de salida: ", carpeta_resultados, "\n", sep = "")
# No se sobrescribe ni modifica la base final del script 02.

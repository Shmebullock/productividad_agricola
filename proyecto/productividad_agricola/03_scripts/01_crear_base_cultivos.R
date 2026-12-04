# ============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# SCRIPT 01: CREAR LA BASE DE CULTIVOS CON PRECIOS AJUSTADOS
# ============================================================================
# ¿QUÉ HACE ESTE SCRIPT?
# 1. Lee las tres bases originales del INEC.
# 2. Une cada cultivo con su terreno y con los datos del cuestionario.
# 3. Aplica las exclusiones y los filtros ya definidos en la investigación.
# 4. Incorpora el nuevo catálogo de precios de la hoja "Productos".
# 5. Calcula el valor de cada registro: toneladas × precio ajustado (USD/t).
# 6. Recodifica el uso de riego y fertilizantes por registro de cultivo.
# 7. Comprueba los resultados y guarda la primera base procesada.
#
# CARPETAS QUE DEBEN EXISTIR EN EL REPOSITORIO:
# productividad_agricola/
#   01_data_cruda/
#     INEC_ctnac_BD_2025.csv
#     INEC_sunac_BD_2025.csv
#     INEC_cgnac_BD_2025.csv
#     Precios_productos.xlsx
#   03_scripts/
#     00_exclusiones_estructurales.csv
#     01_crear_base_cultivos.R     <- este archivo
#
# SALIDAS (se guardan en 02_datos_procesados/):
#   01_exclusiones_otros.csv
#   01_base_cultivos_limpia.csv
#
# PARA EJECUTARLO:
# - En RStudio: abra el archivo del proyecto (.Rproj), luego ejecute este script.
# - Desde una terminal, ubicada en la raíz del repositorio:
#     Rscript 03_scripts/01_crear_base_cultivos.R
# - También puede ejecutarse desde otra carpeta si se usa la ruta del script.
# ============================================================================

# PASO 1. PREPARAR LOS PAQUETES Y ENCONTRAR LAS CARPETAS -----------------------
# Los paquetes permiten leer CSV/Excel, organizar datos y trabajar con textos.
# Si falta alguno, R intentará instalarlo desde CRAN (requiere conexión).
paquetes <- c("readr", "dplyr", "stringr", "readxl")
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

# Esta versión de dplyr permite controlar que las uniones no dupliquen filas.
if (packageVersion("dplyr") < "1.1.0") {
  stop("Se necesita dplyr 1.1.0 o posterior. Actualícelo e intente de nuevo.",
       call. = FALSE)
}

# Encuentra la raíz del repositorio sin depender de una ruta fija en cada equipo.
# Funciona al abrir el proyecto, usar source() o ejecutar con Rscript.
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
    if (dir.exists(file.path(candidato, "01_data_cruda")) &&
        dir.exists(file.path(candidato, "03_scripts"))) {
      return(candidato)
    }
  }
  stop(paste0(
    "No se encontró la carpeta principal del proyecto. ",
    "Compruebe que existan '01_data_cruda' y '03_scripts' ",
    "y que el script esté dentro de '03_scripts'."
  ), call. = FALSE)
}

raiz <- encontrar_raiz()
carpeta_cruda <- file.path(raiz, "01_data_cruda")
carpeta_scripts <- file.path(raiz, "03_scripts")
carpeta_salida <- file.path(raiz, "02_datos_procesados")
dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)

# Verifica los cinco archivos necesarios antes de comenzar.
entradas <- c(
  file.path(carpeta_cruda, "INEC_ctnac_BD_2025.csv"),
  file.path(carpeta_cruda, "INEC_sunac_BD_2025.csv"),
  file.path(carpeta_cruda, "INEC_cgnac_BD_2025.csv"),
  file.path(carpeta_cruda, "Precios_productos.xlsx"),
  file.path(carpeta_scripts, "00_exclusiones_estructurales.csv")
)
if (any(!file.exists(entradas))) {
  stop("Faltan archivos de entrada:\n- ",
       paste(entradas[!file.exists(entradas)], collapse = "\n- "),
       call. = FALSE)
}

# Función corta: detiene el proceso y explica qué control no se cumplió.
comprobar <- function(condicion, mensaje) {
  if (!isTRUE(condicion)) stop(mensaje, call. = FALSE)
}

# PASO 2. LEER LOS TRES ARCHIVOS ORIGINALES DEL INEC -------------------------
# Los CSV del INEC usan punto y coma como separador y coma para los decimales.
# Identificador se lee como texto para conservar exactamente sus 17 dígitos.
# ct_prod y ct_k511ha se leen como números, incluso cuando un decimal empieza
# directamente con coma (por ejemplo, ",045").
# ct_riego y ct_aferti se leen como texto para revisar sus códigos originales
# sin convertir una respuesta no reconocida en un dato faltante al leer.
message("Paso 2/9: leyendo las bases originales del INEC...")
loc_inec <- locale(decimal_mark = ",", grouping_mark = ".", encoding = "UTF-8")

ct <- read_delim(
  entradas[1], delim = ";", locale = loc_inec, na = c("", " "),
  col_types = cols(
    .default = col_guess(), Identificador = col_character(),
    ct_numt = col_character(), ct_numl = col_character(),
    rc_clacul = col_character(), ct_prod = col_double(),
    ct_k511ha = col_double(), ct_sehibrinter = col_double(),
    ct_riego = col_character(), ct_aferti = col_character()
  ), show_col_types = FALSE
)
su <- read_delim(
  entradas[2], delim = ";", locale = loc_inec,
  col_types = cols(.default = col_guess(), Identificador = col_character(),
                   su_numt = col_character()),
  show_col_types = FALSE
)
cg <- read_delim(
  entradas[3], delim = ";", locale = loc_inec,
  col_types = cols(.default = col_guess(), Identificador = col_character()),
  show_col_types = FALSE
)

# Verifica que existan las dos variables de control en la base de cultivos.
comprobar(all(c("ct_riego", "ct_aferti") %in% names(ct)),
         "Faltan ct_riego o ct_aferti en la base original de cultivos (CT).")

# Se mantienen los controles definidos para las bases ESPAC 2025 originales.
comprobar(nrow(ct) == 13666 && nrow(su) == 84538 && nrow(cg) == 38228,
         "Los CSV del INEC no tienen la cantidad de filas esperada para 2025.")
comprobar(n_distinct(cg$Identificador) == nrow(cg),
         "Hay identificadores repetidos en la base de características (CG).")
comprobar(n_distinct(paste(su$Identificador, su$su_numt)) == nrow(su),
         "Hay terrenos repetidos en la base de superficies (SU).")

# PASO 3. UNIR CULTIVOS, TERRENOS Y CARACTERÍSTICAS --------------------------
# Un cultivo se relaciona con su terreno usando dos datos:
#   Identificador del cuestionario + número de terreno.
# Las características generales se relacionan solo por Identificador.
# Así no se confunde un terreno con otro ni se multiplican las filas.
message("Paso 3/9: uniendo cultivos con sus terrenos...")
terrenos <- su %>%
  transmute(Identificador, ct_numt = su_numt,
            su_k202ha, categoria_uso_suelo = su_categoria)
caracteristicas <- cg %>% select(Identificador, sup_ha)

ct_unida <- ct %>%
  left_join(terrenos, by = c("Identificador", "ct_numt"),
            relationship = "many-to-one") %>%
  left_join(caracteristicas, by = "Identificador",
            relationship = "many-to-one")

comprobar(nrow(ct_unida) == nrow(ct),
         "La unión modificó la cantidad original de registros de cultivos.")
comprobar(!anyNA(ct_unida$su_k202ha) && !anyNA(ct_unida$sup_ha),
         "Hay cultivos sin superficie del terreno o del cuestionario.")

# PASO 4. APLICAR LAS EXCLUSIONES Y FILTROS YA ESTABLECIDOS -----------------
# Se usa la lista de 200 identificadores ya justificada en el informe.
# No se vuelven a evaluar ni a cambiar sus motivos de exclusión.
# Después se conservan los registros con producción y área cosechada positivas.
message("Paso 4/9: aplicando las exclusiones ya establecidas...")
excl_estructurales <- read_csv(
  entradas[5],
  col_types = cols(Identificador = col_character(),
                   motivo_exclusion = col_character()),
  show_col_types = FALSE
)
comprobar(nrow(excl_estructurales) == 200 &&
            n_distinct(excl_estructurales$Identificador) == 200,
         "El CSV de exclusiones debe contener los 200 identificadores únicos acordados.")

ct_elegible <- ct_unida %>%
  anti_join(excl_estructurales, by = "Identificador") %>%
  filter(!is.na(ct_prod), !is.na(ct_k511ha),
         ct_prod > 0, ct_k511ha > 0)

# PASO 5. EXCLUIR IDENTIFICADORES CON 'OTROS TRANSITORIOS' ------------------
# Si un registro elegible dice 'OTROS TRANSITORIOS', se retiran TODOS los
# registros de ese mismo identificador, como en el script original.
# Se guarda una lista para que esta decisión sea visible y verificable.
# El código 592 (maní en cáscara) NO se excluye.
message("Paso 5/9: identificando 'OTROS TRANSITORIOS'...")
ids_otros <- ct_elegible %>%
  filter(str_to_upper(str_trim(rc_clacul)) == "OTROS TRANSITORIOS") %>%
  distinct(Identificador)
write_csv(ids_otros, file.path(carpeta_salida, "01_exclusiones_otros.csv"),
          na = "")
ct_elegible <- ct_elegible %>% anti_join(ids_otros, by = "Identificador")

# PASO 6. LEER EL NUEVO CATÁLOGO DE PRECIOS -------------------------------
# La hoja 'Productos' del Excel contiene nueve columnas:
# Producto | Registros válidos | Presentación (ESPAC) | Grupo |
# Precio supermercado (USD) | Medida del precio | Precio (USD/t) |
# Factor del grupo | Precio ajustado (USD/t)
#
# Se localizan por su ENCABEZADO, no por números fijos de fila o columna.
# La hoja 'Factores' no se recalcula: usamos los factores de 'Productos'.
# 'Registros válidos' es informativo; NO sirve para excluir observaciones.
message("Paso 6/9: leyendo la hoja 'Productos' del nuevo Excel...")
hojas <- excel_sheets(entradas[4])
comprobar("Productos" %in% hojas,
         "El Excel no tiene una hoja llamada 'Productos'.")

precios_brutos <- read_excel(entradas[4], sheet = "Productos",
                             .name_repair = "minimal")

# Convierte títulos como 'Precio ajustado (USD/t)' a 'precio_ajustado_usd_t'.
# También admite saltos de línea y tildes en los encabezados del Excel.
normalizar_encabezado <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- str_to_lower(str_squish(x))
  str_replace_all(x, "[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}
names(precios_brutos) <- normalizar_encabezado(names(precios_brutos))

columnas_necesarias <- c(
  "producto", "registros_validos", "presentacion_espac", "grupo",
  "precio_supermercado_usd", "medida_del_precio", "precio_usd_t",
  "factor_del_grupo", "precio_ajustado_usd_t"
)
columnas_faltantes <- setdiff(columnas_necesarias, names(precios_brutos))
comprobar(length(columnas_faltantes) == 0,
         paste0("Faltan encabezados en la hoja 'Productos': ",
                paste(columnas_faltantes, collapse = ", "),
                ". Encabezados encontrados: ",
                paste(names(precios_brutos), collapse = ", ")))
comprobar(!anyDuplicated(names(precios_brutos)),
         "Hay encabezados repetidos en la hoja 'Productos'.")

# Lee importes si Excel los guarda como números o como texto con $ y coma.
# No aplica factores ni convierte unidades: esos cálculos YA están en Excel.
leer_numero_excel <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  texto <- str_trim(as.character(x))
  texto[texto == ""] <- NA_character_
  numero <- suppressWarnings(as.numeric(texto))
  pendientes <- which(is.na(numero) & !is.na(texto))
  if (length(pendientes)) {
    con_coma <- grepl(",", texto[pendientes], fixed = TRUE)
    if (any(con_coma)) {
      pos <- pendientes[con_coma]
      numero[pos] <- suppressWarnings(parse_number(
        texto[pos], locale = locale(decimal_mark = ",", grouping_mark = ".")
      ))
    }
    if (any(!con_coma)) {
      pos <- pendientes[!con_coma]
      numero[pos] <- suppressWarnings(parse_number(
        texto[pos], locale = locale(decimal_mark = ".", grouping_mark = ",")
      ))
    }
  }
  numero
}

# Normaliza solo espacios y mayúsculas, manteniendo los nombres de productos.
clave_de_producto <- function(x) {
  str_to_upper(str_squish(as.character(x)))
}

precios <- precios_brutos %>%
  filter(!is.na(producto), str_trim(as.character(producto)) != "") %>%
  transmute(
    producto_catalogo_precios = as.character(producto),
    presentacion_espac = str_squish(as.character(presentacion_espac)),
    grupo_producto = str_squish(as.character(grupo)),
    precio_supermercado_usd = leer_numero_excel(precio_supermercado_usd),
    medida_precio = str_squish(as.character(medida_del_precio)),
    precio_referencia_usd_t = leer_numero_excel(precio_usd_t),
    factor_grupo = leer_numero_excel(factor_del_grupo),
    precio_usd_ton = leer_numero_excel(precio_ajustado_usd_t)
  ) %>%
  mutate(
    clave_precio = clave_de_producto(producto_catalogo_precios),
    # En ESPAC el maní en cáscara figura con el código '592'.
    clave_precio = if_else(str_detect(clave_precio, "^592\\s*\\("),
                           "592", clave_precio)
  )

# El catálogo debe tener productos identificables, sus 11 grupos y precios.
comprobar(nrow(precios) > 0, "No hay productos en la hoja 'Productos'.")
comprobar(!anyNA(precios$clave_precio) && !anyDuplicated(precios$clave_precio),
         "Hay nombres de productos vacíos o repetidos en el catálogo de precios.")
comprobar(all(!is.na(precios$presentacion_espac) &
                str_trim(precios$presentacion_espac) != ""),
         "Hay productos sin presentación ESPAC en el catálogo.")
comprobar(all(!is.na(precios$grupo_producto) &
                str_trim(precios$grupo_producto) != ""),
         "Hay productos sin grupo de precios asignado.")
comprobar(n_distinct(precios$grupo_producto) == 11,
         paste0("Se esperaban 11 grupos en el catálogo, pero se encontraron ",
                n_distinct(precios$grupo_producto), "."))
comprobar(all(!is.na(precios$precio_supermercado_usd) &
                precios$precio_supermercado_usd > 0),
         "Hay precios de supermercado vacíos o no positivos.")
comprobar(all(!is.na(precios$medida_precio) &
                str_trim(precios$medida_precio) != ""),
         "Hay productos sin medida del precio.")
comprobar(all(!is.na(precios$precio_referencia_usd_t) &
                precios$precio_referencia_usd_t > 0),
         "Hay precios por tonelada vacíos o no positivos.")
comprobar(all(!is.na(precios$factor_grupo) & precios$factor_grupo > 0),
         "Hay factores de grupo vacíos o no positivos.")
comprobar(all(!is.na(precios$precio_usd_ton) & precios$precio_usd_ton > 0),
         "Hay precios ajustados por tonelada vacíos o no positivos.")

# Comprueba que el precio ajustado sea coherente con el factor del Excel.
# Solo revisa la diferencia; NO reemplaza ni recalcula el precio final.
diferencia <- abs(round(precios$precio_referencia_usd_t * precios$factor_grupo, 2) -
                    round(precios$precio_usd_ton, 2))
if (any(diferencia > 0.02)) {
  stop("El precio ajustado no coincide con el precio por tonelada × factor ",
       "en estos productos: ",
       paste(precios$producto_catalogo_precios[diferencia > 0.02],
             collapse = ", "), call. = FALSE)
}

# PASO 7. INCORPORAR PRECIOS, CALCULAR EL VALOR Y RECODIFICAR CONTROLES ---
# Empareja el nombre del cultivo ESPAC con el nombre del catálogo.
# Verifica primero que no falten precios; ningún registro se elimina aquí.
# Usa directamente el PRECIO AJUSTADO de la columna I del Excel.
# También conserva el uso de riego y fertilizantes de cada registro de cultivo.
# En este paso NO se agrupan las respuestas por Identificador.
message("Paso 7/9: incorporando precios, calculando valores y recodificando controles...")
ct_con_clave <- ct_elegible %>%
  mutate(clave_precio = clave_de_producto(rc_clacul))
productos_sin_precio <- ct_con_clave %>%
  anti_join(precios, by = "clave_precio") %>%
  distinct(clave_precio)
comprobar(nrow(productos_sin_precio) == 0,
         paste0("Hay productos ESPAC sin precio en el Excel: ",
                paste(productos_sin_precio$clave_precio, collapse = ", ")))

# El diccionario ESPAC indica 1 = Sí y 2 = No para ambas variables,
# pero el CSV original puede contener las etiquetas SI, SÍ y NO.
# Se aceptan ambos formatos, sin distinguir mayúsculas ni espacios externos.
# Se recodifica a 1 = Sí y 0 = No. Las respuestas vacías o NA permanecen
# como NA; no se interpretan como No ni se eliminan registros por ese motivo.
# Si aparece otro código, se detiene el proceso para revisar su significado.
recodificar_uso <- function(x, variable) {
  x <- str_to_upper(str_trim(as.character(x)), locale = "es")
  x <- na_if(x, "")
  x <- na_if(x, "NA")
  desconocidos <- unique(x[!is.na(x) & !(x %in% c("1", "2", "SI", "SÍ", "NO"))])
  comprobar(length(desconocidos) == 0,
           paste0("Códigos no reconocidos en ", variable, ": ",
                  paste(desconocidos, collapse = ", "),
                  ". Revise el diccionario antes de continuar."))
  case_when(
    x %in% c("1", "SI", "SÍ") ~ 1L,
    x %in% c("2", "NO") ~ 0L,
    TRUE ~ NA_integer_
  )
}

base1 <- ct_con_clave %>%
  left_join(precios, by = "clave_precio", relationship = "many-to-one") %>%
  mutate(
    valor_cultivo_usd = round(ct_prod * precio_usd_ton, 2),
    riego = recodificar_uso(ct_riego, "ct_riego"),
    fertilizantes = recodificar_uso(ct_aferti, "ct_aferti")
  ) %>%
  select(
    # Identificación del cuestionario, terreno y registro de cultivo.
    Identificador, ct_numt, ct_numl, ct_nclavr, rc_clacul,
    # Datos originales de producción y superficie.
    ct_k520, ct_nuevacondicion, ct_prod, ct_k510ha, ct_k511ha,
    su_k202ha, categoria_uso_suelo,
    # Presentación ESPAC y grupo utilizado para el factor del precio.
    producto_catalogo_precios, presentacion_espac, grupo_producto,
    # Precios originales y ajustados del Excel.
    precio_supermercado_usd, medida_precio, precio_referencia_usd_t,
    factor_grupo, precio_usd_ton,
    # Valor monetario de este registro de cultivo.
    valor_cultivo_usd,
    # Uso de riego y fertilizantes por registro de cultivo (1, 0 o NA).
    riego, fertilizantes
  )

# PASO 8. COMPROBAR LOS RESULTADOS ANTES DE GUARDAR ------------------------
# Los números esperados proceden del procesamiento original de ESPAC 2025.
# Si cambian, el script se detiene para evitar exportar una base inesperada.
message("Paso 8/9: comprobando la base resultante...")
comprobar(nrow(base1) == 11904,
         paste0("Se esperaban 11.904 registros; se obtuvieron ", nrow(base1), "."))
comprobar(n_distinct(base1$Identificador) == 6678,
         paste0("Se esperaban 6.678 identificadores; se obtuvieron ",
                n_distinct(base1$Identificador), "."))
comprobar(!anyNA(base1$precio_usd_ton) && !anyNA(base1$valor_cultivo_usd),
         "Hay registros sin precio ajustado o sin valor económico.")
comprobar(all(base1$ct_prod > 0) && all(base1$ct_k511ha > 0),
         "Hay registros sin producción o sin superficie cosechada positiva.")
comprobar(nrow(base1) == nrow(ct_elegible),
         "La unión con precios aumentó o redujo la cantidad de registros.")

# Las variables de control solo admiten 0, 1 o NA. Los NA son válidos y
# no forman parte de los criterios de exclusión de la investigación.
comprobar(all(is.na(base1$riego) | base1$riego %in% c(0L, 1L)),
         "La variable riego contiene valores distintos de 0, 1 o NA.")
comprobar(all(is.na(base1$fertilizantes) | base1$fertilizantes %in% c(0L, 1L)),
         "La variable fertilizantes contiene valores distintos de 0, 1 o NA.")

# PASO 9. GUARDAR EL ARCHIVO FINAL -----------------------------------------
# Se crea la primera base con una fila por REGISTRO DE CULTIVO.
# El script 02 reunirá los registros por Identificador para calcular la
# productividad por hectárea: NO sumar aquí su_k202ha, porque la superficie
# del mismo terreno puede aparecer repetida entre varios cultivos.
# El script 02 también agrupará riego y fertilizantes por Identificador:
# 1 si al menos un cultivo válido usa la práctica, 0 si todos responden No,
# y NA cuando no exista información suficiente para determinar su uso.
# La educación se incorporará desde características generales en el script 02.
# Los NA de los controles se guardan como celdas vacías en el CSV.
message("Paso 9/9: guardando los archivos...")
write_csv(base1, file.path(carpeta_salida, "01_base_cultivos_limpia.csv"),
          na = "")

cat("\nSCRIPT 01 TERMINADO CORRECTAMENTE\n")
cat("Registros de cultivos:", nrow(base1), "\n")
cat("Identificadores únicos:", n_distinct(base1$Identificador), "\n")
cat("Grupos en el catálogo de precios:", n_distinct(precios$grupo_producto), "\n")
cat("Identificadores excluidos por 'OTROS TRANSITORIOS':", nrow(ids_otros), "\n")
# Muestra la distribución de cada control sin retirar datos faltantes.
cat("Uso de riego por registro (0 = No, 1 = Sí):\n")
print(table(base1$riego, useNA = "always"))
cat("Uso de fertilizantes por registro (0 = No, 1 = Sí):\n")
print(table(base1$fertilizantes, useNA = "always"))
cat("Archivo final:", file.path(carpeta_salida, "01_base_cultivos_limpia.csv"), "\n")

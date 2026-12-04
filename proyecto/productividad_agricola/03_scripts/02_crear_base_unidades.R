# ============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# SCRIPT 02: CREAR LA BASE FINAL POR IDENTIFICADOR
# ============================================================================
# ¿QUÉ HACE ESTE SCRIPT?
# 1. Lee la base de cultivos creada por el script 01.
# 2. Recupera de los archivos originales la superficie de los terrenos.
# 3. Suma el valor de los cultivos de cada identificador.
# 4. Separa ese valor según los 11 grupos del catálogo de precios.
# 5. Clasifica los identificadores por tamaño y calcula la productividad.
# 6. Incorpora el nivel educativo y agrupa el uso de riego y fertilizantes.
# 7. Comprueba los resultados y guarda una fila por identificador.
#
# IMPORTANTE:
# - No modifica las exclusiones ni vuelve a depurar los cultivos.
# - Identificador representa un cuestionario de la base; no se supone que
#   cada identificador sea necesariamente una UPA completa.
# - Mantiene el cálculo de superficie y productividad del script 02 original.
# - Los datos faltantes de las tres variables de control no generan exclusiones.
# - Los gráficos y modelos estadísticos se harán después, en el script 03.
#
# ARCHIVOS NECESARIOS:
# productividad_agricola/
#   01_data_cruda/
#     INEC_ctnac_BD_2025.csv
#     INEC_sunac_BD_2025.csv
#     INEC_cgnac_BD_2025.csv
#     Precios_productos.xlsx
#   02_datos_procesados/
#     01_base_cultivos_limpia.csv      <- creada por el script 01
#   03_scripts/
#     02_crear_base_unidades.R        <- este archivo
#
# ARCHIVO DE SALIDA:
#   02_datos_procesados/02_base_unidades_limpia.csv
#
# PARA EJECUTARLO:
# - Primero ejecute 01_crear_base_cultivos.R.
# - En RStudio: abra el proyecto (.Rproj) y ejecute este script.
# - En una terminal, desde la raíz del repositorio:
#     Rscript 03_scripts/02_crear_base_unidades.R
# - También admite ejecutar Rscript con la ruta del archivo desde otra carpeta.
# ============================================================================

# PASO 1. PREPARAR R Y LOCALIZAR LOS ARCHIVOS -------------------------------
# Estos paquetes permiten leer archivos, agrupar datos y crear columnas.
# Si falta alguno, R intentará instalarlo desde CRAN (requiere internet).
paquetes <- c("readr", "dplyr", "readxl", "stringr", "tidyr")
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

# Las uniones revisan que cada identificador tenga una sola coincidencia.
if (packageVersion("dplyr") < "1.1.0") {
  stop("Se necesita dplyr 1.1.0 o posterior.", call. = FALSE)
}

# Busca la carpeta principal del repositorio. Así no hay rutas particulares
# del computador de una persona (por ejemplo, C:/Usuarios/...).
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
  stop(paste0("No se encontró la carpeta del proyecto. Revise que existan ",
              "'01_data_cruda' y '03_scripts'."), call. = FALSE)
}

# Si algo está incompleto, se detiene el proceso y se explica la razón.
comprobar <- function(condicion, mensaje) {
  if (!isTRUE(condicion)) stop(mensaje, call. = FALSE)
}

raiz <- encontrar_raiz()
carpeta_cruda <- file.path(raiz, "01_data_cruda")
carpeta_salida <- file.path(raiz, "02_datos_procesados")

archivo_cultivos <- file.path(carpeta_salida, "01_base_cultivos_limpia.csv")
archivo_ct <- file.path(carpeta_cruda, "INEC_ctnac_BD_2025.csv")
archivo_su <- file.path(carpeta_cruda, "INEC_sunac_BD_2025.csv")
archivo_cg <- file.path(carpeta_cruda, "INEC_cgnac_BD_2025.csv")
archivo_precios <- file.path(carpeta_cruda, "Precios_productos.xlsx")

archivos_necesarios <- c(archivo_cultivos, archivo_ct, archivo_su,
                         archivo_cg, archivo_precios)
comprobar(all(file.exists(archivos_necesarios)),
         paste0("Faltan los siguientes archivos:\n- ",
                paste(archivos_necesarios[!file.exists(archivos_necesarios)],
                      collapse = "\n- "),
                "\nPrimero ejecute el script 01 si falta la base de cultivos."))

# PASO 2. LEER LA BASE 1 Y LOS DATOS ORIGINALES DE SUPERFICIE --------------
# La base 1 contiene un registro por cultivo válido. Aquí no se eliminan
# registros adicionales. Se recuperan los terrenos y la instrucción formal
# de los datos crudos. Riego y fertilizantes ya vienen recodificados (0/1)
# desde el script 01; aquí se leen como texto para comprobar sus códigos.
message("Paso 2/8: leyendo cultivos y superficies...")
cultivos <- read_csv(
  archivo_cultivos,
  col_types = cols(.default = col_guess(), Identificador = col_character(),
                   ct_numt = col_character(), ct_numl = col_character(),
                   riego = col_character(), fertilizantes = col_character()),
  show_col_types = FALSE
)

columnas_base1 <- c("Identificador", "rc_clacul", "grupo_producto",
                    "valor_cultivo_usd", "riego", "fertilizantes")
faltan_base1 <- setdiff(columnas_base1, names(cultivos))
comprobar(length(faltan_base1) == 0,
         paste0("Faltan columnas de la base 1: ",
                paste(faltan_base1, collapse = ", "),
                ". Compruebe que ejecutó el script 01 actualizado."))
comprobar(nrow(cultivos) == 11904,
         paste0("Se esperaban 11.904 registros de la base 1 y hay ",
                nrow(cultivos), "."))
comprobar(!anyNA(cultivos$Identificador) &&
            !anyNA(cultivos$valor_cultivo_usd) &&
            !anyNA(cultivos$grupo_producto) &&
            all(stringr::str_trim(cultivos$grupo_producto) != ""),
         "Hay identificadores, valores de cultivos o grupos vacíos en la base 1.")

# Solo se admiten 0, 1 y NA en las variables recodificadas del script 01.
# Se convierten a enteros después de comprobarlas; NA no equivale a 0.
for (variable in c("riego", "fertilizantes")) {
  x <- cultivos[[variable]]
  desconocidos <- unique(x[!is.na(x) & !(x %in% c("0", "1"))])
  comprobar(length(desconocidos) == 0,
           paste0("Códigos no reconocidos en ", variable, " de la base 1: ",
                  paste(desconocidos, collapse = ", "),
                  ". Revise el script 01 antes de continuar."))
  cultivos[[variable]] <- as.integer(x)
}

# Los CSV originales del INEC usan punto y coma como separador y coma decimal.
# Se leen únicamente las columnas necesarias para este script.
loc_inec <- locale(decimal_mark = ",", grouping_mark = ".", encoding = "UTF-8")
ct <- read_delim(
  archivo_ct, delim = ";", locale = loc_inec,
  col_types = cols_only(Identificador = col_character(), ct_numt = col_character()),
  show_col_types = FALSE
)
su <- read_delim(
  archivo_su, delim = ";", locale = loc_inec,
  col_types = cols_only(Identificador = col_character(), su_numt = col_character(),
                        su_k202ha = col_double(), su_categoria = col_character()),
  show_col_types = FALSE
)
# Se identifica únicamente la columna instrucción (con o sin tilde),
# leyendo primero los encabezados. Se conserva su contenido como texto
# porque el CSV puede contener los nombres de categorías en vez de códigos.
encabezados_cg <- names(read_delim(
  archivo_cg, delim = ";", locale = loc_inec, n_max = 0,
  col_types = cols(.default = col_character()), show_col_types = FALSE
))
columna_educacion <- encabezados_cg[
  str_to_lower(str_trim(encabezados_cg), locale = "es") %in%
    c("instrucción", "instruccion")
]
comprobar(length(columna_educacion) == 1,
         "No se encontró una única columna 'instrucción' o 'instruccion' en CG.")

tipos_cg <- cols_only(Identificador = col_character(),
                     ual_prov = col_guess(), sup_ha = col_double(),
                     grupo1 = col_guess())
tipos_cg$cols[[columna_educacion]] <- col_character()
cg <- read_delim(
  archivo_cg, delim = ";", locale = loc_inec,
  col_types = tipos_cg, show_col_types = FALSE
)
# Unifica el nombre de esa columna dentro de R, sin alterar el CSV original.
cg <- cg %>% rename(instruccion = all_of(columna_educacion))

# Mantiene los controles de tamaño de las tres bases originales ESPAC 2025.
comprobar(nrow(ct) == 13666 && nrow(su) == 84538 && nrow(cg) == 38228,
         "Las bases originales del INEC no tienen la cantidad de filas esperada.")
comprobar(n_distinct(cg$Identificador) == nrow(cg),
         "Hay identificadores repetidos en el archivo CG del INEC.")

ids_validos <- cultivos %>% distinct(Identificador)
comprobar(nrow(ids_validos) == 6678,
         paste0("Se esperaban 6.678 identificadores y hay ",
                nrow(ids_validos), "."))

# PASO 3. OBTENER LA SUPERFICIE DE CADA IDENTIFICADOR ------------------------
# Un identificador puede tener varios terrenos y un terreno varios cultivos.
# La pareja Identificador + número de terreno evita contar dos veces el área.
message("Paso 3/8: identificando terrenos sin duplicar superficies...")
terrenos <- su %>%
  transmute(Identificador, ct_numt = su_numt, su_k202ha,
            categoria_uso_suelo = su_categoria) %>%
  filter(!is.na(Identificador), !is.na(ct_numt))
comprobar(nrow(terrenos) ==
            nrow(distinct(terrenos, Identificador, ct_numt)),
         "Hay terrenos repetidos en la base original de superficies.")

# Se recuperan los terrenos de los identificadores conservados en la base 1.
# El terreno debe figurar en algún registro ORIGINAL de cultivos transitorios.
# Se conservan las categorías TRANSITORIO y BARBECHO, igual que antes.
# Esto incluye terrenos sin producción válida, siempre que correspondan a esos
# registros y categorías: no significa que todas las hectáreas se cosecharon.
terrenos_ct <- ct %>%
  semi_join(ids_validos, by = "Identificador") %>%
  distinct(Identificador, ct_numt) %>%
  left_join(terrenos, by = c("Identificador", "ct_numt"),
            relationship = "many-to-one") %>%
  filter(categoria_uso_suelo %in% c("TRANSITORIO", "BARBECHO"))

superficies_ct <- terrenos_ct %>%
  group_by(Identificador) %>%
  summarise(
    superficie_transitoria_ha = sum(su_k202ha, na.rm = TRUE),
    numero_terrenos_ct = n(),
    .groups = "drop"
  )

# PASO 4. SUMAR EL VALOR DE LOS CULTIVOS POR IDENTIFICADOR ------------------
# Se usa el valor_cultivo_usd que YA calculó el script 01.
# Aquí NO se multiplican los precios ni los factores otra vez.
# Se agrupan también las dos prácticas agrícolas de los cultivos válidos.
# 1: al menos un registro utiliza la práctica, aunque haya otros con NA.
# 0: todos los registros tienen respuesta negativa (sin datos faltantes).
# NA: no hay ningún "Sí" y falta al menos una respuesta.
# El valor 1 no significa que todos los cultivos utilicen la práctica.
agrupar_uso <- function(x) {
  if (any(x == 1L, na.rm = TRUE)) return(1L)
  if (length(x) > 0 && all(!is.na(x) & x == 0L)) return(0L)
  NA_integer_
}

message("Paso 4/8: sumando el valor de los cultivos y agrupando prácticas...")
valores <- cultivos %>%
  group_by(Identificador) %>%
  summarise(
    valor_total_explotacion_usd = round(sum(valor_cultivo_usd), 2),
    numero_registros_cultivo = n(),
    numero_cultivos = n_distinct(rc_clacul),
    numero_grupos_producto = n_distinct(grupo_producto),
    riego = agrupar_uso(riego),
    fertilizantes = agrupar_uso(fertilizantes),
    .groups = "drop"
  )
# El nombre histórico 'valor_total_explotacion_usd' se conserva para que los
# siguientes scripts sean compatibles. Corresponde solo a los cultivos
# transitorios conservados, no al valor de toda actividad agropecuaria.

# PASO 5. GUARDAR EL VALOR ECONÓMICO DE CADA UNO DE LOS 11 GRUPOS -----------
# El nuevo Excel se consulta SOLO para recuperar los nombres completos de
# los 11 grupos. No se recalculan precios ni se aplica otra vez el factor.
# Si un grupo del catálogo no aparece en las observaciones, su valor será 0.
message("Paso 5/8: separando el valor por los 11 grupos de productos...")
comprobar("Productos" %in% excel_sheets(archivo_precios),
         "El Excel de precios no tiene una hoja llamada 'Productos'.")
catalogo <- read_excel(archivo_precios, sheet = "Productos",
                       .name_repair = "minimal")

# Identifica las columnas por su encabezado, aunque incluyan tildes o espacios.
normalizar_encabezado <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- str_to_lower(str_squish(x))
  str_replace_all(x, "[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}
names(catalogo) <- normalizar_encabezado(names(catalogo))
comprobar(all(c("producto", "grupo") %in% names(catalogo)),
         "En la hoja 'Productos' faltan las columnas 'Producto' o 'Grupo'.")

# Se consideran solamente las filas que contienen un producto del catálogo.
grupos_catalogo <- catalogo %>%
  filter(!is.na(producto), str_trim(as.character(producto)) != "") %>%
  transmute(grupo_producto = str_squish(as.character(grupo))) %>%
  distinct() %>%
  arrange(grupo_producto)
comprobar(!anyNA(grupos_catalogo$grupo_producto) &&
            all(grupos_catalogo$grupo_producto != ""),
         "El catálogo contiene productos sin grupo asignado.")
comprobar(nrow(grupos_catalogo) == 11,
         paste0("El catálogo debe contener 11 grupos; se encontraron ",
                nrow(grupos_catalogo), "."))

# Los nombres de columnas se forman a partir del grupo. Por ejemplo:
# 'Bulbos' -> 'valor_bulbos_usd'. Se conservan los nombres de los grupos
# en la base 1; estas columnas son el resumen monetario de cada grupo.
crear_nombre_columna <- function(grupo) {
  nombre <- iconv(grupo, from = "", to = "ASCII//TRANSLIT")
  nombre <- str_to_lower(str_squish(nombre))
  nombre <- str_replace_all(nombre, "[^a-z0-9]+", "_")
  nombre <- str_replace_all(nombre, "^_|_$", "")
  paste0("valor_", nombre, "_usd")
}
grupos_catalogo <- grupos_catalogo %>%
  mutate(columna_valor = crear_nombre_columna(grupo_producto))
comprobar(!anyDuplicated(grupos_catalogo$columna_valor),
         "Dos grupos generan el mismo nombre de columna. Revise el catálogo.")

# Confirma que los grupos escritos en la base 1 también existan en el Excel.
grupos_desconocidos <- cultivos %>%
  distinct(grupo_producto) %>%
  anti_join(grupos_catalogo, by = "grupo_producto")
comprobar(nrow(grupos_desconocidos) == 0,
         paste0("Los siguientes grupos de la base 1 no coinciden con el Excel: ",
                paste(grupos_desconocidos$grupo_producto, collapse = ", ")))

# Primero se suman los valores de cada grupo dentro de cada identificador.
# Después, cada grupo se convierte en una columna de la base final.
valores_por_grupo <- cultivos %>%
  select(Identificador, grupo_producto, valor_cultivo_usd) %>%
  left_join(grupos_catalogo, by = "grupo_producto",
            relationship = "many-to-one") %>%
  group_by(Identificador, columna_valor) %>%
  summarise(valor_grupo_usd = round(sum(valor_cultivo_usd), 2),
            .groups = "drop") %>%
  pivot_wider(names_from = columna_valor,
              values_from = valor_grupo_usd, values_fill = 0)

# Garantiza que estén las 11 columnas incluso si algún grupo no tuvo cultivos.
columnas_grupos <- grupos_catalogo$columna_valor
for (columna in setdiff(columnas_grupos, names(valores_por_grupo))) {
  valores_por_grupo[[columna]] <- 0
}
valores_por_grupo <- valores_por_grupo %>%
  select(Identificador, all_of(columnas_grupos))

# PASO 6. FORMAR LA BASE FINAL Y CALCULAR PRODUCTIVIDAD --------------------
# Una fila por identificador: sus superficies, valor total, los 11 grupos
# y las tres variables de control. La educación se incorpora mediante la
# misma unión con CG que ya se utilizaba para obtener la superficie total.
#
# Instrucción formal: 7 (ninguna) -> 0; 1 a 4 conservan su categoría.
# 9 (no informa) y los datos vacíos se mantienen como NA.
# Se aceptan tanto los códigos originales como sus etiquetas de texto.
# No se asignan categorías a respuestas no reconocidas.
recodificar_educacion <- function(x) {
  x <- str_to_upper(str_squish(as.character(x)), locale = "es")
  x <- chartr("ÁÉÍÓÚÜ", "AEIOUU", x)
  x <- na_if(x, "")
  x <- na_if(x, "NA")
  permitidos <- c("7", "NINGUNA", "1", "PRIMARIA", "2", "SECUNDARIA",
                  "3", "SUPERIOR", "4", "POSGRADO", "POSTGRADO",
                  "9", "NO INFORMA")
  desconocidos <- unique(x[!is.na(x) & !(x %in% permitidos)])
  comprobar(length(desconocidos) == 0,
           paste0("Códigos o etiquetas no reconocidos en instruccion: ",
                  paste(desconocidos, collapse = ", "),
                  ". Revise el diccionario antes de continuar."))
  case_when(
    x %in% c("7", "NINGUNA") ~ 0L,
    x %in% c("1", "PRIMARIA") ~ 1L,
    x %in% c("2", "SECUNDARIA") ~ 2L,
    x %in% c("3", "SUPERIOR") ~ 3L,
    x %in% c("4", "POSGRADO", "POSTGRADO") ~ 4L,
    TRUE ~ NA_integer_
  )
}

message("Paso 6/8: formando la base final y calculando productividad...")
base2 <- valores %>%
  left_join(cg %>% select(Identificador, ual_prov, sup_ha, grupo1,
                         instruccion),
            by = "Identificador", relationship = "one-to-one") %>%
  left_join(superficies_ct, by = "Identificador",
            relationship = "one-to-one") %>%
  left_join(valores_por_grupo, by = "Identificador",
            relationship = "one-to-one") %>%
  mutate(
    # Nivel educativo de la persona productora o responsable (categórico).
    nivel_educativo = recodificar_educacion(instruccion),
    # Tamaño según la superficie TOTAL del cuestionario (sup_ha).
    # Pequeña: >0 a 10 ha; mediana: >10 a 50 ha; grande: >50 ha.
    categoria_tamano = case_when(
      sup_ha > 0 & sup_ha <= 10 ~ "Pequena",
      sup_ha > 10 & sup_ha <= 50 ~ "Mediana",
      sup_ha > 50 ~ "Grande",
      TRUE ~ NA_character_
    ),
    codigo_tamano = case_when(
      categoria_tamano == "Pequena" ~ 1L,
      categoria_tamano == "Mediana" ~ 2L,
      categoria_tamano == "Grande" ~ 3L,
      TRUE ~ NA_integer_
    ),
    # Productividad = valor bruto estimado de cultivos / superficie seleccionada.
    # El denominador incluye los terrenos TRANSITORIO y BARBECHO descritos.
    productividad_usd_ha = if_else(
      superficie_transitoria_ha > 0,
      round(valor_total_explotacion_usd / superficie_transitoria_ha, 2),
      NA_real_
    )
  ) %>%
  select(
    Identificador, ual_prov, sup_ha, superficie_transitoria_ha,
    numero_terrenos_ct, numero_registros_cultivo, numero_cultivos,
    valor_total_explotacion_usd, productividad_usd_ha,
    categoria_tamano, codigo_tamano, grupo1,
    numero_grupos_producto, all_of(columnas_grupos),
    # Variables de control, al final para conservar el orden anterior.
    nivel_educativo, riego, fertilizantes
  )

# PASO 7. COMPROBAR LOS RESULTADOS -----------------------------------------
# No guarda la base si faltan datos necesarios o los grupos no suman el total.
message("Paso 7/8: comprobando los resultados...")
comprobar(nrow(base2) == 6678 &&
            n_distinct(base2$Identificador) == 6678,
         "La base final debe tener 6.678 filas y 6.678 identificadores únicos.")
comprobar(!anyNA(base2$sup_ha) && all(base2$sup_ha > 0),
         "Hay identificadores sin superficie total válida.")
comprobar(!anyNA(base2$superficie_transitoria_ha) &&
            all(base2$superficie_transitoria_ha > 0),
         "Hay identificadores sin superficie transitoria válida.")
comprobar(!anyNA(base2$productividad_usd_ha) &&
            !anyNA(base2$categoria_tamano),
         "Hay identificadores sin productividad o categoría de tamaño.")
comprobar(!anyNA(base2$numero_grupos_producto) &&
            all(base2$numero_grupos_producto >= 1),
         "Hay identificadores sin grupos de cultivos.")
comprobar(!anyNA(as.matrix(base2[, columnas_grupos, drop = FALSE])),
         "Alguna columna del valor por grupo contiene datos vacíos.")

# La suma de los valores de los 11 grupos debe igualar el valor total.
suma_grupos <- rowSums(as.matrix(base2[, columnas_grupos, drop = FALSE]))
comprobar(all(abs(suma_grupos - base2$valor_total_explotacion_usd) < 0.011),
         "Los valores por grupo no coinciden con el valor total de cultivos.")

# Se comprueban los códigos de las tres variables de control. Los NA son
# válidos como datos faltantes: no se eliminan filas ni se imputan valores.
comprobar(all(is.na(base2$nivel_educativo) |
                base2$nivel_educativo %in% 0:4),
         "Hay códigos no válidos en nivel_educativo.")
comprobar(all(is.na(base2$riego) | base2$riego %in% c(0L, 1L)) &&
            all(is.na(base2$fertilizantes) |
                  base2$fertilizantes %in% c(0L, 1L)),
         "Hay códigos no válidos en riego o fertilizantes.")

# PASO 8. GUARDAR LA BASE FINAL --------------------------------------------
# Esta es la base de UNA FILA POR IDENTIFICADOR que usará el script 03.
# No sustituye a la base 1: aquella conserva cada cultivo individual.
# Las tres variables de control se guardan al final; NA se exporta vacío.
message("Paso 8/8: guardando la base final...")
archivo_final <- file.path(carpeta_salida, "02_base_unidades_limpia.csv")
write_csv(base2, archivo_final, na = "")

cat("\nSCRIPT 02 TERMINADO CORRECTAMENTE\n")
cat("Identificadores en la base final:", nrow(base2), "\n")
cat("Grupos del catálogo incorporados:", length(columnas_grupos), "\n")
cat("Categorías de tamaño:\n")
print(table(base2$categoria_tamano))
# Frecuencias de las nuevas variables, incluyendo los datos faltantes.
cat("Nivel educativo (0 a 4):\n")
print(table(base2$nivel_educativo, useNA = "always"))
cat("Uso de riego (0 = No, 1 = Sí):\n")
print(table(base2$riego, useNA = "always"))
cat("Uso de fertilizantes (0 = No, 1 = Sí):\n")
print(table(base2$fertilizantes, useNA = "always"))
cat("Archivo final:", archivo_final, "\n")
# NOTA: no sumar su_k202ha por cada fila de cultivo; un terreno puede
# aparecer en varios cultivos y debe contarse una sola vez por identificador.

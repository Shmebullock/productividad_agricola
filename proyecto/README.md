# Productividad agrícola en Ecuador — ESPAC 2025

## 1. Descripción del proyecto

Este repositorio reúne las fuentes de datos, scripts y documentos de una investigación sobre **la relación entre el tamaño de las explotaciones y la productividad agrícola monetaria de los cultivos transitorios en Ecuador**, a partir de la Encuesta de Superficie y Producción Agropecuaria Continua (**ESPAC 2025**) del Instituto Nacional de Estadística y Censos (**INEC**).

El trabajo está organizado en tres etapas: (1) preparación y valoración económica de los registros de cultivos, (2) construcción de una base agregada por identificador y cálculo de productividad, y (3) elaboración de gráficos descriptivos. Los scripts se ejecutan en **R**; el manuscrito se compone con **Quarto** y puede exportarse como un único archivo HTML que se abre sin conexión a internet.

**Alcance actual:** los gráficos disponibles son descriptivos. No permiten, por sí solos, establecer causalidad ni confirmar significancia estadística. Los modelos econométricos y los análisis de sensibilidad descritos en el manuscrito no deben considerarse ejecutados solo por disponer de los scripts 01, 02 y 03.

## 2. Requisitos para ejecutar el proyecto

Programas necesarios:

- **R:** ejecuta la lectura, limpieza, agregación y gráficos.
- **RStudio (recomendado):** facilita abrir y ejecutar el proyecto mediante `productividad_agricola.Rproj`. También es posible utilizar la terminal o VS Code.
- **Quarto:** genera el manuscrito en HTML.
- **Git (opcional para ejecución local):** permite clonar el repositorio y sincronizar cambios con GitHub.

Paquetes utilizados por los tres scripts actualizados:

| Script | Paquetes principales |
|---|---|
| `01_crear_base_cultivos.R` | `readr`, `dplyr`, `stringr`, `readxl` |
| `02_crear_base_unidades.R` | `readr`, `dplyr`, `readxl`, `stringr`, `tidyr` |
| `03_generar_graficos.R` | `readr`, `dplyr`, `tidyr`, `ggplot2`, `scales` |

Para instalarlos en R, en caso de que no estén disponibles:

```r
install.packages(c("readr", "dplyr", "stringr", "readxl",
                   "tidyr", "ggplot2", "scales"))
```

Los scripts comprueban los paquetes e intentan instalar los que falten (para esa instalación sí se necesita internet). Los scripts 01 y 02 requieren **`dplyr` 1.1.0 o posterior** por los controles de las uniones de datos. Si el proyecto dispone de `renv.lock` y utiliza `renv`, puede restaurarse el entorno correspondiente antes de ejecutar los scripts.

## 3. Estructura del proyecto

La estructura utilizada por los scripts y el manuscrito es la siguiente:

```text
productividad_agricola/
│
├── 01_data_cruda/
│   ├── INEC_ctnac_BD_2025.csv
│   ├── INEC_sunac_BD_2025.csv
│   ├── INEC_cgnac_BD_2025.csv
│   └── Precios_productos.xlsx
│
├── 02_datos_procesados/                 # Se crea al ejecutar el script 01
│   ├── 01_exclusiones_otros.csv
│   ├── 01_base_cultivos_limpia.csv
│   └── 02_base_unidades_limpia.csv
│
├── 03_scripts/
│   ├── 00_exclusiones_estructurales.csv
│   ├── 01_crear_base_cultivos.R
│   ├── 02_crear_base_unidades.R
│   └── 03_generar_graficos.R
│
├── 04_graficos/                         # Se crea al ejecutar el script 03
│   ├── 01_distribucion_tamano.png
│   ├── 02_distribucion_superficie.png
│   ├── 03_distribucion_productividad.png
│   ├── 04_productividad_por_tamano.png
│   ├── 05_relacion_tamano_productividad.png
│   ├── 06_productividad_mediana.png
│   └── 07_composicion_grupos.png
│
├── 05_resultados/                       # Espacio para futuros resultados estadísticos
│
├── 06_referencias/
│   ├── references.bib
│   └── apa.csl
│
├── 07_manuscrito/
│   ├── manuscrito_completo.qmd
│   ├── 01_introduccion.qmd
│   ├── 02_objetivos.qmd
│   ├── 03_marco_teorico.qmd
│   ├── 04_metodologia.qmd
│   ├── 05_resultados_graficos.qmd
│   └── 05_discusion_conclusiones.qmd
│
├── productividad_agricola.Rproj
├── README.md
├── _quarto.yml                         # Si se mantiene el proyecto Quarto Book
└── renv.lock                           # Si se mantiene el control de dependencias
```

Los archivos `_quarto.yml`, `index.qmd` y otros `.qmd` del libro Quarto, si se conservan en la raíz del repositorio, corresponden a una **salida distinta** del manuscrito HTML independiente de `07_manuscrito`. Las carpetas `.quarto`, `_book` y `renv` pueden generarse durante la ejecución o la administración del proyecto.

**Antes de ejecutar:** compruebe que los tres CSV originales, el Excel actualizado, el CSV de exclusiones y los archivos de referencias estén disponibles en las ubicaciones indicadas. Si no están incluidos en la descarga de GitHub, deberán incorporarse a esas carpetas sin cambiar sus nombres. No es suficiente disponer solo de los scripts.

## 4. Instrucciones para abrir el proyecto

1. Descargue el ZIP de GitHub y extráigalo, o clone el repositorio.
2. Abra la carpeta principal `productividad_agricola`.
3. En RStudio, abra `productividad_agricola.Rproj`; en VS Code, abra la carpeta del repositorio.
4. Compruebe que los archivos de entrada estén en `01_data_cruda` y `03_scripts`.
5. Ejecute los scripts siguiendo el orden del apartado siguiente.

Para revisar desde R la carpeta de trabajo:

```r
getwd()
```

Los scripts actualizados buscan automáticamente la raíz del repositorio a partir de su ubicación y de las carpetas del proyecto; **no es necesario escribir `setwd()` ni configurar rutas personales**. La forma más sencilla de ejecutar los comandos que siguen es abrir una terminal en la carpeta principal.

## 5. Ejecución de los scripts de R

### Script 01. Crear la base de cultivos con precios ajustados

**Archivo:** `03_scripts/01_crear_base_cultivos.R`

**Entradas:** los tres CSV originales del INEC, `01_data_cruda/Precios_productos.xlsx` y `03_scripts/00_exclusiones_estructurales.csv`.

**Qué realiza:**

1. Lee los archivos originales respetando sus separadores y conservando `Identificador` como texto, para no perder sus 17 dígitos.
2. Une los registros de cultivos con sus terrenos mediante `Identificador` y número de terreno, e incorpora las características del cuestionario.
3. Aplica los **200 identificadores de exclusión estructural previamente documentados**, sin volver a evaluar sus motivos; conserva los registros de producción y superficie cosechada positivas y aplica el criterio ya establecido para `OTROS TRANSITORIOS`.
4. Lee la hoja **`Productos`** del Excel actualizado, con sus nueve campos: `Producto`, `Registros válidos`, `Presentación (ESPAC)`, `Grupo`, `Precio supermercado (USD)`, `Medida del precio`, `Precio (USD/t)`, `Factor del grupo` y `Precio ajustado (USD/t)`.
5. Conserva la **presentación ESPAC**, la clasificación en **11 grupos de productos** y la información de precios y factores. `Registros válidos` es informativo y no se usa como un nuevo criterio de depuración.
6. Obtiene el valor económico estimado de cada registro: `valor_cultivo_usd = ct_prod × precio_usd_ton` (toneladas multiplicadas por el **precio ajustado en USD/t**). El factor **no se aplica una segunda vez** en R.
7. Comprueba los cruces y las cantidades esperadas antes de exportar.

**Salidas:**

- `02_datos_procesados/01_base_cultivos_limpia.csv`: una fila por registro de cultivo conservado, con presentación, grupo, precios y valor monetario estimado.
- `02_datos_procesados/01_exclusiones_otros.csv`: identificadores excluidos conforme a la regla de `OTROS TRANSITORIOS`.

**Resultados de control definidos en el código:** 11.904 registros y 6.678 identificadores únicos. Estas cifras se verifican al ejecutar el script con los insumos correctos.

El código `592` se conserva como maní en cáscara. El archivo `00_exclusiones_estructurales.csv` es un **insumo ya justificado en el informe**, no un script que vuelve a decidir esas exclusiones.

### Script 02. Construir la base final por identificador

**Archivo:** `03_scripts/02_crear_base_unidades.R`

**Entradas:** `02_datos_procesados/01_base_cultivos_limpia.csv`, las tres bases originales del INEC y el catálogo de precios actualizado para reconocer los grupos.

**Qué realiza:**

1. Recupera los terrenos asociados con los identificadores conservados. Evita sumar varias veces la superficie de un terreno con varios registros de cultivo.
2. Calcula `superficie_transitoria_ha` a partir de terrenos vinculados a registros originales de cultivos transitorios cuya categoría sea `TRANSITORIO` o `BARBECHO`, de acuerdo con la regla ya utilizada en el proyecto. **No equivale necesariamente al área efectivamente cosechada**.
3. Suma `valor_cultivo_usd` de los cultivos de cada identificador para obtener `valor_total_explotacion_usd`. Por compatibilidad se mantiene ese nombre, aunque el indicador corresponde al **valor bruto estimado de los cultivos transitorios considerados**, no a todos los ingresos o ganancias de la explotación.
4. Resume el valor económico por cada uno de los **11 grupos** y añade `numero_grupos_producto`.
5. Clasifica el tamaño usando `sup_ha` (**superficie total**): pequeña, más de 0 a 10 ha; mediana, más de 10 a 50 ha; grande, más de 50 ha.
6. Calcula la productividad monetaria: `productividad_usd_ha = valor_total_explotacion_usd / superficie_transitoria_ha`.
7. Comprueba que exista una fila por identificador y que la suma de los valores por grupos coincida con el valor total.

**Salida:** `02_datos_procesados/02_base_unidades_limpia.csv` (6.678 identificadores esperados).

**Distinción metodológica:** el tamaño de la explotación se define con `sup_ha`, mientras que la productividad utiliza `superficie_transitoria_ha`. La unidad analítica se denomina **identificador del cuestionario**; no se presupone automáticamente que cada identificador represente una UPA completa.

### Script 03. Generar los siete gráficos descriptivos

**Archivo:** `03_scripts/03_generar_graficos.R`

**Única entrada:** `02_datos_procesados/02_base_unidades_limpia.csv`.

Este script no vuelve a leer las bases crudas ni el Excel; no elimina observaciones ni modifica la productividad. Crea automáticamente la carpeta `04_graficos` y guarda los siguientes archivos **PNG a 300 dpi**:

| Archivo | Contenido |
|---|---|
| `01_distribucion_tamano.png` | Cantidad de identificadores por categoría de tamaño |
| `02_distribucion_superficie.png` | Histograma de superficie total |
| `03_distribucion_productividad.png` | Histograma de productividad monetaria (USD/ha) |
| `04_productividad_por_tamano.png` | Diagrama de cajas de productividad por tamaño |
| `05_relacion_tamano_productividad.png` | Dispersión entre superficie total y productividad, con tendencia descriptiva |
| `06_productividad_mediana.png` | Mediana de productividad por tamaño |
| `07_composicion_grupos.png` | Composición porcentual del valor económico de los 11 grupos por tamaño |

Algunos ejes utilizan **escalas pseudologarítmicas** para facilitar la lectura de valores muy diferentes. Esto no supone eliminar las observaciones extremas. Las figuras son descriptivas y no demuestran una relación causal entre superficie y productividad.

### Orden de ejecución

Abra una terminal en la **raíz del repositorio** y ejecute, uno después del otro:

```bash
Rscript 03_scripts/01_crear_base_cultivos.R
Rscript 03_scripts/02_crear_base_unidades.R
Rscript 03_scripts/03_generar_graficos.R
```

Si un script informa de un archivo faltante o una comprobación fallida, revise el mensaje y corrija el insumo correspondiente antes de continuar. El script 02 depende del 01; el 03 depende del 02. **No se ha incorporado aquí un ejecutor general `00_ejecutar_todo.R`.**

## 6. Manuscrito y generación de HTML con Quarto

El manuscrito independiente reúne la introducción, los objetivos, el marco teórico, la metodología, los resultados gráficos y la discusión y conclusiones, a través de los archivos `.qmd` de `07_manuscrito`. Las referencias se obtienen de `06_referencias/references.bib` y se formatean con `06_referencias/apa.csl`.

**El archivo que controla la presentación es `07_manuscrito/manuscrito_completo.qmd`.** En su configuración se utilizan:

```yaml
format:
  html:
    theme: cosmo
    toc: true
    toc-depth: 2
    toc-location: right
    number-sections: true
    embed-resources: true
```

- `theme: cosmo`: mantiene el estilo del manuscrito original.
- `toc-location: right`: presenta el índice de contenidos en el **panel lateral derecho**.
- `number-sections: true`: numera las secciones.
- `embed-resources: true`: incorpora las imágenes y los recursos necesarios dentro del mismo HTML para **abrir el documento sin internet**.

Antes de generar el documento, asegúrese de que existan los **siete gráficos PNG** en `04_graficos`, los seis capítulos en `07_manuscrito`, además de `references.bib` y `apa.csl` en `06_referencias`.

Desde la carpeta principal del proyecto, ejecute:

```bash
quarto render 07_manuscrito/manuscrito_completo.qmd --to html
```

El resultado es `07_manuscrito/manuscrito_completo.html`. Puede abrirlo en un navegador y compartir **solo el HTML**: las imágenes y el estilo quedan incrustados, aunque los enlaces externos de las referencias seguirán necesitando conexión si se desea visitarlos.

**Nota:** el HTML presenta los gráficos PNG ya generados por R; renderizar el manuscrito **no ejecuta** por sí mismo los scripts 01, 02 o 03. Si se actualizan las bases, primero deben regenerarse los gráficos y después el manuscrito.

Si también se mantiene una versión separada como **Quarto Book**, su configuración general puede encontrarse en `_quarto.yml` y renderizarse desde la raíz con `quarto render`; esa operación no sustituye el comando específico del manuscrito independiente.

## 7. Colaboración y actualización en GitHub

Para trabajar de manera colaborativa, cada integrante debe contar con acceso al repositorio y con una copia local. Antes de comenzar una sesión de trabajo, descargue los cambios más recientes:

```bash
git pull origin main
```

Para consultar cambios, registrarlos y subirlos:

```bash
git status
git add .
git commit -m "Actualizacion de scripts y manuscrito"
git push origin main
```

Utilice mensajes de confirmación claros. Evite subir archivos temporales, información confidencial, bases de gran tamaño que no deban publicarse o versiones duplicadas del mismo resultado. Si aparecen conflictos de sincronización, resuélvalos antes de volver a subir cambios; no se recomienda utilizar `git push --force` en el trabajo colaborativo.

## 8. Indicaciones metodológicas y prácticas

- **No modificar los CSV originales del INEC.** Las transformaciones se realizan en R y las salidas se guardan por separado.
- **Mantener el archivo de exclusiones estructurales** previamente definido; su justificación está documentada en el informe del proyecto.
- **Conservar las dos clasificaciones de productos:** presentación indicada por ESPAC y grupo utilizado para el ajuste de precios. Los 11 grupos no representan categorías de tamaño de explotación.
- **Distinguir fuentes y ajustes de precios:** el Excel incorpora referencias comerciales, conversiones y factores para obtener precios ajustados. R utiliza esos precios para la valoración, pero los scripts actuales **no reconstruyen desde cero la elaboración del catálogo**.
- **No confundir indicadores:** `valor_cultivo_usd` y `valor_total_explotacion_usd` son valores brutos estimados, no utilidades netas; `productividad_usd_ha` es un indicador monetario por hectárea.
- **No atribuir causalidad** a los resultados descriptivos. Las conclusiones deben mantenerse en términos asociativos y reconocer las limitaciones de precios, superficies, unidad de análisis, diseño muestral y datos de un único año.
- **Evitar rutas absolutas** o carpetas personales y conservar los nombres de archivos esperados por los scripts.
- **Documentar versiones y nuevas etapas analíticas** cuando se incorporen pruebas estadísticas o modelos que todavía no formen parte de este flujo.

## 9. Reproducibilidad de la investigación

Para reproducir el flujo actual se necesitan los mismos archivos originales, el catálogo de precios con sus 11 grupos, la lista de exclusiones ya establecida, las dependencias de R y las referencias del manuscrito. La secuencia verificable es:

1. Ejecutar el script 01 y obtener la base detallada de cultivos.
2. Ejecutar el script 02 y obtener la base final por identificador.
3. Ejecutar el script 03 y exportar las siete figuras a `04_graficos`.
4. Renderizar `07_manuscrito/manuscrito_completo.qmd` con Quarto y obtener el HTML independiente con índice lateral y recursos incorporados.

Los scripts incluyen controles de existencia de archivos y comprobaciones internas. La reproducibilidad completa de la **construcción del catálogo de precios** requiere conservar también sus fuentes, factores y justificación metodológica; el catálogo funciona como un insumo documentado del procesamiento de R.

---

**Proyecto:** Tamaño de explotaciones y productividad agrícola en Ecuador — ESPAC 2025  
**Fuente principal:** Instituto Nacional de Estadística y Censos (INEC)  
**Herramientas:** R, RStudio, Quarto, Git y GitHub  
**Repositorio:** https://github.com/Shmebullock/productividad_agricola

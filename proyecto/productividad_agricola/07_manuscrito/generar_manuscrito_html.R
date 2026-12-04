# =============================================================================
# PROYECTO: Tamaño y productividad agrícola en Ecuador (ESPAC 2025)
# GENERAR EL HTML DEL MANUSCRITO CON EL DISEÑO ORIGINAL
# =============================================================================
# Guardar este archivo en la MISMA carpeta de manuscrito_completo.qmd.
# En la consola de RStudio: source(file.choose(), chdir = TRUE)
# Seleccionar este archivo R. No modifica las bases ni los archivos QMD.
# Regenera manuscrito_completo.html con el índice lateral y las imágenes
# incrustadas, utilizando Pandoc (incluido en Quarto o RStudio).
# =============================================================================

generar_manuscrito <- function() {
  # PASO 1. COMPROBAR EL MANUSCRITO Y SUS REFERENCIAS -----------------------
  principal <- "manuscrito_completo.qmd"
  if (!file.exists(principal)) {
    stop("Ejecute el script desde la carpeta de manuscrito_completo.qmd.",
         call. = FALSE)
  }
  referencias <- c("../06_referencias/references.bib",
                   "../06_referencias/apa.csl")
  if (any(!file.exists(referencias))) {
    stop("No se encuentran: ", paste(referencias[!file.exists(referencias)],
                                      collapse = ", "), call. = FALSE)
  }

  # PASO 2. REUNIR LOS DOCUMENTOS QMD --------------------------------------
  # Se expanden las instrucciones include sin alterar los archivos originales.
  texto <- readLines(principal, encoding = "UTF-8", warn = FALSE)
  patron <- "^\\s*\\{\\{<\\s+include\\s+(.+?)\\s+>\\}\\}\\s*$"
  bloques <- lapply(texto, function(linea) {
    if (!grepl(patron, linea, perl = TRUE)) return(linea)
    archivo <- trimws(sub(patron, "\\1", linea, perl = TRUE))
    if (!file.exists(archivo)) stop("Falta el documento: ", archivo, call. = FALSE)
    c("", readLines(archivo, encoding = "UTF-8", warn = FALSE), "")
  })
  texto <- unlist(bloques, use.names = FALSE)
  # Los recursos se buscan desde la carpeta del manuscrito.
  entrada <- tempfile("manuscrito_temporal_", tmpdir = ".", fileext = ".md")
  cabecera <- tempfile("estilo_temporal_", fileext = ".html")
  salida <- tempfile("html_temporal_", tmpdir = ".", fileext = ".html")
  on.exit(unlink(c(entrada, cabecera, salida)), add = TRUE)
  writeLines(enc2utf8(texto), entrada, useBytes = TRUE)

  # PASO 3. CONSERVAR EL DISEÑO DEL HTML ENTREGADO --------------------------
  # CSS copiado del manuscrito_completo_con_tablas.html, sin modificarlo.
  estilo <- r"---(<style type="text/css">
:root{color-scheme:light}html{scroll-behavior:smooth}body{font-family:system-ui,-apple-system,"Segoe UI",Arial,sans-serif;color:#212f3c;background:#fff;line-height:1.72;font-size:16px;max-width:1050px;margin:0 auto;padding:2.6rem 3.5rem 5rem}h1,h2,h3{color:#203b55;line-height:1.32;margin-top:1.7em}header#title-block-header{text-align:center;border-bottom:2px solid #dce6ed;padding-bottom:1.9rem;margin-bottom:2rem}h1.title{font-size:2.2rem;line-height:1.2;margin-bottom:0.5rem}p.subtitle{color:#52677b;font-size:1.15rem}h1{font-size:1.7rem;border-bottom:1px solid #edf0f2;padding-bottom:.35em}h2{font-size:1.25rem}h3{font-size:1.1rem}p{text-align:justify;hyphens:auto}nav#TOC{background:#f5f8fa;padding:1.2rem 1.6rem;border-radius:8px;margin:1.5rem 0 3rem}nav#TOC ul{list-style-type:none;padding-left:1.2rem}nav#TOC>ul{padding-left:0}nav#TOC li{margin:.35rem 0}a{color:#12649c;text-decoration:none}a:hover{text-decoration:underline}figure{margin:2.1rem auto 2.6rem;text-align:center}figure img{width:auto;max-width:100%;height:auto;object-fit:contain;display:block;margin:auto}figcaption{font-size:.93rem;color:#556774;line-height:1.5;text-align:center;margin:.65rem auto}table{border-collapse:collapse;width:100%;margin:1.3rem auto;font-size:.94rem}th,td{border-bottom:1px solid #d8e0e5;padding:.55rem .6rem;text-align:left}th{background:#eef4f8}table tr:nth-child(even){background:#fbfcfd}blockquote{border-left:4px solid #d1dce6;margin:1.2em 0;padding:.1em 1.3em;color:#4d5d69}.csl-entry{margin-bottom:.78em;text-align:left;overflow-wrap:anywhere}.csl-bib-body{padding-bottom:2rem}math[display="block"]{display:block;text-align:center;margin:1rem auto;overflow-x:auto}code{font-family:ui-monospace,Consolas,monospace;overflow-wrap:anywhere}@media(max-width:700px){body{padding:1.2rem 1rem;font-size:15px}h1.title{font-size:1.7rem}figure{margin:1.25rem auto}table{display:block;overflow-x:auto}}
@media print{body{max-width:none;padding:0;font-size:11pt}nav#TOC{display:none}h1,h2,h3{break-after:avoid}figure{break-inside:avoid}}
</style>
<style id="estilo-indice-lateral-solo-presentacion">
/* Menú de navegación lateral: no modifica el contenido del manuscrito. */
@media screen and (min-width: 940px) {
  :root {
    --indice-ancho: clamp(248px, 21vw, 300px);
    --indice-separacion: clamp(25px, 3vw, 46px);
    --pagina-margen: clamp(30px, 4vw, 62px);
  }
  body {
    box-sizing: border-box;
    max-width: 1510px;
    width: 100%;
    margin: 0 auto;
    padding-left: var(--pagina-margen);
    padding-right: calc(var(--indice-ancho) + var(--indice-separacion) + var(--pagina-margen));
  }
  nav#TOC {
    box-sizing: border-box;
    position: fixed;
    z-index: 10;
    top: 24px;
    right: max(25px, calc((100vw - 1510px) / 2 + 54px));
    width: var(--indice-ancho);
    max-height: calc(100vh - 48px);
    max-height: calc(100dvh - 48px);
    margin: 0;
    overflow-x: hidden;
    overflow-y: auto;
    padding: 1.2rem 1.12rem 1.3rem;
    border: 1px solid #dce6ed;
    border-radius: 10px;
    background: #f7f9fc;
    box-shadow: 0 5px 18px rgba(26, 55, 80, 0.075);
    overscroll-behavior: contain;
    scrollbar-width: thin;
    scrollbar-color: #bbcbd8 transparent;
  }
  nav#TOC::before {
    content: "EN ESTA PÁGINA";
    display: block;
    margin: 0 0 0.9rem 0;
    padding-bottom: 0.6rem;
    border-bottom: 1px solid #dae4ec;
    font-size: 0.72rem;
    font-weight: 750;
    letter-spacing: 0.09em;
    color: #556a7b;
  }
  nav#TOC ul { margin: 0; list-style: none; padding-left: 0.8rem; }
  nav#TOC > ul { padding-left: 0; }
  nav#TOC li { margin: 0.24rem 0; line-height: 1.43; }
  nav#TOC a { display: block; padding: 0.22rem 0.35rem; border-radius: 5px; font-size: 0.83rem; color: #324e64; overflow-wrap: anywhere; }
  nav#TOC a:hover, nav#TOC a:focus-visible { background: #e6eef5; color: #135b8d; text-decoration: none; }
  nav#TOC > ul > li > a { font-weight: 650; color: #244058; }
  nav#TOC ul ul a { font-size: 0.8rem; }
  h1[id], h2[id], h3[id] { scroll-margin-top: 1.25rem; }
}
@media screen and (max-width: 939px) {
  nav#TOC { max-height: 18rem; overflow-y: auto; border: 1px solid #dce6ed; }
}
@media print {
  nav#TOC { display: none !important; }
}
</style>)---"
  writeLines(enc2utf8(estilo), cabecera, useBytes = TRUE)

  # PASO 4. LOCALIZAR PANDOC ------------------------------------------------
  # Se prefiere Pandoc de Quarto; si no está en PATH, se utiliza el de RStudio.
  quarto <- unname(Sys.which("quarto"))
  if (!nzchar(quarto)) {
    qpath <- Sys.getenv("QUARTO_PATH", "")
    if (nzchar(qpath) && file.exists(qpath) && !dir.exists(qpath)) quarto <- qpath
  }
  if (nzchar(quarto)) {
    ejecutable <- quarto
    prefijo <- "pandoc"
  } else {
    ejecutable <- unname(Sys.which("pandoc"))
    if (!nzchar(ejecutable) && requireNamespace("rmarkdown", quietly = TRUE)) {
      info <- rmarkdown::find_pandoc()
      if (!is.null(info$dir) && length(info$dir) && nzchar(info$dir)) {
        candidato <- file.path(info$dir, if (.Platform$OS.type == "windows")
          "pandoc.exe" else "pandoc")
        if (file.exists(candidato)) ejecutable <- candidato
      }
    }
    if (!nzchar(ejecutable)) stop("No se encontró Pandoc. Compruebe Quarto o RStudio.",
                                  call. = FALSE)
    prefijo <- character(0)
  }

  # PASO 5. GENERAR EL HTML AUTOCONTENIDO -----------------------------------
  # MathML mantiene las fórmulas sin depender de Internet. El índice y la
  # numeración se generan a partir de los encabezados; citeproc usa el .bib.
  argumentos <- c(prefijo, "--from=markdown", "--to=html5", "--standalone",
                  "--self-contained", "--mathml", "--toc", "--toc-depth=2",
                  "--number-sections", "--citeproc", "--resource-path=.",
                  "--include-in-header", shQuote(cabecera),
                  "--output", shQuote(salida), shQuote(entrada))
  message("Generando manuscrito_completo.html...")
  estado <- system2(ejecutable, argumentos)
  if (!identical(as.integer(estado), 0L) || !file.exists(salida)) {
    stop("No se pudo generar el HTML. Revise los mensajes anteriores.", call. = FALSE)
  }
  # No se reemplaza el HTML anterior si la conversión falla.
  destino <- "manuscrito_completo.html"
  if (!file.copy(salida, destino, overwrite = TRUE)) {
    stop("No se pudo guardar el HTML. Cierre el archivo y revise los permisos.",
         call. = FALSE)
  }
  message("HTML generado: ", normalizePath(destino, winslash = "/"))
  invisible(destino)
}

generar_manuscrito()

# R/untils_lectura.R
# Lectura de registros históricos de calidad desde Excel, CSV/TXT y PDF (texto y OCR)

# 1. Extraer proporciones p_hat desde texto crudo (PDF digital u OCR)
extraer_p_hat_desde_texto <- function(texto_vec) {
  texto <- paste(texto_vec, collapse = "\n")
  
  # A) Detectar valores expresados como porcentaje (ej. "2.4%" o "1,8 %") -> dividir por 100
  pat_pct <- "\\b\\d+(?:[.,]\\d+)?\\s*%"
  matches_pct <- unlist(regmatches(texto, gregexpr(pat_pct, texto, perl = TRUE)))
  vals_pct <- numeric(0)
  if (length(matches_pct) > 0) {
    limpios <- gsub("%|\\s+", "", matches_pct)
    limpios <- gsub(",", ".", limpios)
    vals_pct <- suppressWarnings(as.numeric(limpios)) / 100
    # Remover los porcentajes ya capturados para no duplicarlos
    texto <- gsub(pat_pct, " ", texto, perl = TRUE)
  }
  
  # B) Detectar proporciones decimales explícitas en (0, 1) (ej. "0.025" o "0,018")
  # Ignora años, números de lote o páginas (enteros >= 1)
  pat_dec <- "(?<![\\d.,])0[.,]\\d+(?![\\d.,])"
  matches_dec <- unlist(regmatches(texto, gregexpr(pat_dec, texto, perl = TRUE)))
  vals_dec <- numeric(0)
  if (length(matches_dec) > 0) {
    vals_dec <- suppressWarnings(as.numeric(gsub(",", ".", matches_dec)))
  }
  
  todos <- c(vals_pct, vals_dec)
  todos <- todos[!is.na(todos) & todos >= 0 & todos <= 1]
  todos
}

# 2. Leer PDF (intenta texto nativo; si está escaneado o se fuerza, aplica OCR)
leer_pdf_registros <- function(ruta, forzar_ocr = FALSE, dpi = 220) {
  info <- pdftools::pdf_info(ruta)
  n_pag <- info$pages
  
  texto_nativo <- tryCatch(pdftools::pdf_text(ruta), error = function(e) "")
  caracteres_untiles <- nchar(gsub("\\s+", "", paste(texto_nativo, collapse = "")))
  
  usar_ocr <- isTRUE(forzar_ocr) || (caracteres_untiles < 15)
  
  if (!usar_ocr) {
    texto_final <- texto_nativo
  } else {
    # Convertir páginas del PDF a PNG temporales y aplicar OCR
    prefijo <- tempfile("pdf_ocr_")
    rutas_img <- pdftools::pdf_convert(
      pdf = ruta,
      format = "png",
      dpi = dpi,
      filenames = paste0(prefijo, "_p%03d.png"),
      verbose = FALSE
    )
    on.exit(unlink(rutas_img), add = TRUE)
    
    motor_ocr <- tesseract::tesseract("eng")
    texto_final <- vapply(
      rutas_img,
      function(img) tesseract::ocr(img, engine = motor_ocr),
      character(1)
    )
  }
  
  p_hat <- extraer_p_hat_desde_texto(texto_final)
  
  list(
    tipo = "pdf",
    uso_ocr = usar_ocr,
    paginas = n_pag,
    texto = paste(texto_final, collapse = "\n--- Página siguiente ---\n"),
    p_hat = p_hat
  )
}

# 3. Leer tabla desde Excel o CSV/TXT
leer_tabular_registros <- function(ruta, ext, hoja = 1) {
  ext <- tolower(ext)
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(ruta, sheet = hoja))
    return(list(tipo = "tabular", df = df))
  }
  
  # Detección automática de separador para CSV/TXT
  primera_linea <- readLines(ruta, n = 1, warn = FALSE)
  sep <- if (grepl(";", primera_linea)) ";" else if (grepl("\t", primera_linea)) "\t" else ","
  df <- untils::read.table(ruta, header = TRUE, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
  list(tipo = "tabular", df = df)
}

# 4. Convertir columna(s) de una tabla a vector limpio de proporciones p_hat
extraer_p_hat_tabular <- function(df, modo = "columna_p", col_p = NULL,
                                  col_d = NULL, col_n = NULL, en_porcentaje = FALSE) {
  limpiar_num <- function(x) {
    x_chr <- trimws(as.character(x))
    tiene_pct <- grepl("%", x_chr)
    x_chr <- gsub("%|\\s+", "", x_chr)
    x_chr <- gsub(",", ".", x_chr)
    vals <- suppressWarnings(as.numeric(x_chr))
    if (any(tiene_pct, na.rm = TRUE)) {
      vals[tiene_pct] <- vals[tiene_pct] / 100
    }
    vals
  }
  
  if (modo == "columna_p") {
    if (is.null(col_p) || !(col_p %in% names(df))) return(numeric(0))
    vals <- limpiar_num(df[[col_p]])
    if (isTRUE(en_porcentaje)) vals <- vals / 100
  } else {
    if (is.null(col_d) || is.null(col_n) || !(col_d %in% names(df)) || !(col_n %in% names(df))) {
      return(numeric(0))
    }
    d <- limpiar_num(df[[col_d]])
    n <- limpiar_num(df[[col_n]])
    validos <- !is.na(d) & !is.na(n) & n > 0 & d >= 0 & d <= n
    vals <- d[validos] / n[validos]
  }
  
  vals <- vals[!is.na(vals) & vals >= 0 & vals <= 1]
  vals
}